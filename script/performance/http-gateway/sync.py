# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements. See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License. You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

"""Fixed independent writes and end-to-end routing probes for HTTP synchronization."""
import hashlib
import json
import time
from concurrent.futures import ThreadPoolExecutor

from lab import NAMESPACES, condition, request, wait_for
from traffic import percentile, resources, schedule, summarize, write_csv

SLOTS = range(8)
MULTI_SLOTS = range(4)
SECONDS = 24
PATTERNS = ("burst", "sustained")
GROUPS = ("rule", "multi")
SELECTOR_FIELDS = ("id", "pluginId", "name", "matchMode", "type", "sort", "enabled", "logged",
                   "continued", "matchRestful", "handle")


def path(slot, version, group="rule"):
    if group == "rule":
        return f"/bench/s{slot}/v{version}"
    if group == "selector":
        return f"/sel{slot}/s{slot}/v{version}"
    raise ValueError(f"Unknown config group: {group}")


def _strip_context(url):
    if url.startswith("/bench/"):
        return url.removeprefix("/bench")
    if url.startswith("/sel"):
        slot, _, suffix = url.removeprefix("/sel").partition("/")
        if not slot.isascii() or not slot.isdigit() or not suffix:
            raise ValueError(f"Invalid selector context in {url}")
        return "/" + suffix
    return url


def route_hit(port, url):
    expected_body = "echo:" + _strip_context(url)
    status, body, route = request(port, url)
    return status == 200 and route == "primary" and body == expected_body


def _targets(groups):
    if groups == "rule":
        return [("rule", slot) for slot in SLOTS]
    if groups == "multi":
        return [("rule", i // 2) if i % 2 == 0 else ("selector", i // 2) for i in SLOTS]
    raise ValueError(f"Unknown groups mode: {groups}")


def selector_payload(selector, namespace, url):
    payload = {field: selector[field] for field in SELECTOR_FIELDS}
    payload["namespaceId"] = namespace
    payload["selectorConditions"] = [condition(url)]
    return payload


def seed(lab, groups="rule"):
    if groups not in GROUPS:
        raise ValueError(f"Unknown groups mode: {groups}")
    lab.api("POST", "/namespace/insertOrUpdate",
            dict(namespaceId=NAMESPACES[1], name="bench7839", description="isolated benchmark"))
    if not lab.api("GET", "/namespace-plugin/all/" + NAMESPACES[1]):
        lab.sql("""INSERT INTO namespace_plugin_rel (id, namespace_id, plugin_id, config, sort, enabled)
                   SELECT 'bench-' || plugin_id, :'second', plugin_id, config, sort, enabled
                   FROM namespace_plugin_rel WHERE namespace_id = :'first';""",
                "-v", "first=" + NAMESPACES[0], "-v", "second=" + NAMESPACES[1])
    rule_slots = MULTI_SLOTS if groups == "multi" else SLOTS
    rules, selectors = [], []
    for n, namespace in enumerate(NAMESPACES):
        base = lab.register(namespace)
        base.update(namespaceId=namespace, ruleConditions=[condition(path(0, 0) if n else "/bench/live")])
        lab.api("PUT", "/rule/" + base["id"], base)
        for slot in range(n, len(rule_slots)):
            rule = dict(base, name=f"slot{slot}", ruleConditions=[condition(path(slot, 0))])
            del rule["id"]
            lab.api("POST", "/rule", rule)
        rows = lab.rows("rule", namespace, selectorId=base["selectorId"])
        ids = {r["name"]: r["id"] for r in rows}
        rules.append([lab.api("GET", "/rule/" + ids["live" if n and k == 0 else f"slot{k}"]) for k in rule_slots])
        ns_selectors = []
        if groups == "multi":
            for slot in MULTI_SLOTS:
                sel_rule = lab.register(namespace, app=f"http-benchmark-sel{slot}", context=f"/sel{slot}",
                                        rule_name=f"sel{slot}")
                sel = lab.api("GET", "/selector/" + sel_rule["selectorId"])
                lab.api("PUT", "/selector/" + sel["id"],
                        selector_payload(sel, namespace, path(slot, 0, "selector")))
                ns_selectors.append(sel)
        selectors.append(ns_selectors)
    return dict(rule=rules, selector=selectors)


def stats(lab):
    rows = lab.sql("""SELECT json_agg(x) FROM (
        SELECT queryid::text, toplevel, calls, query FROM pg_stat_statements
        WHERE userid = 'bench'::regrole AND dbid = (SELECT oid FROM pg_database WHERE datname = current_database())
        ) x;""")
    return {(r["queryid"], r["toplevel"]): r for r in json.loads(rows)}


def _snapshot_group(query):
    if not query.startswith("select "):
        return ""
    trimmed = query.rstrip(";")
    if "selector_id" in query and trimmed.endswith(" from rule where namespace_id = $1"):
        return "rule"
    if "selector_name" in query and trimmed.endswith(" from selector where namespace_id = $1"):
        return "selector"
    return ""


def sql_delta(before, after, groups="rule"):
    if groups not in GROUPS:
        raise ValueError(f"Unknown groups mode: {groups}")
    if before.keys() - after.keys():
        raise ValueError("SQL counters were evicted or reset")
    wanted = ("rule", "selector") if groups == "multi" else ("rule",)
    result = []
    for key, row in after.items():
        calls = row["calls"] - before.get(key, {}).get("calls", 0)
        if calls < 0:
            raise ValueError("SQL counters decreased")
        query = " ".join(row["query"].lower().split())
        if calls and query.split()[0] in ("select", "update", "delete", "insert", "with"):
            group = _snapshot_group(query)
            result.append(dict(calls=calls, snapshot=group in wanted, group=group, query=query))
    for group in wanted:
        if not any(row["group"] == group for row in result):
            candidates = [row["query"] for row in result
                          if row["query"].startswith("select ") and f" from {group} " in row["query"] + " "]
            raise ValueError(f"Could not identify the namespace {group} SELECT. Candidates: {candidates}")
    return result


def check_writes(counts, groups="rule"):
    """Check the committed workload separately from background gateway registrations."""
    if groups == "rule":
        expected_writes = (("update rule set ", 64), ("delete from rule where ", 1),
                           ("insert into operation_record_log", 65))
    elif groups == "multi":
        expected_writes = (("update rule set ", 32), ("update selector set ", 32),
                           ("delete from selector where ", 1), ("delete from rule where ", 1),
                           ("insert into operation_record_log", 66))
    else:
        raise ValueError(f"Unknown groups mode: {groups}")
    for prefix, expected in expected_writes:
        observed = sum(row["calls"] for row in counts if row["query"].startswith(prefix))
        if observed != expected:
            raise ValueError(f"Unexpected write count for {prefix!r}: {observed} instead of {expected}")


def trace(rps, pattern="burst", groups="rule"):
    if pattern not in PATTERNS:
        raise ValueError(f"Unknown write pattern: {pattern}")
    targets = _targets(groups)
    events = []
    versions = [[0] * 8 for _ in NAMESPACES]

    def add(at, kind, ns, url, key="", expected="hit", slot=None, group="rule"):
        events.append((at, dict(kind=kind, ns=ns, path=url, key=key, expected=expected, slot=slot, group=group)))

    def probes(at, ns, idx, url, key, expected, group="rule"):
        # Keep probing after convergence. A faster variant must not see fewer requests.
        offsets = [-0.12] + [0.005 + i * 0.02 for i in range(16)] + [0.4, 0.55, 0.75, 1, 1.5]
        for delta in offsets:
            add(at + delta + idx * 0.0009, "probe", ns, url, key, expected, group=group)

    for i in range(SECONDS * rps):
        add(i / rps, "business", 0, f"/bench/live?id={i}", group="")
    for wave in range(1, 9):
        for j in SLOTS:
            ns = 0 if wave <= 4 else j % 2
            idx = j if wave <= 4 else j // 2 + (4 if wave % 2 == 0 else 0)
            group, slot = targets[idx]
            prefix = "s" if group == "rule" else "sel"
            key = f"w{wave}-n{ns}-{prefix}{slot}"
            if pattern == "burst":
                at = wave * 2
                put_at = at + j * 0.00025
            else:
                at = 1.25 + ((wave - 1) * 8 + j) * 0.25
                put_at = at
            url = path(slot, wave, group)
            add(put_at, "put", ns, url, key, "ack", slot, group)
            probes(at, ns, idx, url, key, "hit", group)
            add(at + 1.3, "retire", ns, path(slot, versions[ns][idx], group), key, "miss", group=group)
            versions[ns][idx] = wave
    add(19, "delete", 1, "", "empty", "ack", group="selector" if groups == "multi" else "rule")
    for idx, (group, slot) in enumerate(targets):
        probes(19, 1, idx, path(slot, versions[1][idx], group), "empty", "miss", group)
        add(22, "isolation", 0, path(slot, versions[0][idx], group), group=group)
        add(22, "isolation", 1, path(slot, versions[1][idx], group), expected="miss", group=group)
    return sorted(events, key=lambda e: e[0])


def _miss_codes(event, groups):
    """The first code confirms the miss. Other codes only indicate deletion in progress."""
    if groups == "multi":
        if event.get("key") == "empty":
            return (-107, -102, -119)
        if event.get("kind") == "isolation" and event.get("ns") == 1:
            return (-107,)
    if event.get("group") == "selector":
        return (-107,)
    return (-102,)


def observe(port, url, miss_codes=(-102,)):
    expected_body = "echo:" + _strip_context(url)
    status, body, route = request(port, url)
    if status == 200 and route == "primary" and body == expected_body:
        return "hit"
    if status == 200 and route is None:
        result = json.loads(body)
        if isinstance(result, dict) and result.get("code") in miss_codes:
            return "miss" if result["code"] == miss_codes[0] else "pending"
    raise ValueError(f"Unexpected response on {url}: HTTP {status}, route {route}, body {body[:120]!r}")


def convergence(rows):
    writes = {}
    probes = {}
    for row in rows:
        if row["kind"] in ("put", "delete"):
            if not row["success"] or row["key"] in writes:
                raise ValueError(f"Missing acknowledgement or duplicate write: {row}")
            writes[row["key"]] = row
        elif row["kind"] == "probe":
            probes.setdefault((row["key"], row["path"]), []).append(row)
        elif not row["success"]:
            raise ValueError(f"Unexpected routing response: {row}")
    if not writes or writes.keys() != {key for key, _ in probes}:
        raise ValueError("Each write requires visibility probes")
    result = []
    for (key, url), samples in probes.items():
        write = writes[key]
        prior = [s for s in samples if s["end"] < write["start"]]
        after = [s for s in samples if s["start"] >= write["start"] and s["success"]]
        if not prior or any(s["success"] or s.get("actual") == "pending" for s in prior) or not after:
            raise ValueError(f"Missing transition: {key} {url}")
        first = min(s["end"] for s in after)
        if any(not s["success"] for s in samples if s["start"] >= first):
            raise ValueError(f"Routing state regressed: {key} {url}")
        result.append(dict(key=key, group=samples[0].get("group", "rule"), path=url,
                           start_ms=(first - write["start"]) * 1000, ack_ms=(first - write["end"]) * 1000))
    return result


def run(lab, args):
    pattern = getattr(args, "pattern", None) or "burst"
    groups = getattr(args, "groups", None) or "rule"
    targets = _targets(groups)
    entities = seed(lab, groups)
    # Publish the complete discovery state before either gateway subscribes.
    for namespace in NAMESPACES:
        lab.api("POST", "/namespace-plugin/syncPluginAll", {"namespaceId": namespace})
    ports = lab.gateways()
    if groups == "rule":
        delete_ids = lab.sql("SELECT id FROM rule WHERE namespace_id = :'ns' ORDER BY id;",
                             "-v", "ns=" + NAMESPACES[1]).splitlines()
        if len(delete_ids) != 9:
            raise ValueError("Expected eight Divide rules and one context path rule")
    else:
        delete_ids = lab.sql("SELECT id FROM selector WHERE namespace_id = :'ns' ORDER BY id;",
                             "-v", "ns=" + NAMESPACES[1]).splitlines()
        if len(delete_ids) != 10:
            raise ValueError(f"Expected ten selectors in second namespace, found {len(delete_ids)}")
        rule_count = int(lab.sql("SELECT count(*) FROM rule WHERE namespace_id = :'ns';",
                                 "-v", "ns=" + NAMESPACES[1]))
        if rule_count != 13:
            raise ValueError(f"Expected thirteen rules in second namespace, found {rule_count}")

    def write(group, ns, slot, url):
        if group == "rule":
            rule = dict(entities["rule"][ns][slot], namespaceId=NAMESPACES[ns], ruleConditions=[condition(url)])
            lab.api("PUT", "/rule/" + rule["id"], rule)
        elif group == "selector":
            sel = entities["selector"][ns][slot]
            lab.api("PUT", "/selector/" + sel["id"], selector_payload(sel, NAMESPACES[ns], url))
        else:
            raise ValueError(f"Unknown config group: {group}")

    def ready(version):
        for port in ports:
            for group, slot in targets:
                url = path(slot, version, group)
                try:
                    wait_for(lambda: route_hit(port, url))
                except TimeoutError as error:
                    raise TimeoutError(f"Failed to warm {port} {url}") from error

    ready(0)
    # Prime traffic before the first write, including the initial subscription on both gateways.
    for port in ports:
        _, baseline = schedule([(i / args.rps, path(targets[i % 8][1], 0, targets[i % 8][0]))
                                for i in range(args.rps * 2)],
                               lambda url: dict(success=route_hit(port, url)))
        summarize(baseline, 2)
    with ThreadPoolExecutor(max_workers=16) as pool:
        for version in [101, 102, 0]:
            changes = [pool.submit(write, group, n, slot, path(slot, version, group))
                       for n in range(2) for group, slot in targets]
            for change in changes:
                change.result()
            ready(version)

    def execute(event):
        kind, ns, url = event["kind"], event["ns"], event["path"]
        if kind == "put":
            write(event["group"], ns, event["slot"], url)
            actual = "ack"
        elif kind == "delete":
            endpoint = "/selector/batch" if groups == "multi" else "/rule/batch"
            lab.api("DELETE", endpoint, dict(ids=delete_ids, namespaceId=NAMESPACES[1]))
            actual = "ack"
        else:
            actual = observe(ports[ns], url, miss_codes=_miss_codes(event, groups))
        return dict(event, actual=actual, success=actual == event["expected"])

    _, warm = schedule([(i / args.rps, dict(kind="business", ns=0, path="/bench/live", expected="hit", group=""))
                        for i in range(args.rps * args.warmup)], execute)
    summarize(warm, args.warmup)
    events = trace(args.rps, pattern=pattern, groups=groups)
    before = stats(lab)
    epoch, rows = schedule(events, execute)
    after = stats(lab)
    write_csv(lab.output / "requests.csv", rows)
    counts = sql_delta(before, after, groups=groups)
    write_csv(lab.output / "sql.csv", counts)
    check_writes(counts, groups=groups)
    transitions = convergence(rows)
    write_csv(lab.output / "visibility.csv", transitions)
    puts = [row for row in transitions if row["key"] != "empty"]
    empty = [row for row in transitions if row["key"] == "empty"]
    if len(puts) != 64 or len(empty) != 8:
        raise ValueError("Incomplete routing observations")
    time.sleep(0.3)
    summary = dict(
        pattern=pattern,
        groups=groups,
        trace=hashlib.sha256(json.dumps(events).encode()).hexdigest(),
        sql=sum(row["calls"] for row in counts),
        snapshots=sum(row["calls"] for row in counts if row["snapshot"]),
        rule_snapshots=sum(row["calls"] for row in counts if row["group"] == "rule"),
        selector_snapshots=sum(row["calls"] for row in counts if row["group"] == "selector"),
        start_p95_ms=percentile([row["start_ms"] for row in puts], 95),
        ack_p95_ms=percentile([row["ack_ms"] for row in puts], 95),
        empty_max_ms=round(max(row["start_ms"] for row in empty), 3),
        primary=summarize([row for row in rows if row["kind"] == "business"], SECONDS),
        admin=resources(lab, "admin", epoch, SECONDS),
        gateway=resources(lab, "gateway", epoch, SECONDS),
    )
    if groups == "multi":
        rule_puts = [row for row in puts if row["group"] == "rule"]
        selector_puts = [row for row in puts if row["group"] == "selector"]
        summary["rule_start_p95_ms"] = percentile([row["start_ms"] for row in rule_puts], 95)
        summary["selector_start_p95_ms"] = percentile([row["start_ms"] for row in selector_puts], 95)
        summary["rule_ack_p95_ms"] = percentile([row["ack_ms"] for row in rule_puts], 95)
        summary["selector_ack_p95_ms"] = percentile([row["ack_ms"] for row in selector_puts], 95)
    return summary
