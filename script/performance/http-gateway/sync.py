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
from traffic import percentile, primary, resources, schedule, summarize, write_csv

SLOTS = range(8)
SECONDS = 24


def path(slot, version):
    return f"/bench/s{slot}/v{version}"


def seed(lab):
    lab.api("POST", "/namespace/insertOrUpdate",
            dict(namespaceId=NAMESPACES[1], name="bench7839", description="isolated benchmark"))
    if not lab.api("GET", "/namespace-plugin/all/" + NAMESPACES[1]):
        lab.sql("""INSERT INTO namespace_plugin_rel (id, namespace_id, plugin_id, config, sort, enabled)
                   SELECT 'bench-' || plugin_id, :'second', plugin_id, config, sort, enabled
                   FROM namespace_plugin_rel WHERE namespace_id = :'first';""",
                "-v", "first=" + NAMESPACES[0], "-v", "second=" + NAMESPACES[1])
    rules = []
    for n, namespace in enumerate(NAMESPACES):
        base = lab.register(namespace)
        base.update(namespaceId=namespace, ruleConditions=[condition(path(0, 0) if n else "/bench/live")])
        lab.api("PUT", "/rule/" + base["id"], base)
        for slot in range(n, 8):
            rule = dict(base, name=f"slot{slot}", ruleConditions=[condition(path(slot, 0))])
            del rule["id"]
            lab.api("POST", "/rule", rule)
        rows = lab.rows("rule", namespace, selectorId=base["selectorId"])
        ids = {r["name"]: r["id"] for r in rows}
        rules.append([lab.api("GET", "/rule/" + ids["live" if n and k == 0 else f"slot{k}"]) for k in SLOTS])
    return rules


def stats(lab):
    rows = lab.sql("""SELECT json_agg(x) FROM (
        SELECT queryid::text, toplevel, calls, query FROM pg_stat_statements
        WHERE userid = 'bench'::regrole AND dbid = (SELECT oid FROM pg_database WHERE datname = current_database())
        ) x;""")
    return {(r["queryid"], r["toplevel"]): r for r in json.loads(rows)}


def sql_delta(before, after):
    if before.keys() - after.keys():
        raise ValueError("SQL counters were evicted or reset")
    result = []
    for key, row in after.items():
        calls = row["calls"] - before.get(key, {}).get("calls", 0)
        if calls < 0:
            raise ValueError("SQL counters decreased")
        query = " ".join(row["query"].lower().split())
        if calls and query.split()[0] in ("select", "update", "delete", "insert", "with"):
            snapshot = (query.startswith("select ") and "selector_id" in query
                        and query.rstrip(";").endswith(" from rule where namespace_id = $1"))
            result.append(dict(calls=calls, snapshot=snapshot, query=query))
    if not any(row["snapshot"] for row in result):
        raise ValueError("Could not identify the namespace rule SELECT")
    return result


def check_writes(counts):
    """Check the committed workload separately from background gateway registrations."""
    for prefix, expected in (("update rule set ", 64), ("delete from rule where ", 1),
                             ("insert into operation_record_log", 65)):
        observed = sum(row["calls"] for row in counts if row["query"].startswith(prefix))
        if observed != expected:
            raise ValueError(f"Unexpected write count for {prefix!r}: {observed} instead of {expected}")


def trace(rps):
    events = []
    versions = [[0] * 8 for _ in NAMESPACES]

    def add(at, kind, ns, url, key="", expected="hit", slot=None):
        events.append((at, dict(kind=kind, ns=ns, path=url, key=key, expected=expected, slot=slot)))

    def probes(at, ns, slot, url, key, expected):
        # Keep probing after convergence. A faster variant must not see fewer requests.
        offsets = [-0.12] + [0.005 + i * 0.02 for i in range(16)] + [0.4, 0.55, 0.75, 1, 1.5]
        for delta in offsets:
            add(at + delta + slot * 0.0009, "probe", ns, url, key, expected)

    for i in range(SECONDS * rps):
        add(i / rps, "business", 0, f"/bench/live?id={i}")
    for wave in range(1, 9):
        for j in SLOTS:
            ns = 0 if wave <= 4 else j % 2
            slot = j if wave <= 4 else j // 2 + (4 if wave % 2 == 0 else 0)
            key = f"w{wave}-n{ns}-s{slot}"
            at = wave * 2
            url = path(slot, wave)
            add(at + j * 0.00025, "put", ns, url, key, "ack", slot)
            probes(at, ns, slot, url, key, "hit")
            add(at + 1.3, "retire", ns, path(slot, versions[ns][slot]), key, "miss")
            versions[ns][slot] = wave
    add(19, "delete", 1, "", "empty", "ack")
    for slot in SLOTS:
        probes(19, 1, slot, path(slot, versions[1][slot]), "empty", "miss")
        add(22, "isolation", 0, path(slot, versions[0][slot]))
        add(22, "isolation", 1, path(slot, versions[1][slot]), expected="miss")
    return sorted(events, key=lambda e: e[0])


def observe(port, url):
    status, body, route = request(port, url)
    if status == 200 and route == "primary" and body == "echo:" + url.removeprefix("/bench"):
        return "hit"
    if status == 200 and route is None:
        result = json.loads(body)
        if isinstance(result, dict) and result.get("code") == -102:
            return "miss"
    raise ValueError(f"Unexpected response on {url}: HTTP {status}, route {route}")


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
        if not prior or any(s["success"] for s in prior) or not after:
            raise ValueError(f"Missing transition: {key} {url}")
        first = min(s["end"] for s in after)
        if any(not s["success"] for s in samples if s["start"] >= first):
            raise ValueError(f"Routing state regressed: {key} {url}")
        result.append(dict(key=key, path=url, start_ms=(first - write["start"]) * 1000,
                           ack_ms=(first - write["end"]) * 1000))
    return result


def run(lab, args):
    rules = seed(lab)
    ports = lab.gateways()
    ids = lab.sql("SELECT id FROM rule WHERE namespace_id = :'ns' ORDER BY id;",
                  "-v", "ns=" + NAMESPACES[1]).splitlines()
    if len(ids) != 9:
        raise ValueError("Expected eight Divide rules and one context path rule")

    def put(ns, slot, url):
        rule = dict(rules[ns][slot], namespaceId=NAMESPACES[ns], ruleConditions=[condition(url)])
        lab.api("PUT", "/rule/" + rule["id"], rule)

    def ready(version):
        for port in ports:
            for slot in SLOTS:
                try:
                    wait_for(lambda: primary(port, path(slot, version)))
                except TimeoutError as error:
                    raise TimeoutError(f"Failed to warm {port} {path(slot, version)}") from error

    ready(0)
    # Prime traffic before the first write, including the initial subscription on both gateways.
    for port in ports:
        _, baseline = schedule([(i / args.rps, path(i % 8, 0)) for i in range(args.rps * 2)],
                               lambda url: dict(success=primary(port, url)))
        summarize(baseline, 2)
    with ThreadPoolExecutor(max_workers=16) as pool:
        for version in [101, 102, 0]:
            changes = [pool.submit(put, n, k, path(k, version)) for n in range(2) for k in SLOTS]
            for change in changes:
                change.result()
            ready(version)

    def execute(event):
        kind, ns, url = event["kind"], event["ns"], event["path"]
        if kind == "put":
            put(ns, event["slot"], url)
            actual = "ack"
        elif kind == "delete":
            lab.api("DELETE", "/rule/batch", dict(ids=ids, namespaceId=NAMESPACES[1]))
            actual = "ack"
        else:
            actual = observe(ports[ns], url)
        return dict(event, actual=actual, success=actual == event["expected"])

    _, warm = schedule([(i / args.rps, dict(kind="business", ns=0, path="/bench/live", expected="hit"))
                        for i in range(args.rps * args.warmup)], execute)
    summarize(warm, args.warmup)
    events = trace(args.rps)
    before = stats(lab)
    epoch, rows = schedule(events, execute)
    after = stats(lab)
    write_csv(lab.output / "requests.csv", rows)
    counts = sql_delta(before, after)
    write_csv(lab.output / "sql.csv", counts)
    check_writes(counts)
    transitions = convergence(rows)
    write_csv(lab.output / "visibility.csv", transitions)
    puts = [row for row in transitions if row["key"] != "empty"]
    empty = [row for row in transitions if row["key"] == "empty"]
    if len(puts) != 64 or len(empty) != 8:
        raise ValueError("Incomplete routing observations")
    time.sleep(0.3)
    return dict(trace=hashlib.sha256(json.dumps(events).encode()).hexdigest(),
                sql=sum(row["calls"] for row in counts),
                snapshots=sum(row["calls"] for row in counts if row["snapshot"]),
                start_p95_ms=percentile([row["start_ms"] for row in puts], 95),
                ack_p95_ms=percentile([row["ack_ms"] for row in puts], 95),
                empty_max_ms=round(max(row["start_ms"] for row in empty), 3),
                primary=summarize([row for row in rows if row["kind"] == "business"], SECONDS),
                admin=resources(lab, "admin", epoch, SECONDS), gateway=resources(lab, "gateway", epoch, SECONDS))
