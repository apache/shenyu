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

"""Contract checks for the driver. No Docker daemon or network required."""
import contextlib
import io
import json
import os
import tempfile
import unittest
from collections import Counter
from pathlib import Path
from unittest.mock import Mock, call, patch

import benchmark
import shadow
import sync
import traffic
from lab import Lab


class ShadowTest(unittest.TestCase):
    def test_checks_identity_and_marker_even_if_counts_match(self):
        first, second = "mirror /live?id=measured-0", "mirror /live?id=measured-1"
        reports = Counter(MATCH=2)
        shadow.validate("healthy", 2, "\n".join([second, "mirror /live?id=warm-0", first]), reports)
        for sample in (first, first + "\n" + first, first + "\n" + second.replace("mirror", "missing-marker")):
            with self.subTest(sample=sample), self.assertRaises(ValueError):
                shadow.validate("healthy", 2, sample, reports)

    def test_unavailable_still_requires_gateway_failure(self):
        shadow.validate("off", 1, "", Counter())
        shadow.validate("unavailable", 1, "", Counter(SHADOW_FAILED=1))
        with self.assertRaises(ValueError):
            shadow.validate("unavailable", 1, "", Counter())
        with self.assertRaises(ValueError):
            shadow.validate("off", 1, "mirror /live?id=measured-0", Counter())

    def test_status_and_timeout_are_distinct(self):
        receipt = "mirror /live?id=measured-0"
        shadow.validate("error", 1, receipt, Counter(MISMATCH=1))
        shadow.validate("timeout", 1, receipt, Counter(SHADOW_FAILED=1))
        with self.assertRaises(ValueError):
            shadow.validate("error", 1, receipt, Counter(SHADOW_FAILED=1))

    def test_reports_exclude_other_rules(self):
        logs = ("DEBUG test - shadow match rule=bench-shadow_bench-shadow-rule primary_us=9\n"
                "INFO test - shadow MISMATCH rule=another detail=status\n"
                "INFO test - shadow SHADOW_FAILED rule=bench-shadow_bench-shadow-rule detail=timeout")
        self.assertEqual(Counter(MATCH=1, SHADOW_FAILED=1), shadow.outcomes(logs))


class VisibilityTest(unittest.TestCase):
    def setUp(self):
        self.samples = [
            dict(kind="probe", key="w1", path="/new", start=0, end=0.05, success=False),
            dict(kind="put", key="w1", start=1, end=1.5, success=True),
            dict(kind="probe", key="w1", path="/new", start=1.1, end=1.25, success=True),
            dict(kind="probe", key="w1", path="/new", start=2, end=2.1, success=True),
        ]

    def test_visibility_before_ack_is_not_rounded_to_zero(self):
        transition, = sync.convergence(self.samples)
        self.assertEqual(250, transition["start_ms"])
        self.assertEqual(-250, transition["ack_ms"])

    def test_requires_transition_and_no_regression(self):
        for rows in (self.samples[1:], self.samples[:2], [dict(r, success=True) for r in self.samples],
                     self.samples[:-1] + [dict(self.samples[-1], success=False)],
                     self.samples + [dict(kind="retire", success=False)]):
            with self.subTest(rows=rows), self.assertRaises(ValueError):
                sync.convergence(rows)

    def test_write_without_acknowledgement_or_probes(self):
        with self.assertRaises(ValueError):
            sync.convergence([self.samples[1]])
        self.samples[1]["success"] = False
        with self.assertRaises(ValueError):
            sync.convergence(self.samples)

    def test_fixed_trace_without_feedback(self):
        trace = sync.trace(100)
        self.assertEqual(trace, sync.trace(100))
        self.assertEqual(sorted(t for t, _ in trace), [t for t, _ in trace])
        kinds = Counter(e["kind"] for _, e in trace)
        self.assertEqual(dict(business=2400, put=64, delete=1, retire=64, probe=72 * 22, isolation=16), kinds)
        self.assertEqual({0, 1}, {e["ns"] for _, e in trace if e["kind"] == "put"})

    def test_sustained_and_multi_group_traces_keep_probe_horizons_disjoint(self):
        for pattern in sync.PATTERNS:
            for groups in sync.GROUPS:
                with self.subTest(pattern=pattern, groups=groups):
                    trace = sync.trace(100, pattern=pattern, groups=groups)
                    self.assertEqual(trace, sync.trace(100, pattern=pattern, groups=groups))
                    times = [t for t, _ in trace]
                    self.assertEqual(sorted(times), times)
                    self.assertGreaterEqual(times[0], 0)
                    self.assertLessEqual(times[-1], sync.SECONDS)
                    kinds = Counter(e["kind"] for _, e in trace)
                    self.assertEqual(dict(business=2400, put=64, delete=1, retire=64, probe=72 * 22, isolation=16),
                                     kinds)
                    puts = [(t, e) for t, e in trace if e["kind"] == "put"]
                    self.assertEqual(64, len({e["key"] for _, e in puts}))
                    by_target = {}
                    for t, e in puts:
                        by_target.setdefault((e["ns"], e["group"], e["slot"]), []).append(t)
                    for target_times in by_target.values():
                        for left, right in zip(target_times, target_times[1:]):
                            self.assertGreaterEqual(right - left, 1.8)
                    delete_pre_probe = min(t for t, e in trace if e["kind"] == "probe" and e["key"] == "empty")
                    for t, e in trace:
                        if e["kind"] in ("probe", "retire") and e["key"] != "empty":
                            self.assertLess(t, delete_pre_probe)
                    if pattern == "sustained":
                        put_times = [t for t, _ in puts]
                        gaps = [round(b - a, 6) for a, b in zip(put_times, put_times[1:])]
                        self.assertEqual({0.25}, set(gaps))
                    if groups == "multi":
                        group_counts = Counter(e["group"] for _, e in puts)
                        self.assertEqual(dict(rule=32, selector=32), group_counts)
                        self.assertEqual({(0, "rule"), (0, "selector"), (1, "rule"), (1, "selector")},
                                         {(e["ns"], e["group"]) for _, e in puts})

    def test_invalid_selector_context_fails_before_sending_traffic(self):
        with patch("sync.request") as request:
            for url in ("/sel/s0/v0", "/selX/s0/v0", "/sel2", "/sel2/"):
                for probe in (sync.route_hit, sync.observe):
                    with self.subTest(url=url, probe=probe.__name__), self.assertRaisesRegex(ValueError, url):
                        probe(1, url)
            request.assert_not_called()

    def test_http_200_alone_is_not_a_route_hit(self):
        with patch("sync.request", return_value=(200, '{"code":-102}', None)):
            self.assertEqual("miss", sync.observe(1, "/bench/live"))
        with patch("sync.request", return_value=(200, '{"code":-107}', None)):
            self.assertEqual("miss", sync.observe(1, "/sel2/s2/v1", miss_codes=(-107,)))
            with self.assertRaises(ValueError):
                sync.observe(1, "/bench/live")
        with patch("sync.request", return_value=(200, "echo:/s2/v1", "primary")):
            self.assertEqual("hit", sync.observe(1, "/sel2/s2/v1"))
        for response in ((200, "[]", None), (200, '{"code":500}', None),
                         (200, "echo:/wrong", "primary"), (503, "", None)):
            with patch("sync.request", return_value=response), self.assertRaises(ValueError):
                sync.observe(1, "/bench/live")
        with patch("sync.request", return_value=(200, "echo:/sel2/s2/v1", "primary")), self.assertRaises(ValueError):
            sync.observe(1, "/sel2/s2/v1")
        self.assertEqual((-102,), sync._miss_codes(dict(kind="business", ns=0, group=""), "multi"))
        self.assertEqual((-107,), sync._miss_codes(dict(kind="probe", ns=0, key="w1-n0-sel0", group="selector"), "multi"))
        self.assertEqual((-107, -102, -119), sync._miss_codes(dict(kind="probe", ns=1, key="empty", group="rule"), "multi"))
        self.assertEqual((-107,), sync._miss_codes(dict(kind="isolation", ns=1, group="rule"), "multi"))
        self.assertEqual((-102,), sync._miss_codes(dict(kind="probe", ns=1, key="empty", group="rule"), "rule"))

    def test_multi_delete_needs_selector_absence(self):
        event = dict(kind="probe", ns=1, key="empty", group="rule", path="/bench/s0/v7")
        codes = sync._miss_codes(event, "multi")
        for code in (-119, -102):
            with self.subTest(code=code), patch("sync.request", return_value=(200, json.dumps({"code": code}), None)):
                self.assertEqual("pending", sync.observe(1, event["path"], miss_codes=codes))
        with patch("sync.request", return_value=(200, '{"code":-107}', None)):
            self.assertEqual("miss", sync.observe(1, event["path"], miss_codes=codes))

    def test_empty_latency_excludes_transient_misses_and_tracks_probe_group(self):
        def sample(start, actual):
            return dict(kind="probe", key="empty", group="rule", path="/bench/s0/v7", start=start,
                        end=start + 0.125, actual=actual, success=actual == "miss")

        delete = dict(kind="delete", key="empty", group="selector", start=1, end=1.125, success=True)
        rows = [sample(0, "hit"), delete, sample(1, "pending"), sample(1.25, "miss")]
        transition, = sync.convergence(rows)
        self.assertEqual(375, transition["start_ms"])
        self.assertEqual("rule", transition["group"])
        for invalid in (rows[:-1], [sample(0, "pending")] + rows[1:], rows + [sample(2, "pending")]):
            with self.subTest(invalid=invalid), self.assertRaises(ValueError):
                sync.convergence(invalid)

    def test_writes_require_all_audit_entries(self):
        counts = [dict(calls=64, query="update rule set name = $1"),
                  dict(calls=1, query="delete from rule where id in ($1)"),
                  dict(calls=2, query="insert into instance_info values ($1)"),
                  dict(calls=65, query="insert into operation_record_log (id) values ($1)")]
        sync.check_writes(counts)
        counts[-1]["calls"] -= 1
        with self.assertRaises(ValueError):
            sync.check_writes(counts)

    def test_multi_group_writes_require_selector_and_rule_updates(self):
        counts = [dict(calls=32, query="update rule set name = $1"),
                  dict(calls=32, query="update selector set selector_name = $1"),
                  dict(calls=1, query="delete from selector where id in ($1)"),
                  dict(calls=1, query="delete from rule where id in ($1)"),
                  dict(calls=66, query="insert into operation_record_log (id) values ($1)")]
        sync.check_writes(counts, groups="multi")
        for index in range(len(counts)):
            broken = [dict(row) for row in counts]
            broken[index]["calls"] -= 1
            with self.subTest(index=index), self.assertRaises(ValueError):
                sync.check_writes(broken, groups="multi")

    def test_missing_snapshot_reports_only_active_selects_for_the_affected_table(self):
        after = {
            "rule": dict(calls=1, query="SELECT selector_id FROM rule WHERE namespace_id = $1"),
            "changed": dict(calls=2, query="SELECT id, name\nFROM selector WHERE namespace_id = $1"),
            "idle": dict(calls=0, query="SELECT selector_name FROM selector WHERE namespace_id = $1"),
            "update": dict(calls=1, query="UPDATE selector SET name = $1"),
        }
        with self.assertRaisesRegex(ValueError, "namespace selector SELECT") as error:
            sync.sql_delta({}, after, groups="multi")
        self.assertIn("select id, name from selector where namespace_id = $1", str(error.exception))
        self.assertNotIn("selector_id", str(error.exception))
        self.assertNotIn("selector_name", str(error.exception))
        self.assertNotIn("update selector", str(error.exception))

    def test_sql_counts_exclude_transactions_and_previous_calls(self):
        rule_query = "SELECT id, selector_id\nFROM rule WHERE namespace_id = $1"
        sel_query = "SELECT id, selector_name\nFROM selector WHERE namespace_id = $1"
        before = {"a": dict(calls=6, query=rule_query)}
        after = {"a": dict(calls=10, query=rule_query), "b": dict(calls=4, query="COMMIT"),
                 "c": dict(calls=1, query="UPDATE rule SET name = $1")}
        delta = sync.sql_delta(before, after)
        self.assertEqual(5, sum(row["calls"] for row in delta))
        self.assertEqual(4, sum(row["calls"] for row in delta if row["snapshot"]))
        for left, right in ((after, before), (after, {}), ({}, {"c": after["c"]})):
            with self.assertRaises(ValueError):
                sync.sql_delta(left, right)
        with self.assertRaises(ValueError):
            sync.sql_delta(before, after, groups="multi")
        multi_after = dict(after, d=dict(calls=3, query=sel_query))
        multi_delta = sync.sql_delta(before, multi_after, groups="multi")
        self.assertEqual(7, sum(row["calls"] for row in multi_delta if row["snapshot"]))
        self.assertEqual(4, sum(row["calls"] for row in multi_delta if row["group"] == "rule"))
        self.assertEqual(3, sum(row["calls"] for row in multi_delta if row["group"] == "selector"))

    def test_selector_payload_keeps_dto_fields_only(self):
        selector = dict(id="1", pluginId="5", name="/sel0", matchMode=0, type=1, sort=1, enabled=True,
                        logged=False, continued=True, matchRestful=False, handle="[]", typeName="custom",
                        discoveryVO={"id": "d1"})
        payload = sync.selector_payload(selector, "ns-1", "/sel0/s0/v1")
        self.assertEqual("ns-1", payload["namespaceId"])
        self.assertEqual([dict(paramType="uri", operator="match", paramName="/", paramValue="/sel0/s0/v1")],
                         payload["selectorConditions"])
        self.assertNotIn("typeName", payload)
        self.assertNotIn("discoveryVO", payload)

    def test_convergence_tracks_group_and_rejects_invalid_workload_names(self):
        rows = [
            dict(kind="probe", key="w1-n0-sel0", group="selector", path="/sel0/s0/v1", start=0, end=0.05, success=False),
            dict(kind="put", key="w1-n0-sel0", group="selector", start=1, end=1.2, success=True),
            dict(kind="probe", key="w1-n0-sel0", group="selector", path="/sel0/s0/v1", start=1.1, end=1.15, success=True),
        ]
        transition, = sync.convergence(rows)
        self.assertEqual("selector", transition["group"])
        with self.assertRaises(ValueError):
            sync.path(0, 1, "unknown")
        with self.assertRaises(ValueError):
            sync.trace(100, pattern="unknown")
        with self.assertRaises(ValueError):
            sync.trace(100, groups="unknown")
        with self.assertRaises(ValueError):
            sync.check_writes([], groups="unknown")

    def test_refreshes_seeded_namespaces_before_starting_gateways(self):
        lab = Mock()
        lab.gateways.side_effect = TimeoutError("stop before warmup")
        with patch("sync.seed", lab.seed), self.assertRaisesRegex(TimeoutError, "stop before warmup"):
            sync.run(lab, Mock(pattern="sustained", groups="multi"))
        self.assertEqual([
            call.seed(lab, "multi"),
            *(call.api("POST", "/namespace-plugin/syncPluginAll", {"namespaceId": ns}) for ns in sync.NAMESPACES),
            call.gateways(),
        ], lab.mock_calls)

    def test_register_matches_exact_selector_name(self):
        with tempfile.TemporaryDirectory() as directory:
            lab = Lab(Path(directory) / "run", "sync")
            calls = []

            def fake_api(method, url, data=None):
                calls.append((method, url, data))
                if url.startswith("/namespace-plugin/all/"):
                    return [dict(id="5", name="divide")]
                if url.startswith("/selector?"):
                    return dict(dataList=[dict(id="s-other", name="/sel00"), dict(id="s-0", name="/sel0")])
                if url.startswith("/rule?"):
                    return dict(dataList=[dict(id="r-0", selectorId="s-0")])
                if url == "/rule/r-0":
                    return dict(id="r-0", selectorId="s-0")
                return "success"

            lab.api = fake_api
            rule = lab.register("ns-1", app="http-benchmark-sel0", context="/sel0", rule_name="sel0")
            self.assertEqual("s-0", rule["selectorId"])
            meta_call = next(data for method, url, data in calls if url == "/shenyu-client/register-metadata")
            self.assertEqual("/sel0/**", meta_call["path"])
            self.assertEqual("sel0", meta_call["ruleName"])


class DriverTest(unittest.TestCase):
    def test_reject_invalid_counts(self):
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            benchmark.parse_args(["sync", "--output", "new", "--rounds", "0"])

    def test_sync_cannot_silently_ignore_duration(self):
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            benchmark.parse_args(["sync", "--output", "new", "--seconds", "5"])

    def test_sync_pattern_and_groups_options(self):
        default_args = benchmark.parse_args(["sync", "--output", "new"])
        self.assertEqual("burst", default_args.pattern)
        self.assertEqual("rule", default_args.groups)
        args = benchmark.parse_args(["sync", "--output", "new", "--pattern", "sustained", "--groups", "multi"])
        self.assertEqual("sustained", args.pattern)
        self.assertEqual("multi", args.groups)
        for bad in (["shadow", "--output", "new", "--pattern", "sustained"],
                    ["shadow", "--output", "new", "--groups", "multi"]):
            with self.subTest(bad=bad), contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
                benchmark.parse_args(bad)

    def test_select_one_shadow_case(self):
        args = benchmark.parse_args(["shadow", "--output", "new", "--mode", "slow"])
        self.assertEqual("slow", args.mode)
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            benchmark.parse_args(["sync", "--output", "new", "--mode", "slow"])

    def test_mismatched_images_rejected(self):
        def image(rev):
            return json.dumps([dict(Id=rev, Config=dict(Labels={"org.opencontainers.image.revision": rev}))])
        with patch.dict(os.environ, ADMIN_IMAGE="admin", GATEWAY_IMAGE="gateway"), \
                patch("subprocess.check_output", side_effect=[image("a"), image("b")]), self.assertRaises(ValueError):
            benchmark.configure(None, None)

    def test_teardown_on_failure_and_no_overwrite(self):
        with tempfile.TemporaryDirectory() as directory:
            lab = Lab(Path(directory) / "run", "sync")
            lab.compose = Mock(return_value=lab.env["LAB_PASSWORD"])
            with self.assertRaisesRegex(RuntimeError, "injected"), lab:
                raise RuntimeError("injected")
            lab.compose.assert_called_with("down", "--volumes", "--timeout", "3")
            self.assertNotIn(lab.env["LAB_PASSWORD"], (lab.output / "failure.log").read_text())
            with self.assertRaises(FileExistsError), lab:
                self.fail("overwrote an existing run")

    def test_nearest_rank_and_invalid_primary(self):
        self.assertEqual(99, traffic.percentile(list(range(1, 101)), 99))
        with self.assertRaises(ValueError):
            traffic.summarize([dict(success=False)], 10)

    def test_cooldown_accepts_zero_and_rejects_negative(self):
        self.assertEqual(0, benchmark.parse_args(["sync", "--output", "new"]).cooldown)
        self.assertEqual(90, benchmark.parse_args(["sync", "--output", "new", "--cooldown", "90"]).cooldown)
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            benchmark.parse_args(["sync", "--output", "new", "--cooldown", "-1"])

    def test_schedule_uses_high_resolution_perf_counter(self):
        ticks = iter([10.0, 10.0, 10.1, 10.1002, 10.1007])
        with patch("traffic.time.perf_counter", side_effect=lambda: next(ticks)), \
                patch("traffic.time.time", return_value=1000.0), \
                patch("traffic.time.sleep"):
            epoch, rows = traffic.schedule([(0.0, "req")], lambda event: dict(success=True, event=event))
        self.assertAlmostEqual(1000.1, epoch, places=6)
        self.assertEqual(1, len(rows))
        self.assertAlmostEqual(0.5, rows[0]["ms"], places=3)

    def test_resource_interval_must_cover_load(self):
        with tempfile.TemporaryDirectory() as directory:
            lab = Lab(Path(directory), "healthy")
            lab.compose = Mock(return_value="1000,1000000,300,0,32\n2000,501000000,400,4,56")
            result = traffic.resources(lab, "gateway", 1, 1)
            self.assertEqual(0.5, result["cpu_cores"])
            self.assertEqual(100, result["allocated_bytes"])
            with self.assertRaises(ValueError):
                traffic.resources(lab, "gateway", 1, 9)


if __name__ == "__main__":
    unittest.main()
