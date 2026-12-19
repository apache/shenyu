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
from unittest.mock import Mock, patch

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

    def test_http_200_alone_is_not_a_route_hit(self):
        with patch("sync.request", return_value=(200, '{"code":-102}', None)):
            self.assertEqual("miss", sync.observe(1, "/bench/live"))
        for response in ((200, "[]", None), (200, '{"code":500}', None),
                         (200, "echo:/wrong", "primary"), (503, "", None)):
            with patch("sync.request", return_value=response), self.assertRaises(ValueError):
                sync.observe(1, "/bench/live")

    def test_writes_require_all_audit_entries(self):
        counts = [dict(calls=64, query="update rule set name = $1"),
                  dict(calls=1, query="delete from rule where id in ($1)"),
                  dict(calls=2, query="insert into instance_info values ($1)"),
                  dict(calls=65, query="insert into operation_record_log (id) values ($1)")]
        sync.check_writes(counts)
        counts[-1]["calls"] -= 1
        with self.assertRaises(ValueError):
            sync.check_writes(counts)

    def test_sql_counts_exclude_transactions_and_previous_calls(self):
        query = "SELECT id, selector_id\nFROM rule WHERE namespace_id = $1"
        before = {"a": dict(calls=6, query=query)}
        after = {"a": dict(calls=10, query=query), "b": dict(calls=4, query="COMMIT"),
                 "c": dict(calls=1, query="UPDATE rule SET name = $1")}
        delta = sync.sql_delta(before, after)
        self.assertEqual(5, sum(row["calls"] for row in delta))
        self.assertEqual(4, sum(row["calls"] for row in delta if row["snapshot"]))
        for left, right in ((after, before), (after, {}), ({}, {"c": after["c"]})):
            with self.assertRaises(ValueError):
                sync.sql_delta(left, right)


class DriverTest(unittest.TestCase):
    def test_reject_invalid_counts(self):
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            benchmark.parse_args(["sync", "--output", "new", "--rounds", "0"])

    def test_sync_cannot_silently_ignore_duration(self):
        with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
            benchmark.parse_args(["sync", "--output", "new", "--seconds", "5"])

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
