#!/usr/bin/env python3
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

"""Guard the protocol fixture and runtime boundary independently of Maven caches."""

import json
import tempfile
import time
import unittest
import xml.etree.ElementTree as ET
import zipfile
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock, patch

from psutil import NoSuchProcess
from websockets.sync.client import connect

from benchmark import error_code, load, main
from fixture import SyncFixture, configuration
from inventory import PLUGINS, inventory


class ProtocolTest(unittest.TestCase):
    def test_snapshot_framing_and_incremental_deletion(self):
        fixture = SyncFixture(12345)
        try:
            with connect(f"ws://127.0.0.1:{fixture.port}/websocket") as client:
                client.send("MYSELF_V1:test-attempt")
                frames = [json.loads(client.recv(timeout=5)) for _ in range(5)]
                self.assertEqual([0, 1, 2, 3, 4], [frame["sequence"] for frame in frames])
                self.assertTrue(all(frame["requestId"] == "test-attempt" for frame in frames))
                self.assertNotIn("payload", frames[-1])
                payloads = [json.loads(frame["payload"]) for frame in frames[:-1]]
                self.assertEqual([True, True, True, False], [data["fullSnapshot"] for data in payloads])
                deadline = time.monotonic() + 5
                while not fixture.connections and time.monotonic() < deadline:
                    time.sleep(0.01)
                fixture.update("RULE", fixture.data["RULE"], "DELETE")
                deletion = json.loads(client.recv(timeout=5))
                self.assertEqual("DELETE", deletion["eventType"])
                self.assertFalse(deletion["fullSnapshot"])
                self.assertEqual([], fixture.data["RULE"])
        finally:
            fixture.close()

    def test_recreation_allocates_a_new_selector_identity(self):
        fixture = SyncFixture(12345)
        try:
            previous = fixture.data["SELECTOR"][0]["id"]
            fixture.update("SELECTOR", fixture.data["SELECTOR"], "DELETE")
            fixture.reset(12346)
            current = fixture.data["SELECTOR"][0]["id"]
            self.assertNotEqual(previous, current)
            self.assertEqual(current, fixture.data["RULE"][0]["selectorId"])
            self.assertEqual(current, fixture.upstreams(12347)[0]["selectorId"])
        finally:
            fixture.close()

    def test_backend_success_and_unrelated_errors_do_not_prove_deletion(self):
        self.assertFalse(error_code(b"upstream-a:ok", -102))
        self.assertFalse(error_code(b'{"code":-119}', -102))
        self.assertTrue(error_code(b'{"code":-102}', -102))


class LoadResultTest(unittest.TestCase):
    @staticmethod
    def summary():
        return {"state": {"testRunDurationMs": 25000}, "metrics": {
            "http_reqs": {"values": {"count": 2000, "rate": 80}},
            "successful_requests": {"values": {"count": 1800, "rate": 72}},
            "http_req_duration": {"values": {"p(99)": 200}},
        }}

    def run_load(self, summary, returncode=99, duration=20):
        with tempfile.TemporaryDirectory() as temp:
            output = Path(temp) / "load"
            def start(*args, **kwargs):
                if summary is not None:
                    Path(kwargs["env"]["SUMMARY"]).write_text(json.dumps(summary), encoding="utf-8")
                return Mock(returncode=returncode, poll=Mock(return_value=returncode))
            with patch("benchmark.subprocess.Popen", side_effect=start):
                return load(SimpleNamespace(k6="k6", p99_ms=100), "http://127.0.0.1/bench/ok",
                            b"upstream-a", 100, duration, output)

    def test_throughput_includes_graceful_stop_time(self):
        result = self.run_load(self.summary())
        self.assertEqual(72, result["successful_rps"])
        self.assertEqual(25, result["measurement_duration_s"])
        self.assertGreaterEqual(result["load_process_elapsed_s"], 0)
        self.assertEqual(20, result["offered_duration_s"])
        self.assertEqual(100, result["offered_rps"])
        self.assertEqual(2000, result["requests"])
        self.assertEqual(200, result["errors"])
        self.assertEqual(0, result["dropped_iterations"])
        self.assertFalse(result["thresholds_passed"])

    def test_successful_run_preserves_the_threshold_result(self):
        summary = self.summary()
        summary["metrics"]["successful_requests"]["values"] = {"count": 2000, "rate": 80}
        summary["metrics"]["http_req_duration"]["values"]["p(99)"] = 80
        result = self.run_load(summary, 0)
        self.assertTrue(result["measurement_valid"])
        self.assertTrue(result["thresholds_passed"])
        self.assertEqual(80, result["successful_rps"])
        self.assertEqual(0, result["errors"])

    def test_k6_success_outside_the_measurement_window_cannot_pass(self):
        for measured_ms in (18_999, 26_001, 173_050):
            with self.subTest(measured_ms=measured_ms):
                summary = self.summary()
                summary["state"]["testRunDurationMs"] = measured_ms
                summary["metrics"]["successful_requests"]["values"]["count"] = 2000
                summary["metrics"]["http_req_duration"]["values"]["p(99)"] = 80
                result = self.run_load(summary, 0)
                self.assertFalse(result["thresholds_passed"])
                self.assertFalse(result["measurement_valid"])
                self.assertEqual(measured_ms / 1000, result["measurement_duration_s"])
                self.assertAlmostEqual(2_000_000 / measured_ms, result["successful_rps"])

    def test_measurement_window_includes_both_boundaries_at_a_non_default_duration(self):
        for measured_ms, expected in ((5_999, False), (6_000, True), (13_000, True), (13_001, False)):
            with self.subTest(measured_ms=measured_ms):
                summary = self.summary()
                summary["state"]["testRunDurationMs"] = measured_ms
                result = self.run_load(summary, returncode=0, duration=7)
                self.assertEqual(expected, result["measurement_valid"])
                self.assertEqual(expected, result["thresholds_passed"])

    def test_threshold_failure_remains_a_valid_sweep_point(self):
        summary = self.summary()
        summary["metrics"]["dropped_iterations"] = {"values": {"count": 10}}
        result = self.run_load(summary, 99)
        self.assertTrue(result["measurement_valid"])
        self.assertFalse(result["thresholds_passed"])
        self.assertEqual(10, result["dropped_iterations"])
        self.assertEqual(72, result["successful_rps"])

    def test_zero_successes_is_valid_when_requests_completed(self):
        summary = self.summary()
        summary["metrics"]["successful_requests"]["values"] = {"count": 0, "rate": 0}
        result = self.run_load(summary, 99)
        self.assertFalse(result["thresholds_passed"])
        self.assertEqual(0, result["successful_rps"])
        self.assertEqual(2000, result["errors"])

    def test_generator_failures_are_not_saturation_evidence(self):
        for code in (1, 103, 104, 105, 107, 108, 110, -9):
            with self.subTest(returncode=code), self.assertRaisesRegex(RuntimeError, "k6.*exit.*k6.log"):
                self.run_load(self.summary(), code)

    def test_generator_failure_without_summary_reports_exit_code(self):
        with self.assertRaisesRegex(RuntimeError, "k6.*104.*k6.log"):
            self.run_load(None, 104)

    def test_generator_is_reaped_if_gateway_exits_before_initial_sample(self):
        gateway = SimpleNamespace(pid=12345)
        generator = Mock(poll=Mock(return_value=None))
        failure = NoSuchProcess(gateway.pid)
        with tempfile.TemporaryDirectory() as temp:
            output = Path(temp) / "minimal-1" / "warmup"
            with patch("benchmark.subprocess.Popen", return_value=generator), \
                    patch("benchmark.psutil.Process", side_effect=failure), \
                    self.assertRaises(RuntimeError) as raised:
                load(SimpleNamespace(k6="k6", p99_ms=100), "http://127.0.0.1/bench/ok",
                     b"upstream-a", 100, 20, output, gateway)
            self.assertIn(str(output.parent / "gateway.log"), str(raised.exception))
            self.assertIs(failure, raised.exception.__cause__)
        generator.kill.assert_called_once_with()
        generator.wait.assert_called_once_with(timeout=5)

    def test_generator_is_reaped_if_gateway_exits_during_sampling(self):
        gateway = SimpleNamespace(pid=12345)
        generator = Mock(poll=Mock(return_value=None))
        failure = NoSuchProcess(gateway.pid)
        target = Mock()
        target.cpu_times.return_value = (1, 2)
        target.memory_info.side_effect = (SimpleNamespace(rss=1024), failure)
        with tempfile.TemporaryDirectory() as temp:
            output = Path(temp) / "minimal-1" / "load-100"
            with patch("benchmark.subprocess.Popen", return_value=generator), \
                    patch("benchmark.psutil.Process", return_value=target), \
                    patch("benchmark.time.sleep"), self.assertRaises(RuntimeError) as raised:
                load(SimpleNamespace(k6="k6", p99_ms=100), "http://127.0.0.1/bench/ok",
                     b"upstream-a", 100, 20, output, gateway)
            self.assertIn(str(output.parent / "gateway.log"), str(raised.exception))
            self.assertIs(failure, raised.exception.__cause__)
        self.assertEqual(2, target.memory_info.call_count)
        generator.kill.assert_called_once_with()
        generator.wait.assert_called_once_with(timeout=5)

    def test_gateway_exit_during_final_cpu_sample_reports_gateway_log(self):
        gateway = SimpleNamespace(pid=12345)
        generator = Mock(poll=Mock(return_value=0))
        failure = NoSuchProcess(gateway.pid)
        target = Mock()
        target.cpu_times.side_effect = ((1, 2), failure)
        with tempfile.TemporaryDirectory() as temp:
            output = Path(temp) / "minimal-1" / "load-100"
            with patch("benchmark.subprocess.Popen", return_value=generator), \
                    patch("benchmark.psutil.Process", return_value=target), \
                    self.assertRaises(RuntimeError) as raised:
                load(SimpleNamespace(k6="k6", p99_ms=100), "http://127.0.0.1/bench/ok",
                     b"upstream-a", 100, 20, output, gateway)
            self.assertIn(str(output.parent / "gateway.log"), str(raised.exception))
            self.assertIs(failure, raised.exception.__cause__)
        generator.kill.assert_not_called()

    def test_missing_counter_is_not_silently_treated_as_zero(self):
        for name in ("http_reqs", "successful_requests"):
            summary = self.summary()
            del summary["metrics"][name]
            with self.subTest(metric=name), self.assertRaisesRegex(ValueError, "k6 summary"):
                self.run_load(summary)

    def test_invalid_measurement_duration_is_rejected(self):
        for duration in (0, -1, float("nan"), float("inf"), None, True, "25000"):
            summary = self.summary()
            summary["state"]["testRunDurationMs"] = duration
            with self.subTest(duration=duration), self.assertRaisesRegex(ValueError, "k6 summary"):
                self.run_load(summary)

    def test_missing_measurement_duration_is_rejected(self):
        summary = self.summary()
        del summary["state"]
        with self.assertRaisesRegex(ValueError, "k6 summary"):
            self.run_load(summary)

    def test_invalid_dropped_iteration_count_is_rejected(self):
        for dropped in (-1, 0.5, float("inf"), None, True):
            summary = self.summary()
            summary["metrics"]["dropped_iterations"] = {"values": {"count": dropped}}
            with self.subTest(dropped=dropped), self.assertRaisesRegex(ValueError, "k6 summary"):
                self.run_load(summary)

    def test_impossible_request_counts_are_rejected(self):
        for requests, successes in ((0, 0), (-1, 0), (2000, -1), (2000, 2001), (2000, float("nan")), (0.5, 0), (True, 0)):
            summary = self.summary()
            summary["metrics"]["http_reqs"]["values"]["count"] = requests
            summary["metrics"]["successful_requests"]["values"]["count"] = successes
            with self.subTest(requests=requests, successes=successes), self.assertRaisesRegex(ValueError, "k6 summary"):
                self.run_load(summary)


class BenchmarkRunTest(unittest.TestCase):
    def run_benchmark(self, failed_warmups):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            output = root / "report"
            upstream = SimpleNamespace(port=8081, body=b"expected", close=Mock())
            load_paths = []

            def load_result(args, url, body, rate, duration, directory, gateway=None):
                relative = directory.relative_to(output).as_posix()
                load_paths.append(relative)
                return {"offered_rps": rate, "measurement_valid": True, "thresholds_passed": relative not in failed_warmups}

            subprocess = Mock()
            subprocess.run.return_value.stderr = "java fixture"
            subprocess.check_output.return_value = "fixture"
            argv = ["benchmark.py", "--minimal", str(root / "minimal"), "--full", str(root / "full"),
                    "--output", str(output), "--java", "java", "--k6", "k6", "--rates", "200", "500", "--runs", "2"]
            with patch("sys.argv", argv), patch("builtins.print") as printed, patch.multiple(
                    "benchmark", subprocess=subprocess, inventory=Mock(), Upstream=Mock(return_value=upstream),
                    SyncFixture=Mock(), launch=Mock(return_value=(Mock(), Mock(), "http://127.0.0.1", 1)),
                    smoke=Mock(return_value=["routing passed"]), resources=Mock(return_value={}),
                    loaded_classes=Mock(return_value=(1, "jcmd")), stop=Mock(), load=Mock(side_effect=load_result)):
                main()

            report = json.loads((output / "report.json").read_text())
            return load_paths, report["runs"], [call.args[0] for call in printed.call_args_list]

    def test_failed_warmup_skips_only_its_steady_state_loads(self):
        load_paths, runs, messages = self.run_benchmark({"minimal-1/warmup"})
        self.assertEqual(["direct-200", "direct-500", "minimal-1/warmup",
                          "full-1/warmup", "full-1/load-200", "full-1/load-500",
                          "full-2/warmup", "full-2/load-200", "full-2/load-500",
                          "minimal-2/warmup", "minimal-2/load-200", "minimal-2/load-500"], load_paths)
        self.assertFalse(runs[0]["warmup"]["thresholds_passed"])
        self.assertEqual([], runs[0]["loads"])
        for run in runs[1:]:
            self.assertTrue(run["warmup"]["thresholds_passed"])
            self.assertEqual([200, 500], [row["offered_rps"] for row in run["loads"]])
        self.assertTrue(any("minimal run 1:" in message and "warmup=failed loads=skipped" in message for message in messages))

    def test_all_failed_warmups_report_missing_capacity_measurements(self):
        failed = {f"{assembly}-{repeat}/warmup" for assembly in ("minimal", "full") for repeat in (1, 2)}
        _, runs, messages = self.run_benchmark(failed)
        self.assertEqual(4, len(runs))
        self.assertTrue(all(not run["loads"] for run in runs))
        for name in ("minimal", "full"):
            self.assertIn(f"{name}: all 2 warmups failed. No steady-state capacity measurements.", messages)


class InventoryTest(unittest.TestCase):
    @staticmethod
    def jar(directory, artifact):
        with zipfile.ZipFile(directory / "lib" / f"{artifact}-1.jar", "w") as archive:
            archive.writestr(f"META-INF/maven/org.apache.shenyu/{artifact}/pom.properties",
                             f"groupId=org.apache.shenyu\nartifactId={artifact}\nversion=1\n")
            archive.writestr("META-INF/LICENSE", "Apache-2.0")

    def test_runtime_provider_leaks_are_rejected(self):
        with tempfile.TemporaryDirectory() as temp:
            directory = Path(temp)
            for name in ("lib", "conf", "licenses"):
                (directory / name).mkdir()
            for name in ("LICENSE", "NOTICE", "conf/application.yml"):
                (directory / name).write_text("fixture", encoding="utf-8")
            for artifact in PLUGINS | {"shenyu-sync-data-api", "shenyu-sync-data-websocket"}:
                self.jar(directory, artifact)
            result = inventory(directory, minimal=True)
            self.assertEqual(7, result["jar_count"])
            self.assertTrue(all(jar["sha256"] and jar["embedded_legal_files"] for jar in result["jars"]))
            self.jar(directory, "shenyu-sync-data-etcd")
            with self.assertRaisesRegex(ValueError, "synchronization inventory"):
                inventory(directory, minimal=True)
            (directory / "lib" / "shenyu-sync-data-etcd-1.jar").unlink()
            self.jar(directory, "shenyu-registry-zookeeper")
            with self.assertRaisesRegex(ValueError, "Registry implementation"):
                inventory(directory, minimal=True)

    def test_assembly_stays_out_of_the_default_reactor(self):
        root = Path(__file__).resolve().parents[3]
        namespace = {"m": "http://maven.apache.org/POM/4.0.0"}
        pom = ET.parse(root / "pom.xml").getroot()
        self.assertNotIn("shenyu-bootstrap-http", [node.text for node in pom.findall("m:modules/m:module", namespace)])
        profile = pom.find("m:profiles/m:profile[m:id='minimal-http']", namespace)
        self.assertEqual("shenyu-bootstrap-http", profile.find("m:modules/m:module", namespace).text)


if __name__ == "__main__":
    unittest.main()
