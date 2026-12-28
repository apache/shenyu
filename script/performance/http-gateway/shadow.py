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

"""Check the primary response, shadow receipt and comparison independently."""
import re
import time
from collections import Counter

from lab import NAMESPACES, wait_for
from traffic import primary, resources, schedule, summarize, write_csv

EXPECT = {"off": None, "healthy": "MATCH", "slow": "MATCH", "error": "MISMATCH",
          "timeout": "SHADOW_FAILED", "unavailable": "SHADOW_FAILED"}


def load(port, path, phase, rps, seconds):
    def execute(url):
        return dict(path=url, success=primary(port, url))

    events = ((i / rps, f"{path}?id={phase}-{i}") for i in range(rps * seconds))
    return schedule(events, execute)


def outcomes(logs):
    return Counter(x.upper() for x in re.findall(r" - shadow (\w+) rule=bench-shadow_bench-shadow-rule ", logs))


def validate(mode, count, observed, reports):
    expected = Counter()
    if mode not in ("off", "unavailable"):
        expected.update(f"mirror /live?id=measured-{i}" for i in range(count))
    actual = Counter(line for line in observed.splitlines() if "id=measured-" in line)
    if actual != expected:
        raise ValueError(f"Missing or unexpected shadow receipts: {sum((expected - actual).values())} missing, "
                         f"{sum((actual - expected).values())} unexpected")
    wanted = Counter({EXPECT[mode]: count}) if EXPECT[mode] else Counter()
    if reports != wanted:
        raise ValueError(f"Expected {wanted}, observed {reports}")


def run(lab, args):
    lab.register(NAMESPACES[0])
    port, = lab.gateways()
    wait_for(lambda: primary(port, "/bench/live"))
    direct = lab.port("backend", 8080)
    _, control = load(direct, "/live", "direct", args.rps, args.seconds)
    write_csv(lab.output / "control.csv", control)
    _, warm = load(port, "/bench/live", "warm", args.rps, args.warmup)
    summarize(warm, args.warmup)

    def logs(service):
        return lab.compose("logs", "--no-color", "--no-log-prefix", service)

    time.sleep(1)
    before = outcomes(logs("gateway"))
    epoch, rows = load(port, "/bench/live", "measured", args.rps, args.seconds)
    write_csv(lab.output / "primary.csv", rows)
    time.sleep(1)
    gateway = logs("gateway")
    comparisons = [line for line in gateway.splitlines() if " - shadow " in line]
    (lab.output / "reports.log").write_text("\n".join(comparisons) + "\n")
    reports = outcomes(gateway)
    reports.subtract(before)
    receipts = logs("candidate")
    (lab.output / "candidate.log").write_text(receipts + "\n")
    validate(lab.mode, len(rows), receipts, reports)
    return dict(primary=summarize(rows, args.seconds), direct=summarize(control, args.seconds),
                reports=+reports, gateway=resources(lab, "gateway", epoch, args.seconds))
