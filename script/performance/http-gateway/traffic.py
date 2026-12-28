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

"""Shared fixed-arrival load, timing and resource accounting."""
import csv
import json
import math
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from lab import request


def save(path, data):
    Path(path).write_text(json.dumps(data, indent=2) + "\n")


def write_csv(path, rows):
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=rows[0].keys())
        writer.writeheader()
        writer.writerows(rows)


def percentile(values, rank):
    return round(sorted(values)[math.ceil(rank * len(values) / 100) - 1], 3)


def primary(port, path):
    status, body, route = request(port, path)
    return status == 200 and route == "primary" and body == "echo:" + path.removeprefix("/bench")


def schedule(events, execute):
    """Submit calls at fixed offsets even if preceding calls are still running."""
    def timed(offset, event):
        start = time.perf_counter()
        result = execute(event)
        end = time.perf_counter()
        return dict(offset=offset, start=start - zero, end=end - zero, ms=(end - start) * 1000, **result)

    with ThreadPoolExecutor(max_workers=64) as pool:
        tasks = []
        zero = time.perf_counter() + 0.1
        epoch = time.time() + zero - time.perf_counter()
        for offset, event in events:
            time.sleep(max(0, zero + offset - time.perf_counter()))
            tasks.append(pool.submit(timed, offset, event))
        rows = [task.result() for task in tasks]
    return epoch, rows


def summarize(rows, seconds):
    if not all(row["success"] for row in rows):
        raise ValueError("Primary status, route or response body changed")
    lag = [(row["start"] - row["offset"]) * 1000 for row in rows]
    return dict(requests=len(rows), qps=round(len(rows) / max(seconds, max(r["end"] for r in rows)), 2),
                p99_ms=percentile([row["ms"] for row in rows], 99), lag_p99_ms=percentile(lag, 99))


def resources(lab, service, epoch, seconds):
    raw = lab.compose("exec", "-T", service, "cat", "/tmp/benchmark.csv")
    (lab.output / (service + ".csv")).write_text(raw + "\n")
    samples = [list(map(int, row)) for row in csv.reader(raw.splitlines())]
    start, end = [min(samples, key=lambda s: abs(s[0] - t * 1000)) for t in (epoch, epoch + seconds)]
    elapsed = end[0] - start[0]
    if abs(start[0] - epoch * 1000) > 300 or abs(elapsed - seconds * 1000) > 300:
        raise ValueError("JVM samples do not cover the measurement interval")
    if any(a < 0 or b < a for a, b in zip(start[1:4], end[1:4])):
        raise ValueError("Missing JVM counters")
    return dict(cpu_cores=round((end[1] - start[1]) / (elapsed * 1e6), 3),
                allocated_bytes=end[2] - start[2], gc_ms=end[3] - start[3],
                peak_used_heap_bytes=max(s[4] for s in samples if start[0] <= s[0] <= end[0]))
