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

"""Run disposable HTTP gateway comparisons. See docs/performance/http-gateway.md."""
import argparse
import hashlib
import json
import os
import subprocess
import time
from pathlib import Path

import shadow
import sync
from lab import HERE, Lab
from traffic import save


def configure(output, schema):
    images = {}
    for key in ("ADMIN_IMAGE", "GATEWAY_IMAGE"):
        data, = json.loads(subprocess.check_output(["docker", "image", "inspect", os.environ[key]]))
        revision = (data["Config"]["Labels"] or {}).get("org.opencontainers.image.revision")
        if not revision:
            raise ValueError(f"{key} needs a revision label")
        images[key] = dict(revision=revision, image=data["Id"],
                           overlay=data["Config"]["Labels"].get("org.apache.shenyu.benchmark.overlay"))
    if images["GATEWAY_IMAGE"]["revision"] != images["ADMIN_IMAGE"]["revision"]:
        raise ValueError("Admin and gateway must be built from the same revision")
    jdbc = Path(os.environ["PG_JDBC"]).resolve(strict=True)
    os.environ["PG_JDBC"] = str(jdbc)
    save(output / "inputs.json", dict(images=images, jdbc=hashlib.sha256(jdbc.read_bytes()).hexdigest(),
                                     schema=hashlib.sha256(schema.read_bytes()).hexdigest()))
    manifest = output / "manifest.mf"
    manifest.write_text("Premain-Class: Meter\n")
    jar = output / "meter.jar"
    subprocess.run(["javac", "--release", "17", "-d", str(output), str(HERE / "Meter.java")], check=True)
    subprocess.run(["jar", "cfm", str(jar), str(manifest), "-C", str(output), "Meter.class"], check=True)
    os.environ["METER_JAR"] = str(jar.resolve())


def parse_args(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("suite", choices=["shadow", "sync"])
    parser.add_argument("--schema", type=Path, default=HERE.parents[2] / "db/init/pg/create-table.sql")
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--rounds", type=int, default=3)
    parser.add_argument("--rps", type=int, default=100)
    parser.add_argument("--seconds", type=int, help="Shadow load duration. Sync uses a fixed 24s trace.")
    parser.add_argument("--mode", choices=list(shadow.EXPECT), help="Run only this shadow target")
    parser.add_argument("--pattern", choices=list(sync.PATTERNS), help="Sync write arrival pattern (default: burst)")
    parser.add_argument("--groups", choices=list(sync.GROUPS), help="Sync config groups to mutate (default: rule)")
    parser.add_argument("--warmup", type=int, default=9)
    parser.add_argument("--cooldown", type=int, default=0,
                        help="Seconds to pause between cases to let local TIME_WAIT sockets drain")
    args = parser.parse_args(argv)
    if args.suite == "sync" and args.mode:
        parser.error("--mode applies only to shadow traffic")
    if args.suite == "shadow" and (args.pattern is not None or args.groups is not None):
        parser.error("--pattern and --groups apply only to sync")
    if args.suite == "sync" and args.seconds is not None:
        parser.error("The sync trace has a fixed duration")
    if args.suite == "sync":
        args.pattern = args.pattern or "burst"
        args.groups = args.groups or "rule"
    if args.seconds is None:
        args.seconds = sync.SECONDS if args.suite == "sync" else 12
    if min(args.rps, args.rounds, args.seconds, args.warmup) < 1 or args.cooldown < 0:
        parser.error("Counts and durations must be positive, and --cooldown must be non-negative")
    return args


def main():
    args = parse_args()
    args.output.mkdir(parents=True, exist_ok=False)
    configure(args.output, args.schema)
    save(args.output / "args.json", {k: str(v) for k, v in vars(args).items()})
    if args.suite == "sync":
        cases = [("sync", 0), ("sync", 10)]
        run = sync.run
    else:
        cases = [(args.mode, 0)] if args.mode else [(mode, 0) for mode in shadow.EXPECT]
        run = shadow.run
    results = []
    for number in range(1, args.rounds + 1):
        for mode, window in cases:
            if results and args.cooldown:
                time.sleep(args.cooldown)
            name = f"{number}-{mode}-{window}"
            print("Starting", name, flush=True)
            with Lab(args.output / name, mode, window) as lab:
                lab.initialize(args.schema)
                result = dict(case=name, **run(lab, args))
                save(lab.output / "result.json", result)
                print(json.dumps(result), flush=True)
                results.append(result)
        cases.reverse()
    if args.suite == "sync" and len({r["trace"] for r in results}) != 1:
        raise ValueError("Inconsistent traffic or write trace")
    save(args.output / "results.json", results)


if __name__ == "__main__":
    main()
