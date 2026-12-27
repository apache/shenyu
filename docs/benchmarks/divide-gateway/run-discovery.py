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

"""Compile the two benchmark fixtures and run each representation in a fresh JVM."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
ADMIN = ROOT / "shenyu-admin"
DIVIDE = ROOT / "shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide"
SYNC = ROOT / "shenyu-sync-data-center/shenyu-sync-data-websocket"
PACKAGE = "org.apache.shenyu.admin.listener.websocket"
FIXTURE = ADMIN / "src/test/java" / PACKAGE.replace(".", "/") / "DiscoveryPayloadBenchmark.java"


def run(tool, directory, *args):
    options = directory / (tool + ".args")
    options.write_text("".join('"' + str(arg).replace("\\", "/") + '"\n' for arg in args), encoding="utf-8")
    subprocess.run([str(Path(os.environ["JAVA_HOME"]) / "bin" / tool), "@" + str(options)],
                   cwd=ROOT, check=True, timeout=180)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--reverse", action="store_true")
    args = parser.parse_args()
    out = Path(tempfile.mkdtemp(prefix="discovery-", dir=DIVIDE / "target"))
    print(out, flush=True)
    entries = [str(out)]
    for module in (DIVIDE, SYNC, ADMIN):
        entries.append(str(module / "target/classes"))
        entries.extend((module / "target/discovery-cp.txt").read_text().strip().split(os.pathsep))
    cp = os.pathsep.join(dict.fromkeys(entries))
    run("javac", out, "--release", 17, "-proc:none", "-cp", cp, "-d", out, FIXTURE,
        HERE / "DivideGatewayBenchmark.java", HERE / "DiscoveryConvergenceBenchmark.java")
    logback = out / "logback.xml"
    logback.write_text('<configuration><root level="WARN"/></configuration>', encoding="utf-8")
    cases = [(10, 0)] if args.smoke else [(n, p) for n in (1000, 10000) for p in (0, 768)]
    for i, (size, padding) in enumerate(cases):
        modes = ["full", "compact"]
        if bool(i % 2) != args.reverse:
            modes.reverse()
        for mode in modes:
            csv = out / f"{size}-{padding}-{mode}.csv"
            print(csv.name, flush=True)
            run("java", out, "-Xms1g", "-Xmx1g", "-XX:ActiveProcessorCount=8",
                f"-Dlogback.configurationFile={logback}", "-cp", cp, PACKAGE + ".DiscoveryConvergenceBenchmark",
                size, padding, mode, 2 if args.smoke else 6, csv)


if __name__ == "__main__":
    main()
