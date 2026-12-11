# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements.  See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License.  You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

"""Compile probes with the classpath of the checkout's real Divide reactor tests."""

import argparse
import os
import subprocess
import xml.etree.ElementTree as ET
from pathlib import Path

HERE = Path(__file__).resolve().parent
DIVIDE = Path("shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide")
API = Path("shenyu-plugin/shenyu-plugin-api/target/classes")
STICKY = "org.apache.shenyu.plugin.divide.DivideStickySessionAffinityTest"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--checkout", type=Path, default=HERE.parents[1])
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args()
    repo, out = args.checkout.resolve(), args.out.resolve()
    report = repo / DIVIDE / "target/surefire-reports" / ("TEST-" + STICKY + ".xml")
    suite = ET.parse(report)
    if (
        not suite.findall("testcase")
        or suite.find(".//failure") is not None
        or suite.find(".//error") is not None
    ):
        raise SystemExit("First run the passing DivideStickySessionAffinityTest for this checkout")
    value = suite.find(".//property[@name='java.class.path']").attrib["value"]
    cp = os.pathsep.join(
        str(Path(entry).resolve()) for entry in value.split(os.pathsep) if Path(entry).exists()
    )
    classes = out / "classes"
    classes.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        ["javac", "--release", "17", "-cp", cp, "-d", str(classes), str(HERE / "MasterRouting.java")],
        check=True,
    )
    subprocess.run(
        [
            "javac",
            "--release",
            "17",
            "-cp",
            str(repo / API),
            "-d",
            str(classes),
            str(HERE / "WorkloadCredentialProbe.java"),
        ],
        check=True,
    )
    subprocess.run(
        [
            "jar",
            "--create",
            "--file",
            str(out / "credential-probe.jar"),
            "-C",
            str(classes),
            "WorkloadCredentialProbe.class",
            "-C",
            str(repo / API),
            "org/apache/shenyu/plugin/api/credential",
        ],
        check=True,
    )
    (out / "master-classpath").write_text(os.pathsep.join((str(classes), cp)), encoding="utf-8")


if __name__ == "__main__":
    main()
