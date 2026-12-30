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

"""Compare the Admin's native and experimental session factories on disposable databases."""

import argparse
import importlib.util
import json
import os
import re
import secrets
import shutil
import subprocess
import tempfile
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PROBE_DIR = Path("shenyu-admin/src/test/java/org/apache/shenyu/admin/mapper")
PROBE_FILES = ("NativeMapperMatrixTest.java", "MapperDialectContract.java")
# Profile, native container port, JDBC subprotocol and principal. H2 uses its application MySQL mode.
JDBC = {
    "mysql": (3306, "mysql", "root"), "pg": (5432, "postgresql", "postgres"),
    "og": (5432, "opengauss", "gaussdb"), "ob": (2881, "oceanbase", "root@test"),
    "oracle": (1521, "oracle", "sqlmatrix"),
}


def test_mapper(root, phase, pilot, env, output):
    test = "PilotMapperMatrixTest" if pilot else "NativeMapperMatrixTest"
    target = root / "shenyu-admin/target"
    report_dir = (target / "mybatis-plus-pilot" if pilot else target) / "surefire-reports"
    report = report_dir / f"TEST-org.apache.shenyu.admin.mapper.{test}.xml"
    previous = report.stat().st_mtime_ns if report.exists() else None
    command = [str(root / "mvnw"), "-B", "-pl", "shenyu-admin", "-am", "test", "-Dtest=" + test,
               "-Dsurefire.failIfNoSpecifiedTests=false", "-Djacoco.skip=true"]
    if pilot:
        command.append("-Pmybatis-plus-pilot")
    evidence = output / (phase + ".xml")
    evidence.unlink(missing_ok=True)
    log = output / (phase + ".log")
    with log.open("w", encoding="utf-8") as stream:
        result = subprocess.run(command, cwd=root, env=env, stdout=stream, stderr=subprocess.STDOUT)
    if result.returncode or not report.exists() or previous == report.stat().st_mtime_ns:
        raise RuntimeError(f"{phase} failed or produced no fresh Surefire result. See {log}")
    suite = ET.parse(report).getroot()
    if any(suite.attrib.get(key) != value for key, value in (("tests", "1"), ("errors", "0"), ("failures", "0"), ("skipped", "0"))):
        raise RuntimeError(f"{phase} did not execute one passing database test. See {log}")
    shutil.copy(report, evidence)
    lines = re.sub(r"\x1b\[[;\d]*m", "", log.read_text(encoding="utf-8", errors="replace")).splitlines()
    return {"status": "passed", "observations": [s.split(" - ", 1)[-1] for s in lines
                                                  if any(k in s for k in ("Mapper matrix ", "Mapper factory ", "Native server "))]}


def compare(base, candidate, profile, url, user, password, output):
    output.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ, SHENYU_MAPPER_PROFILE=profile, SHENYU_MAPPER_URL=url,
               SHENYU_MAPPER_USER=user, SHENYU_MAPPER_PASSWORD=password)
    phases = {}
    for name, root, pilot in [("before-native", base, False), ("after-native", candidate, False), ("after-pilot", candidate, True)]:
        try:
            phases[name] = test_mapper(root, name, pilot, env, output)
        except RuntimeError as error:
            phases[name] = {"status": "failed", "message": str(error)}
        print(f"{profile} {name}: {phases[name]['status']}", flush=True)
    (output / "results.json").write_text(json.dumps(phases, indent=2) + "\n", encoding="utf-8")
    return all(item["status"] == "passed" for item in phases.values())


def load_engines():
    # Keep image digests, startup probes and database-specific SQL clients owned by the existing native matrix.
    spec = importlib.util.spec_from_file_location("native_sql_matrix", ROOT / ".github/scripts/native-sql-matrix.py")
    matrix = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(matrix)
    return matrix


def database(base, profile, output, platform):
    folder = output / profile
    folder.mkdir(parents=True, exist_ok=True)
    (folder / "results.json").unlink(missing_ok=True)
    if profile == "h2":
        return compare(base, ROOT, profile, "", "", "", folder)
    port, subprotocol, user = JDBC[profile]
    matrix = load_engines()
    password = "Mp9!" + secrets.token_hex(12)
    engine = matrix.Engine(profile, "mapper", folder, password=password)
    try:
        engine.start(jdbc_port=port, platform=platform)
        schema = matrix.schema_source(profile, "fresh")
        if (base / schema).read_bytes() != (ROOT / schema).read_bytes():
            raise RuntimeError("The before and after deployment schemas differ. Compare each migration separately.")
        engine.sql((base / schema).read_text(encoding="utf-8"), database=False, timeout=480)
        binding = subprocess.check_output(["docker", "port", engine.name, f"{port}/tcp"], text=True).strip()
        if not re.fullmatch(r"127\.0\.0\.1:\d+", binding):
            raise RuntimeError(f"Expected a single loopback port, got {binding!r}")
        url = f"jdbc:{subprotocol}://{binding}/shenyu"
        if profile == "oracle":
            url = f"jdbc:oracle:thin:@//{binding}/FREEPDB1"
        elif profile == "mysql":
            url += "?useSSL=false&allowPublicKeyRetrieval=true"
        return compare(base, ROOT, profile, url, user, "" if profile == "ob" else password, folder)
    except RuntimeError as error:
        raise RuntimeError(str(error).replace(password, "[redacted]")) from None
    finally:
        engine.cleanup(remove_volumes=True)


def baseline_tree(revision, temp):
    commit = subprocess.check_output(["git", "rev-parse", "--verify", "--end-of-options", revision + "^{commit}"],
                                     cwd=ROOT, text=True).strip()
    archive = temp / "baseline.tar"
    subprocess.run(["git", "archive", "-o", archive, commit], cwd=ROOT, check=True)
    base = temp / "before"
    base.mkdir()
    subprocess.run(["tar", "-xf", archive, "-C", base], check=True)
    # Only the native Java probe is shared. No candidate XML, dependencies or factory code enters the baseline.
    for name in PROBE_FILES:
        shutil.copyfile(ROOT / PROBE_DIR / name, base / PROBE_DIR / name)
    wrapper = Path(".mvn/wrapper/maven-wrapper.jar")
    if (ROOT / wrapper).is_file():
        shutil.copyfile(ROOT / wrapper, base / wrapper)
    return base


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("--baseline", required=True, help="Git revision before the mapper changes")
    args.add_argument("--database", choices=["h2", *JDBC], action="append", help="repeat to select databases; default is all six")
    args.add_argument("--platform", help="optional Docker platform for the selected engine(s)")
    args.add_argument("--output", required=True, type=Path, help="Maven logs, Surefire reports and per-database results")
    opts = args.parse_args()
    results = []
    with tempfile.TemporaryDirectory(prefix="shenyu-mapper-baseline-") as directory:
        base = baseline_tree(opts.baseline, Path(directory))
        for profile in opts.database or ["h2", *JDBC]:
            results.append(database(base, profile, opts.output.resolve(), opts.platform))
    return 0 if all(results) else 1


if __name__ == "__main__":
    raise SystemExit(main())
