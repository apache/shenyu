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

"""Stage only the missing runtime JARs for each etcd sync fixture."""

import os
from pathlib import Path
import shutil
import sys


def dependencies(file):
    return [Path(value) for value in file.read_text().strip().split(os.pathsep) if value.endswith(".jar")]


def artifact(jar):
    # Maven repository paths share the same root. Keep the host version of
    # shared dependencies, distinguishing native classifiers and group IDs.
    module = jar.parent.parent
    prefix = module.name + "-" + jar.parent.name
    if not jar.name.startswith(prefix) or jar.suffix != ".jar":
        raise ValueError(f"Unexpected Maven dependency: {jar}")
    return module, jar.stem[len(prefix):]


def stage(store, output, role, module):
    extension = store / "shenyu-extension/shenyu-extension-etcd"
    target = extension / module / "target"
    host = dependencies(Path(f"shenyu-{role}/target/etcd-host.txt"))
    if not host or any(jar.name.startswith("jetcd-") for jar in host):
        raise ValueError(f"Expected a core {role} classpath without jetcd")
    supplied = {artifact(jar) for jar in host}
    external = dependencies(target / "classpath.txt")
    provider, = target.glob(f"{module}-[0-9]*.jar")
    destination = output / role
    destination.mkdir(parents=True)
    # The reactor supplies sibling etcd modules from their target directories.
    for jar in [provider, *external]:
        if jar.parent.name != "target" and artifact(jar) in supplied:
            continue
        if (destination / jar.name).exists():
            raise ValueError(f"Duplicate runtime file: {jar.name}")
        shutil.copyfile(jar, destination / jar.name)
    required_modules = ["jetcd-core", "shenyu-infra-etcd"]
    if role == "bootstrap":
        required_modules.append("shenyu-sync-data-etcd")
    for required in required_modules:
        if not any(destination.glob(f"{required}-*.jar")):
            raise ValueError(f"Missing {required} for {role}")
    for notice in ["LICENSE", "NOTICE"]:
        shutil.copyfile(extension / notice, destination / ("ETCD-" + notice))


if __name__ == "__main__":
    source, runtime = map(Path, sys.argv[1:])
    stage(source, runtime, "admin", "shenyu-admin-listener-etcd")
    stage(source, runtime, "bootstrap", "shenyu-spring-boot-starter-sync-data-etcd")
