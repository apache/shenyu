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


import os
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

from prepare_etcd import stage


class EtcdRuntimeTest(unittest.TestCase):
    def setUp(self):
        temp = TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.addCleanup(os.chdir, Path.cwd())
        os.chdir(temp.name)
        self.extension = Path("store/shenyu-extension/shenyu-extension-etcd")
        self.module = "shenyu-spring-boot-starter-sync-data-etcd"
        self.target = self.extension / self.module / "target"
        self.target.mkdir(parents=True)
        for notice in ("LICENSE", "NOTICE"):
            (self.extension / notice).touch()
        (self.target / f"{self.module}-1.jar").touch()
        host = Path("shenyu-bootstrap/target")
        host.mkdir(parents=True)
        (host / "etcd-host.txt").write_text("repo/io/netty/transport/2/transport-2.jar")
        self.jars = [
            "repo/io/netty/transport/1/transport-1.jar",
            "repo/io/netty/transport/1/transport-1-linux.jar",
            "repo/io/etcd/jetcd-core/1/jetcd-core-1.jar",
            "store/shenyu-infra-etcd/target/shenyu-infra-etcd-1.jar",
            "store/shenyu-sync-data-etcd/target/shenyu-sync-data-etcd-1.jar",
        ]
        for jar in map(Path, self.jars):
            jar.parent.mkdir(parents=True, exist_ok=True)
            jar.touch()

    def prepare(self):
        (self.target / "classpath.txt").write_text(os.pathsep.join(self.jars))
        stage(Path("store"), Path("output"), "bootstrap", self.module)

    def test_reuses_host_version_but_keeps_native_classifier_and_store_modules(self):
        self.prepare()
        files = {p.name for p in Path("output/bootstrap").iterdir()}
        self.assertEqual(files, {
            "ETCD-LICENSE", "ETCD-NOTICE", f"{self.module}-1.jar", "transport-1-linux.jar",
            "jetcd-core-1.jar", "shenyu-infra-etcd-1.jar", "shenyu-sync-data-etcd-1.jar",
        })

    def test_rejects_missing_subscriber(self):
        self.jars.pop()
        with self.assertRaisesRegex(ValueError, "Missing shenyu-sync-data-etcd"):
            self.prepare()


if __name__ == "__main__":
    unittest.main()
