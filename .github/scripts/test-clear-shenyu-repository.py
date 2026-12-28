#!/usr/bin/env python3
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

"""Verify stale same-version ShenYu artifacts are cleared before installation."""

import subprocess
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).with_name("clear-shenyu-repository.sh").resolve()


class ClearRepositoryTest(unittest.TestCase):
    def test_removes_only_the_requested_version_of_the_project_group(self):
        with tempfile.TemporaryDirectory() as temporary:
            repository = Path(temporary)
            stale = repository / "org/apache/shenyu/removed-module/2.7.3"
            stale.mkdir(parents=True)
            (stale / "removed-module-2.7.3.jar").write_text("stale")
            current = repository / "org/apache/shenyu/kept-module/2.7.3"
            current.mkdir(parents=True)
            (current / "kept-module-2.7.3.pom").write_text("stale")
            other_version = repository / "org/apache/shenyu/kept-module/2.7.2"
            other_version.mkdir(parents=True)
            other_group = repository / "org/apache/other/kept-module/2.7.3"
            other_group.mkdir(parents=True)
            unrelated = repository / "org/apache/shenyu/kept-module/2.7.3-rc1"
            unrelated.mkdir(parents=True)

            result = subprocess.run(["bash", str(SCRIPT), str(repository), "2.7.3"],
                                    capture_output=True, text=True, check=False)

            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertFalse(stale.exists())
            self.assertFalse(current.exists())
            self.assertTrue(other_version.is_dir())
            self.assertTrue(other_group.is_dir())
            self.assertTrue(unrelated.is_dir())

    def test_missing_group_and_arguments(self):
        with tempfile.TemporaryDirectory() as temporary:
            result = subprocess.run(["bash", str(SCRIPT), temporary, "2.7.3"],
                                    capture_output=True, text=True, check=False)
            self.assertEqual(result.returncode, 0, result.stderr)
            result = subprocess.run(["bash", str(SCRIPT), temporary],
                                    capture_output=True, text=True, check=False)
            self.assertNotEqual(result.returncode, 0)


if __name__ == "__main__":
    unittest.main()
