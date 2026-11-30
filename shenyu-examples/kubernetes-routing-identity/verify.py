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

"""Exercise one independent prototype on a disposable, explicitly selected kind cluster."""
import argparse
from pathlib import Path
from cluster_fixture import Cluster
from identity_fixture import run_java_credential, setup_identity, verify_identity
from routing_fixture import routing


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--kubeconfig", required=True, type=Path)
    p.add_argument("--image", required=True, help="locally loaded, pinned Python image")
    p.add_argument("--master-classpath", type=Path)
    p.add_argument("--credential-jar", type=Path)
    p.add_argument("--java-image")
    p.add_argument("scenario", choices=("routing", "identity"))
    args = p.parse_args()
    cluster = Cluster(args.kubeconfig, args.image)
    if args.scenario == "routing":
        if not args.master_classpath:
            p.error("routing requires --master-classpath")
        routing(cluster, args.master_classpath)
    else:
        if not args.credential_jar or not args.java_image:
            p.error("identity requires --credential-jar and --java-image")
        setup_identity(cluster)
        run_java_credential(cluster, args.credential_jar, args.java_image)
        verify_identity(cluster)


if __name__ == "__main__":
    main()
