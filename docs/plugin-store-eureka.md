<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements.  See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License.  You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Eureka plugin-store migration

Prepared cutover for apache/shenyu#7596. The receiving extension owns
shenyu-registry-eureka and shenyu-spring-boot-starter-registry-eureka.
The main-repository removal can be reviewed before publication, but must not merge until compatible artifacts are
published and the complete Admin/gateway deployment gate below passes.
Source preparation, local snapshot installation and this guide are not publication.

## Compatibility and ownership

Development validation uses store 2.7.1-SNAPSHOT against the current core snapshot,
Microsoft OpenJDK 17 and Netflix eureka-client/eureka-client-jersey3 2.0.2.
The disposable server uses ShenYu's Spring Cloud Eureka example (4.1.2).
These are development coordinates and test scope, not a released compatibility matrix.
The Spring Cloud consumer example exposes `shenyu-plugin-store.version` for this
development coordinate; override it with the announced compatible store release at cutover.

The provider keeps its packages, non-singleton @Join annotation, eureka type key,
SPI resource and existing lease/registration behavior. Discovery uses the same
IP and port for the initial snapshot and later updates. An instance moving to a
new address publishes the replacement before the old address is removed. When
another instance still serves the old address, the provider keeps it and reports
the takeover as an update. Changes to the upstream payload at an unchanged
address also produce updates.
No core factory dispatch or enum/SQL key changes are needed. It resolves through
ShenyuInstanceRegisterRepositoryFactory with an external provider JAR.
This transfer does not redesign Eureka instance identity, authentication or refresh policy.
In particular, current identity is derived by Eureka's configured instance builder;
do not treat the single-identity update test as certification for multiple replicas
using an identical default identity.

The registry adapter is independent of Spring Cloud backend service discovery.
The generic main-repository Eureka server example and Spring Cloud transport E2E
fixtures remain usable while their broader test ownership is reviewed. They are not
default Admin/bootstrap registry dependencies and do not justify retaining the in-tree
registry provider.

## Install

Use a published store version explicitly announced compatible with the selected
core release. Keep one owner per Maven group/artifact/version. The same provider
coordinates/packages cannot coexist from both repositories on a runtime classpath.

For gateway instance registration, add:

```xml
<dependency>
    <groupId>org.apache.shenyu</groupId>
    <artifactId>shenyu-spring-boot-starter-registry-eureka</artifactId>
    <version>${store.version}</version>
</dependency>
```

The external starter retains bound-port registration and owns provider cleanup on
application-context shutdown. It explicitly excludes
the core starter's old transitive Eureka provider. It contributes its external
provider instead. Other retained compatibility providers may remain on that
starter's classpath; exclude those explicitly if building a minimal assembly.

Admin discovery and SDK deployments that already own their registration/discovery
wiring need the provider rather than the gateway starter:

```xml
<dependency>
    <groupId>org.apache.shenyu</groupId>
    <artifactId>shenyu-registry-eureka</artifactId>
    <version>${store.version}</version>
</dependency>
```

The provider JAR isolates Jersey 3 transport, HK2 and JAX-RS classes under private
packages. This avoids the older Jersey providers found on the full Bootstrap
classpath while retaining shared ShenYu API/SPI class identity. Resolve the complete
runtime dependency closure when installing into lib/ distributions. Do not copy only the provider
JAR or replace retained core API/SPI classes with bundled duplicates.
The source remains ASF/Apache-2.0. Preserve Netflix/Jersey and resolved third-party
licenses/notices in custom binary distributions.

## Enable and verify

Gateway configuration retains its keys:

```yaml
shenyu:
  register:
    enabled: true
    registerType: eureka
    serverLists: http://eureka:8761/eureka/
    props:
      name: shenyu-gateway
      host: gateway
```

The listener uses the actually bound server port unless props.port explicitly
overrides it. Existing SDK register-type=eureka and server-list settings retain
their current meaning; HTTP annotation registration to Admin is a separate flow.
Do not change Admin's HTTP client-registration transport to eureka merely to
enable the instance/discovery adapter.

The starter tests cover disabled-by-default wiring, external SPI construction,
configuration binding and one registration at the bound port. Unit tests retain
the source module's polling and shutdown checks. The opt-in eureka-live Maven
profile launches no fake service: it requires -Deureka.test.url pointing at a
real disposable server and verifies registration, initial discovery, an instance
update/refresh, deregistration and watch shutdown.

Example verification from a checkout with the core Maven wrapper available:

```text
core/mvnw -f store/pom.xml -pl shenyu-extension/shenyu-extension-eureka/shenyu-spring-boot-starter-registry-eureka -am test
core/mvnw -f store/pom.xml -pl shenyu-extension/shenyu-extension-eureka/shenyu-registry-eureka -am verify -Peureka-live -Deureka.test.url=http://127.0.0.1:8761/eureka/
```

The live profile must fail if its server URL is missing/unreachable; ordinary unit
tests do not silently substitute for it. Its CI lane builds the server and core
API artifacts from a pinned main commit, then runs the receiving provider.

## Spring Cloud CI assembly

The retained Spring Cloud integration and E2E fixtures use Eureka discovery in
Admin. After removing the in-tree provider, these fixtures explicitly install the
external candidate into Admin's `ext-lib` directory. The default Admin and
bootstrap images remain independent of the external provider.

The workflows build receiver commit
`9aecddc832e4e6307cc9144382104146300fae39` against the current core checkout's
installed artifacts and version. The helper runs the receiver's unit/SPI tests,
Checkstyle and RAT, then assembles its shaded provider and remaining runtime
dependencies. It reuses dependencies already supplied by Admin by Maven
group/artifact/classifier, records both versions, and excludes classes already
shaded into the provider. Before accepting this reduced classpath, a Java probe
loads the external provider through the real ShenYu SPI and discovers an instance
through its shaded HTTP client against a loopback Eureka response fixture.
This probe checks packaged dependency compatibility; the subsequent Docker
integration/E2E jobs still have to pass their real server and gateway assertions.

To reproduce the preparation after installing the core Admin reactor, check out
that exact receiver commit in a separate directory and run from the core checkout:

```bash
python3 .github/scripts/external-eureka-runtime.py prepare /path/to/store /tmp/shenyu-eureka-runtime
export SHENYU_EUREKA_RUNTIME=/tmp/shenyu-eureka-runtime
```

Use a new output directory. `MAVEN_CONFIG` can supply local Maven settings. The
integration compose file mounts this directory read-only. The Spring Cloud E2E
script verifies the downloaded manifest's core/receiver commits and JAR hashes,
then merges the candidate into the existing MySQL driver mount without removing
the driver. A mismatched or incomplete candidate fails before containers start.
Changing either checkout requires preparing a new candidate.

This fixed source candidate makes the cutover's existing CI fixtures executable
before publication. It is not a released compatibility matrix and does not waive
the coordinated publication or full deployment gates below.

## Cutover gates

1. Merge/review the receiving code and confirm published artifact ownership and
   compatible core/store versions without duplicate coordinates.
2. Run the live provider lane and a complete disposable Eureka + Admin + bootstrap
   environment using only the external runtime provider. Verify gateway instance
   registration at its bound address, discovery, config refresh, deregistration,
   healthy sibling behavior and restart/rollback. Record image/JAR digests and logs.
3. Package main Admin/bootstrap after removal and inspect dependency trees and
   release licenses. Keep other registry implementations and SDK boundary tests green.
4. Publish external artifacts first, then merge the main removal in the coordinated
   release and announce migration/rollback versions. Do not close #7596 before the
   complete deployment and publication evidence exists.

Local evidence on 2026-10-21: seven unit/SPI/starter tests pass with Checkstyle
and RAT, and a separate real-server provider lifecycle test passes. The complete
local process E2E passes 13 checkpoints using actual Eureka, H2 Admin and bootstrap
JVMs with the external provider JAR. It verifies class origins in both server
processes, bound-port registration, discovery/proxying, endpoint refresh and old
endpoint removal, graceful gateway deregistration, gateway restart, healthy sibling
preservation and final route removal. The harness uses a stdin-controlled Spring
context for graceful shutdown on Windows as well as Linux.

The runtime source pair is core cfc267c8b and extension 8bf73dd; the tested registry
JAR SHA-256 is e5fefda48d00b17cf505549e100479b87c04a5d83ca7c0ef6c3547225fc8fc31.
The receiving repository retains the machine-readable process result under its
Eureka e2e/results directory. The CI lane is configured to repeat the live provider
and complete process tests; its configuration alone is not a passing CI result.
Docker image/container execution was not run.

To reproduce the full process harness, first package core Admin, bootstrap and the
retained registry starter with dependency:build-classpath, setting
-Dmdep.outputFile=target/eureka-classpath.txt -DincludeScope=runtime. Package the
external Eureka starter reactor with the same classpath goal. Start the real Eureka
example server, then run e2e/run-local.py with --core, --store, --java, --eureka and
--output paths. The workflow records the complete wrapper commands and retains
redacted process/class-origin logs plus result.json.

## Upgrade and rollback

Back up the Admin database, registry configuration and exact old images/JARs.
Install the complete external closure in staging, remove the in-tree provider
version, and keep the eureka key and application/instance configuration unchanged.
Confirm discovery refresh and route/instance removal after a process dies; do not
infer success from a Maven build or an HTTP registration acknowledgement alone.

For rollback, stop/drain the new processes and restore the last core distribution
that included the provider, removing the external copy. Preserve database/type
keys and Eureka applications. Clean up or expire obsolete instance records using
the deployment's existing lease/identity procedure. Do not clear the whole registry
or run two versions with identical classes in the same JVM.
