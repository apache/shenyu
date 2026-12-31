# How to start the integrated tests

Docker Compose starts the gateway, Admin, and other services required by each test case.
Test sources live under each case module's `src/test` directory.

## Preparation

Install JDK 17, Docker with the Compose plugin, and `curl`. Start Docker before building the images.

## Quick start

Run these commands from the repository root in Bash. This example uses the HTTP integration case.

1. Build and install the ShenYu distributions and images.

   ```bash
   ./mvnw -B clean install -Prelease,docker -Dmaven.javadoc.skip=true -Dmaven.test.skip=true
   ```

2. Build the HTTP example image and the integration gateway image.

   ```bash
   ./mvnw -B -f shenyu-examples/pom.xml -pl :shenyu-examples-http -am \
     clean install -Pexample -Dmaven.javadoc.skip=true -Dmaven.test.skip=true
   ./mvnw -B -f shenyu-integrated-test/pom.xml -pl :shenyu-integrated-test-http -am \
     clean install -Pit -Dmaven.test.skip=true
   ```

3. Start the test stack and wait for the services to respond.

   ```bash
   case_dir=shenyu-integrated-test/shenyu-integrated-test-http
   docker compose -f "$case_dir/docker-compose.yml" up -d
   bash "$case_dir/script/healthcheck.sh"
   ```

4. Run the HTTP integration tests from the same shell.

   ```bash
   ./mvnw -B -f "$case_dir/pom.xml" test -Pit -DfailIfNoTests=true
   ```

5. Stop the test stack when finished.

   ```bash
   docker compose -f "$case_dir/docker-compose.yml" down
   ```

For another Compose-based case, select its Maven module, example images, and case directory.
The [integration test workflow](../.github/workflows/integrated-test.yml) shows how CI selects and builds the examples required by each case.

## Add integration tests

For an existing case, add tests under `shenyu-integrated-test-{plugin}/src/test`
and adjust the case's gateway configuration if needed.

### Add a Compose-based case

1. Register the new module in the [integration test POM](pom.xml). Use the
   [HTTP case](shenyu-integrated-test-http) as a reference for the module POM
   and gateway Dockerfile. The gateway Dockerfile must build the image name
   expected by CI: `apache/<case>:latest`.
2. Add the backend example module under `shenyu-examples` with an `example`
   Maven profile and Dockerfile that builds each backend image referenced by
   the case's Compose file. CI discovers these modules from the image names and
   builds them with `-Pexample`; see
   [shenyu-examples-http](../shenyu-examples/shenyu-examples-http/pom.xml)
   for the profile and image configuration.
3. Define the gateway and required backend services in `docker-compose.yml`.
   Provide `script/healthcheck.sh` and its required `script/services.list`.
   The health check must exit non-zero if a required service does not become
   ready before the timeout; otherwise CI can proceed with unavailable services.
   See the [HTTP health check](shenyu-integrated-test-http/script/healthcheck.sh)
   and its [service list](shenyu-integrated-test-http/script/services.list).
4. Add tests under `src/test`. For tests that configure the gateway,
   [AbstractPluginDataInit](shenyu-integrated-test-common/src/main/java/org/apache/shenyu/integratedtest/common/AbstractPluginDataInit.java)
   provides `initPlugin` and `initSelectorAndRules`. Clean up the configuration
   after the tests.
5. Follow the quick start above with the new module and its backend images.

### Check CI coverage

The [shared workflow](../.github/workflows/integrated-test.yml) runs cases
selected by the [matrix resolver](../.github/scripts/resolve-test-case-matrix.sh).
Add the case to `add_integration_all` and `map_direct_case_path` in the resolver,
then verify that the workflow selects the case and builds its backend images.
If CI changes are needed, follow the
[contribution policy](../docs/ai-assisted-contributions.md) and agree on them
with maintainers before opening a separate infrastructure PR.
