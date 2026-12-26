# ShenYu Spring Cloud example

The example uses Eureka for service discovery and HTTP to register with
ShenYu Admin. The two endpoints serve different purposes.

## Run locally

1. Start `EurekaServerApplication` in [shenyu-examples-eureka](../shenyu-examples-eureka).
   Its [bootstrap.yml](../shenyu-examples-eureka/src/main/resources/bootstrap.yml)
   sets the server port to `8761`.
2. Start [ShenYu Admin](../../shenyu-admin) on port `9095`. Check that
   `shenyu.register.props.username` and `shenyu.register.props.password` in the
   example match your Admin credentials.
3. Run `ShenyuTestSpringCloudApplication` in this module. It listens on port
   `8884` by default.

If you use different endpoints, update the example's
[application.yml](src/main/resources/application.yml) before starting it.

| Setting | Default |
| --- | --- |
| `eureka.client.serviceUrl.defaultZone` | `http://localhost:8761/eureka/` |
| `shenyu.register.serverLists` | `http://localhost:9095` |

Keep `shenyu.register.registerType` set to `http`. The HTTP client's context path
is configured separately under `shenyu.client.http.props.contextPath` and defaults
to `/springcloud` in this example.

## etcd integration

etcd data synchronization and gateway/SDK instance discovery are external integrations;
see the [plugin-store migration guide](../../docs/plugin-store-etcd.md) for artifacts,
configuration and rollback. Client HTTP API registration remains a separate channel.
The former etcd client/server registration example is archived in plugin-store's
`examples/etcd/legacy` for the pre-cutover release.
