# Redis response-cache resource leases

A namespace can opt its response-cache plugin into connection leases. A cache miss may outlive a configuration update. With leases enabled, the lookup, the upstream response and its asynchronous Redis write use the same backend. A request admitted after a successful replacement reads from the newly selected backend. Concurrent misses only share a fill within their backend generation.

## Configuration

Set the following JSON on the namespace's `cache` plugin in Admin. Use the existing flat Redis fields for the endpoint, password and pool options.

```json
{
  "cacheType": "redis",
  "mode": "standalone",
  "url": "redis.internal:6379",
  "resourceLease": {
    "securityScope": "orders",
    "credentialVersion": "none"
  }
}
```

Use a stable non-secret label for the isolation scope and rotate the credential version alongside a password change. Each label accepts 1–128 ASCII letters, digits, dots, colons, underscores or hyphens. An unauthenticated Redis deployment can use `none`. The gateway distinguishes different effective passwords even if the version was reused. It validates the candidate with an authenticated Redis `PING` before activation. Cluster and Sentinel use the existing semicolon-separated node syntax. Sentinel also requires the `master` name. The existing builder uses plaintext Redis. The opt-in validator rejects TLS options and URI-form endpoints.

Resource limits are local to each gateway process:

```yaml
shenyu:
  plugins:
    cache:
      resource-leases:
        max-resources: 2
        close-timeout: 5s
```

The example shows the defaults. Two slots allow one new backend to prepare while requests finish on its predecessor. Each preparing, active, retiring or closing backend occupies one slot. A long-running response can therefore delay a further replacement. A gateway rejects a replacement at capacity with `CAPACITY`. Once the earlier work has finished and its backend has closed, an administrator with `system:plugin:modify` can send `POST /namespace-plugin/syncPluginAll` with `{"namespaceId":"<gateway namespace>"}`. WebSocket reapplies the full snapshot. A connected HTTP long-polling gateway can retry rejected rows even when their configuration digest is unchanged. If the gateway was reconnecting, send the full sync after the connection resumes. A normal validation failure leaves the previous backend serving traffic. Each gateway validates independently. Inspect the gateway outcome after publishing.

## Rotation, removal and shutdown

For ordinary rotation, publish the new endpoint or credential version with `revokePrevious` omitted or false. Already admitted work completes on its original resource. A rollback is another publication of a known-good configuration and follows the same admission rules.

To stop use of compromised credentials, publish a distinct replacement with `"revokePrevious": true` inside `resourceLease`. This withdraws the old identity and cancels its active subscriptions and child writes, including work shared by another owner of that identity. A failed replacement leaves the revoked identity withdrawn. Resolve the reported failure and explicitly submit a valid configuration.

Disable or remove the plugin to stop new leased work and let admitted work finish. On gateway shutdown the owner stops admission, cancels outstanding work and schedules SDK cleanup on a worker. A failure or timeout during cleanup reports `CLOSE_FAILED` or `CLOSE_TIMEOUT`. A client whose physical disposal is uncertain continues to occupy its slot for the lifetime of the pool. Operators can inspect the gateway outcome and restart the process if an unreleased client permanently consumes capacity.

## Integration with plugins

The existing `PluginDataHandler` and `ICacheBuilder` supply configuration and the installed provider. The optional `SharedResourcePool` in `shenyu-plugin-base` manages its own SDK resources. A provider supplies the full compatibility identity, prepares and validates candidates, and supplies asynchronous disposal. A builder owns partially constructed resources until it returns one to the pool. Take a request lease on subscription and a child lease for independently subscribed work.

The response-cache integration covers plugin-level Redis updates carrying the gateway's namespace ID. HTTP and WebSocket authoritative snapshots withdraw an omitted owner. Memory caches, existing configurations without `resourceLease` and explicit selector-level URL overrides use their existing paths. Other plugins can adopt the pool under their own configuration contracts. The plugin loader retains ownership of installed implementations. SDK cleanup must finish or report its bounded outcome separately from class-loader close. The JVM determines when it can unload classes.
