# gRPC selector clients

Each selector owns one active gRPC client. Discovery updates refresh that client's
resolver. Removing a selector or its upstream data, disabling the plugin, or
removing the plugin retires the active client. Retirement stops admission
immediately and lets admitted calls drain.

The gRPC plugin configuration accepts two positive values:

| Setting | Default | Effect |
| --- | --- | --- |
| `retirementGraceMillis` | `30000` | Grace before the retired channel is forcefully shut down. This value is captured when a client retires. |
| `maxRetiredClientsPerSelector` | `2` | Normal retirement capacity per selector. A lower setting applies to subsequent admissions while already-retired channels drain. |

Missing or non-positive values use the defaults. The gateway checks retired
channels once per second. After grace expires it makes up to three forced
shutdown attempts on successive checks. If shutdown is still pending after these
attempts, a selector at its normal retirement limit can create one active
replacement. The total remains bounded by the retirement limit plus one
channel. All retired channels remain tracked until actual termination.
If an active client was removed and all slots are full, creation waits for a
slot. A new removal cancels that waiting creation. Re-enabling the plugin restores
requested selectors before returning when capacity is available. Deleting the
plugin drops those requests.
An ordinary discovery refresh keeps the existing active client. Calls cancelled
at the grace deadline are never replayed.
