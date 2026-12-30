# ai-proxy-bearer-key

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9488

## Requirements

### Requirement: Accept a proxy key as a Bearer token per converted selector

A converted AI Proxy selector with `proxyEnabled=true` MUST require `X-API-KEY` by default. Setting `proxyBearerEnabled=true` on that selector additionally accepts `Authorization: Bearer <proxy-key>`. Enabling this option requires converted mode and proxy key authentication.

With the option enabled, accept one key per header and require exact agreement if both are supplied. Reject malformed, repeated or conflicting credentials with HTTP 401 before reading the body or contacting the provider. Resolve the key against the matched selector's current enabled mapping. Use the mapping ID for observation and keep the proxy key out of upstream requests and error messages.

#### Scenario: Default admission

- **WHEN** the option is absent or false and only a valid Bearer key is supplied
- **THEN** return 401. A valid X-API-KEY still works independently of Authorization.

#### Scenario: Opted-in admission

- **WHEN** a client presents an enabled key via Bearer, X-API-KEY or both with the same value
- **THEN** admit the request using the same mapping and send only the configured provider credential upstream.

#### Scenario: Ambiguous or invalid credentials

- **WHEN** the headers disagree, are repeated or malformed, or the key is missing, revoked or valid only on a different selector
- **THEN** return an empty 401 before body consumption and upstream dispatch.

#### Scenario: Incompatible configuration

- **WHEN** an operator enables Bearer proxy keys on a passthrough selector or without proxy authentication
- **THEN** reject the selector configuration before forwarding caller credentials.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9488#issuecomment-8142200336
