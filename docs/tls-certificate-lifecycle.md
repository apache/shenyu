<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements. See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License. You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Gateway TLS Certificate Lifecycle

Status: implementation contract for #8065, tracked by the IssueSpec change
`gateway-tls-certificate-lifecycle`.

## Purpose

ShenYu already terminates TLS and selects a certificate per SNI host. Before this change the
certificate itself had no lifecycle: manual PEM files were read once, a Kubernetes Secret change was
only observed through an Ingress change, nothing validated a replacement before it replaced a serving
certificate, and no runtime view reported which certificate was active or when it expires.

This document describes the resulting behavior and the operational limits that remain.

## Configuration

All existing keys are unchanged. `shenyu.netty.http.sni.enabled` still gates the feature.

Manual mode:

```yaml
shenyu:
  netty:
    http:
      sni:
        enabled: true
        mod: manual
        # Re-read the certificate files when their content changes. 0 disables polling.
        reloadIntervalSeconds: 60
        certificates:
          - domain: 'example.com'
            keyCertChainFile: '/etc/shenyu/certs/example.com.pem'
            keyFile: '/etc/shenyu/certs/example.com-key.pem'
```

Kubernetes mode (`mod: k8s`) keeps `defaultK8sSecretNamespace` and `defaultK8sSecretName`.

## Validation and activation

A replacement must pass three checks before it can serve new handshakes: the chain parses, the leaf
private key belongs to the leaf certificate, and the leaf is inside its validity window at activation
time. Key possession is proven by an in-memory TLS handshake built with the same Netty parser the
gateway uses, so a key format accepted by the runtime is accepted here.

Activation builds a new `SslProvider` from the validated bytes and swaps it into the SNI mapping.
A rejected replacement leaves the current provider in place, records one bounded failure on the
catalog entry, and never removes the certificate that is serving traffic.

At startup the first configured manual certificate is the server default. If it is unusable, startup
fails instead of starting without a server certificate; other entries that fail validation are logged
and skipped.

## Rotation

| Source | Trigger | Effect |
| --- | --- | --- |
| Manual files | `reloadIntervalSeconds > 0`, content revision changes | New handshakes use the new certificate without restart |
| Kubernetes Ingress Secret | Secret data changes, even when the Ingress object is unchanged | The affected Ingress is reconciled and its host mapping is rebuilt |
| Kubernetes default Secret | Secret data changes | Host names from the new certificate are republished on the SNI mapping |

Rotation never closes an established connection: an existing session keeps the certificate it
negotiated, and only new handshakes see the replacement. A file or Secret that becomes unreadable or
invalid keeps the previous certificate serving, and a host that an Ingress serves from its own
Secret is not overwritten or removed by default Secret rotation.

Removing a host from an Ingress removes its mapping only when the last Ingress referencing it no
longer does (the existing reference count is preserved). When the removed Ingress owned the mapping
and another Ingress still declares the same host, the surviving declarer reclaims the domain and
publishes its own certificate. When no Ingress declares the host any more and the default Secret in
`mod: k8s` covers it, the default certificate is restored instead of removed; otherwise the mapping
is removed and the pre-SNI fallback applies.

In `mod: manual` the default Secret is not a certificate source, so a Secret change does not replace
a provider loaded from `shenyu.netty.http.sni.certificates`.

## Visibility

With `shenyu.diagnostics.enabled=true`, the diagnostics bundle contains a `tls-certificates`
section: host pattern, subject, issuer, validity window, source identifier, source revision, load
time, seconds to expiry and the last rejection reason. No private keys or certificate bytes appear.

When Micrometer is present, `shenyu.tls.certificate.expiry.seconds{domain}` reports the remaining
validity for each active host; a host that stops being active reports `NaN`.

## Known limits

- The server fallback context used before any SNI match is fixed when the listener starts. Rotating
  the Kubernetes default Secret updates the mapping for the hosts named in its certificate, but a
  client that sends no SNI (or an unknown host) keeps receiving the startup certificate until the
  gateway restarts.
- ACME issuance and renewal are out of scope for this change. The certificate source contract leaves
  room for an externally managed source without changing the activation path.
- SNI host matching prefers an exact host name over a wildcard, a wildcard covers one DNS label,
  and matching is case-insensitive.
- Certificate files must be readable by the gateway process; the private key is held in memory only
  and is never written to logs, diagnostics or configuration exports.

## Related

- Proposal: https://github.com/apache/shenyu/issues/8762
- Design: https://github.com/apache/shenyu/issues/8763
- Implement: https://github.com/apache/shenyu/issues/8764
- Durable spec: `issue-spec/specs/gateway-tls-certificate-lifecycle/spec.md`
