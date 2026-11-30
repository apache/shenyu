# divide-developer-routing-profiles

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8738

## Requirements

### Requirement: Isolate authenticated developer traffic within configured Divide service pools

An opted-in Divide selector MUST isolate authenticated developer overrides by namespace, service and discovered label, retain the configured balancing and admission policy, expose bounded routing reasons and honor its explicit shared-fallback or strict policy throughout a request.

#### Scenario: One namespace and one policy per service

- **WHEN** an operator enables profiles through namespace Divide configuration for a registered selector, defines Alice and Bob overrides for user-service and leaves order-service unenrolled
- **THEN** the existing selector and rules handle both developers and shared traffic. The ordinary configured order-service route keeps its existing behavior. No per-developer selector, rule or arbitrary target URL is required.

#### Scenario: Identity and scope

- **WHEN** the same URI is requested successively with authenticated principals Alice and Bob, with an unknown or missing principal, or with a caller-supplied identity or target override
- **THEN** resolve the trusted WebFlux principal for this subscription and namespace. Only a configured principal may use its configured personal label. Anonymous, unknown and non-overriding principals use only the explicitly labelled shared pool on participating selectors. A request, affinity cookie or operation override cannot select a peer outside the resolved pool.

#### Scenario: Discovery and first-attempt fallback

- **WHEN** the chosen personal members are absent, unhealthy, drained, removed or entirely blocked by the circuit breaker
- **THEN** strict mode returns HTTP 503. Shared fallback may select the eligible explicitly labelled shared pool before dispatch and returns HTTP 503 if it is also unavailable. Unlabelled members and another developer’s members are ineligible. Subsequent label updates, re-registration or restart take effect on the current discovery snapshot without restarting the gateway.

#### Scenario: Retry, failover and half-open probes

- **WHEN** the selected partition encounters a retry, a same-address retry after removal or relabelling, a failover candidate or a half-open circuit breaker
- **THEN** the attempt can use only an admissible current member of the originally resolved selector and partition. Never change personal to shared after dispatch. Use the configured balancing and existing admission and probe ownership inside the partition.

#### Scenario: Validation, reload and disable

- **WHEN** an operator submits malformed or oversized profile configuration, a cross-namespace service reference or an enabled canary on a participating selector, or conflicting updates reach a gateway in different orders
- **THEN** Admin rejects the invalid configuration before publishing it. A gateway cannot dispatch conflicting profile and canary traffic outside the declared subset. Valid replacement and removal release obsolete subset registrations. With profiles disabled, existing Divide behavior applies, including to unlabelled deployments.

#### Scenario: Observable operation

- **WHEN** an operator exercises personal selection, ordinary shared selection, initial shared fallback or a strict miss using the documented Admin operations and runnable example
- **THEN** the gateway exposes a bounded reason for each decision without emitting a developer identity as a metric dimension. Operators can verify identity isolation, relabel a service and disable the policy through the existing sync path.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8738#issuecomment-7273679482
