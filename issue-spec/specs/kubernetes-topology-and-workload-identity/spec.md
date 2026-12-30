# kubernetes-topology-and-workload-identity

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8777

## Requirements

### Requirement: Bound Kubernetes zone preferences and workload-scoped credential exchange

The two optional designs MUST preserve existing endpoint eligibility and service identity boundaries and MUST state concrete failure behavior proven with runnable prototypes.

#### Scenario: Prefer an eligible zone

- **WHEN** a local endpoint is available, overloaded, missing topology or withdrawn
- **THEN** select only healthy allowed candidates, preserve affinity and canary constraints, use an eligible cross-zone fallback when necessary, and avoid trusting unvalidated metadata.

#### Scenario: Verify the workload and target

- **WHEN** a workload presents a projected token to obtain a bounded upstream credential
- **THEN** validate issuer and audience, service account and namespace, and target binding; reject unrelated identities and audiences, and distinguish provider availability from credential validity.

#### Scenario: Bound failure and rollout

- **WHEN** tokens rotate, credentials expire, a provider becomes unavailable or access is revoked
- **THEN** exercise bounded outcomes against a controlled provider and upstream, record trust assumptions and release gates, and keep the two capabilities separately deployable.

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8777#issuecomment-7279976990
