# post-waf-recheck

## Purpose

Define the internal contract for re-checking a rewritten request against the existing WAF
configuration before the request reaches upstream plugins. The post-rewrite WAF check
(`postRewriteWaf`) reuses the `waf` plugin data, selectors, rules and handles, participates in
the existing dynamic `sortAfter`/`sortBefore` contract, and stays hidden from Admin.

## Requirements

### Requirement: Re-check rewritten requests with existing WAF configuration

When the exchange has a context attribute and a rewritten raw path is available
(`REWRITE_URI` or `REWRITE_CONTEXT_PATH` is present and non-blank), the gateway MUST run
the post-rewrite WAF check (`PostRewriteWafPlugin`, named `postRewriteWaf`) after the
`rewrite` plugin using the existing WAF plugin data, selectors, rules and handles against
the rewritten effective URI resolved by `RequestUrlUtils.getRewrittenRawPath`. The check
MUST inherit the same WAF model, selector/rule matching, fallback handling and match-cache
behavior as the normal WAF plugin. Existing rewrite URI resolution and request mutation
semantics MUST remain unchanged.

When no rewritten raw path is available, the post-rewrite WAF check MUST invoke the next
plugin directly without additional WAF matching.

#### Scenario: Rewritten URI is rejected by WAF

- **WHEN** the original URI passes the normal WAF check, rewrite changes the URI, and a WAF rule for the rewritten URI rejects the request
- **THEN** the post-rewrite WAF check returns the configured rejection status, such as `403`, before the request reaches the upstream service

#### Scenario: Rewritten URI is allowed

- **WHEN** the original URI passes WAF and the rewritten URI is allowed by the existing WAF model and rules
- **THEN** the post-rewrite WAF check continues the plugin chain using existing WAF behavior

#### Scenario: No rewritten URI is available

- **WHEN** rewrite did not run or no rewritten raw path is available
- **THEN** the post-rewrite WAF check is a pass-through and does not remove or rewrite request state

### Requirement: Internal plugin shares existing lifecycle and stays hidden from Admin

The post-rewrite plugin name MUST be `postRewriteWaf`. It MUST NOT be separately persisted,
configured or shown as a configurable Admin plugin, and MUST NOT have independent plugin-data
or startup configuration state; the existing WAF plugin data governs whether it enforces rules.
The rewrite starter MUST register `postRewriteWaf` alongside `rewrite` under their existing
enablement condition, while the WAF starter registers only `waf` and `WafPluginDataHandler`.

Plugin data, selector, rule and match-cache lookups MUST use the WAF plugin name `waf`
through `AbstractWafPlugin#matchPluginName()`. `AbstractShenyuPlugin#matchPluginName()`
MUST default to `named()`, so plugins that do not override it keep their existing matching
identity. The post-rewrite plugin's identity (`named()` / `getOrder()`) remains
`postRewriteWaf` / `PluginEnum.POST_REWRITE_WAF.getCode()`.

#### Scenario: Shared WAF configuration

- **WHEN** WAF plugin data, selectors, rules or handles change
- **THEN** the normal WAF plugin and the post-rewrite check observe the same updated configuration without separate `postRewriteWaf` configuration rows

#### Scenario: WAF plugin is disabled

- **WHEN** WAF plugin data is missing or disabled, or the WAF starter is disabled
- **THEN** the post-rewrite check does not perform WAF matching, does not enforce WAF rules and does not block the request; disabling the WAF starter removes both plugins

#### Scenario: Admin compatibility

- **WHEN** Admin lists configurable plugin enums or loads existing WAF and rewrite records
- **THEN** `postRewriteWaf` is not exposed as a configurable plugin and existing records require no new columns, seeds or upgrade scripts

### Requirement: Dynamic ordering places the post-WAF check after rewrite

`PostRewriteWafPlugin#sortAfter()` MUST return the set containing `rewrite`;
`PostRewriteWafPlugin#sortBefore()` MUST return the set containing `request`, `hystrix`,
`sentinel`, `generalContext`, `divide` and `springCloud`. `PluginEnum.POST_REWRITE_WAF`'s
default code MUST remain `PluginEnum.REWRITE.code` and is used as `postRewriteWaf`'s
`getOrder()`.

Because `postRewriteWaf` has no Admin `PluginData`, the gateway resolves its SPI anchor
declarations through `ShenyuPluginCatalog` and `PluginOrderResolver`, assigning an effective
order via `ShenyuPlugin#setOrder(int)` without persisting the plugin. Inclusive interval bounds,
equal-order constraint ordering, missing-target handling and fail-closed resolution follow the
shared `plugin-dynamic-sort` contract.

#### Scenario: Rewrite order changes at runtime

- **WHEN** rewrite's configured sort changes and the catalog re-sorts enabled plugins
- **THEN** `postRewriteWaf` remains ordered after `rewrite` and before enabled `request`-stage plugins

#### Scenario: Post-WAF check runs before request mutation

- **WHEN** `postRewriteWaf`, `request` and `rewrite` are enabled
- **THEN** dynamic sorting places `postRewriteWaf` after `rewrite` and before `request`, ignoring any absent anchor target without failing

### Requirement: Response cache ordering recognizes the post-WAF check

`postRewriteWaf` MUST be recognized as a WAF/security plugin by response-cache ordering
alongside the normal WAF plugin, so cache placement does not run ahead of the post-WAF
security check when cache reordering is permitted.

#### Scenario: Cache would run before the post-WAF check

- **WHEN** response cache and `postRewriteWaf` are enabled, cache appears before it, and no uncrossable plugin prevents reordering
- **THEN** the catalog moves cache after the last recognized security plugin, matching the existing handling of the normal WAF plugin

#### Scenario: Uncrossable plugin prevents cache reordering

- **WHEN** an uncrossable plugin lies between response cache and `postRewriteWaf`
- **THEN** existing cache safety rules leave the order unchanged and emit the existing bypass warning instead of crossing that plugin

## Out of scope

- No new WAF model, selector, rule or handle schema is introduced.
- No separate persistence, Admin plugin management, database columns/upgrade scripts or startup configuration property is added for `postRewriteWaf`.
- No general plugin configuration-sharing SPI is added; matching-name reuse remains the protected `AbstractShenyuPlugin#matchPluginName()` hook overridden by `AbstractWafPlugin`.
- Existing rewrite regex, replacement, percentage, metadata handling and original URI resolution are unchanged.
