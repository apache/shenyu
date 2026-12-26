# post-waf-recheck

## Purpose

Define the internal post-processing contracts for re-checking a rewritten request against WAF
rules and for handling root-path redirects from the redirect plugin. Both behaviors reuse existing
plugin configuration, participate in dynamic plugin ordering, and are hidden from Admin.

The post-rewrite WAF check (`postRewriteWaf`) and the post-redirect WAF check (`postRedirectWaf`)
guard rewritten requests and root-path redirect targets respectively, before `redirectDispatcher`
redispatches the mutated request. Root-path redirect handling reuses the redirect plugin's matched
`RedirectHandle` without introducing a separate configuration model.

## Requirements

### Requirement: Re-check rewritten requests and root-path redirects with existing WAF configuration

When the exchange has a context attribute and a rewritten raw path is available
(`REWRITE_URI` or `REWRITE_CONTEXT_PATH` is present and non-blank), the gateway MUST run
the post-rewrite WAF check (`PostRewriteWafPlugin`, named `postRewriteWaf`) after the
`rewrite` plugin using the existing WAF plugin data, selectors, rules and handles against
the rewritten effective URI resolved by the existing rewrite-path resolution. The check
MUST inherit the same WAF model, selector/rule matching, fallback handling and match-cache
behavior as the normal WAF plugin. Existing rewrite URI resolution and request mutation
semantics MUST remain unchanged.

When no rewritten raw path is available, the post-rewrite WAF check MUST invoke the next
plugin directly without additional WAF matching.

When the exchange has a stashed `RedirectHandle` under `Constants.REDIRECT_HANDLE` whose
`redirectURI` starts with `/`, the gateway MUST run the post-redirect WAF check
(`PostRedirectWafPlugin`, named `postRedirectWaf`) after `redirect` and before
`redirectDispatcher`, using the same WAF configuration, selectors and rules. A handle with a blank
or non-root `redirectURI` MUST be passed through without a WAF check. The check MUST read the
stashed handle without removing it, so `redirectDispatcher` can still consume it, and
`getRawPath()` MUST return the root-path `redirectURI` when present and fall back to the
inherited rewritten raw path otherwise.

#### Scenario: Rewritten URI is rejected by WAF

- **WHEN** the original URI passes the normal WAF check, rewrite changes the URI, and a WAF rule for the rewritten URI rejects the request
- **THEN** the post-rewrite WAF check returns the configured rejection status, such as `403`, before the request reaches the upstream service

#### Scenario: Rewritten URI is allowed

- **WHEN** the original URI passes WAF and the rewritten URI is allowed by the existing WAF model and rules
- **THEN** the post-rewrite WAF check continues the plugin chain using existing WAF behavior

#### Scenario: No rewritten URI is available

- **WHEN** rewrite did not run or no rewritten raw path is available
- **THEN** the post-rewrite WAF check is a pass-through and does not remove or rewrite request state

#### Scenario: The stashed handle is not a root-path redirect

- **WHEN** the stashed handle holds a blank or non-root `redirectURI`
- **THEN** the post-redirect WAF check passes the request through without matching the WAF rules

### Requirement: Internal plugins share existing lifecycle and stay hidden from Admin

The post-rewrite plugin name MUST be `postRewriteWaf` and the post-redirect plugin name
MUST be `postRedirectWaf`. Neither MUST be separately persisted, configured or shown as a
configurable Admin plugin, and neither MUST have independent plugin-data or startup
configuration state; the existing WAF plugin data governs whether both WAF checks enforce
rules. The rewrite starter MUST register `postRewriteWaf` alongside `rewrite`, and the
redirect starter MUST register `postRedirectWaf` alongside `redirect`, under their existing
enablement conditions. The WAF starter registers only `waf` and `WafPluginDataHandler`.

Plugin data, selector, rule and match-cache lookups MUST use the WAF plugin name `waf`
through `AbstractWafPlugin#matchPluginName()`. `AbstractShenyuPlugin#matchPluginName()`
MUST default to `named()`, so plugins that do not override it keep their existing matching
identity. The post-rewrite and post-redirect plugins' identities (`named()` / `getOrder()`)
remain `postRewriteWaf` and `postRedirectWaf`.

The redirect dispatcher plugin name MUST be `redirectDispatcher`. `PluginEnum.REDIRECT_DISPATCHER` MUST have
name `redirectDispatcher` and code `PluginEnum.POST_REDIRECT_WAF.code + 1`. The existing redirect starter MUST
register `redirectDispatcher` alongside `redirect` under the redirect starter's existing enablement
condition, so disabling the redirect starter removes both plugins. `redirectDispatcher`,
`postRewriteWaf` and `postRedirectWaf` MUST NOT be separately persisted, configured, exposed
in Admin plugin enum listings or backed by new database seeds, columns, upgrade scripts or
startup configuration properties. `redirect` MUST remain available while `redirectDispatcher`
is absent from Admin plugin enum listings.

#### Scenario: Shared WAF configuration

- **WHEN** WAF plugin data, selectors, rules or handles change
- **THEN** the normal WAF plugin and both post-WAF checks observe the same updated configuration without separate `postRewriteWaf` or `postRedirectWaf` configuration rows

#### Scenario: WAF plugin is disabled

- **WHEN** WAF plugin data is missing or disabled, or the WAF starter is disabled
- **THEN** the post-rewrite check does not perform WAF matching, does not enforce WAF rules and does not block the request; disabling the WAF starter removes both plugins

#### Scenario: Admin compatibility

- **WHEN** Admin lists configurable plugin enums or loads existing WAF, rewrite and redirect records
- **THEN** `postRewriteWaf`, `postRedirectWaf` and `redirectDispatcher` are not exposed as configurable plugins and existing records require no new columns, seeds or upgrade scripts

### Requirement: Dynamic ordering places post-WAF and root redirect after their targets

Dynamic plugin ordering follows the `plugin-dynamic-sort` contract, including ignoring anchor
targets that are not enabled in the gateway. `PostRewriteWafPlugin#sortAfter()` MUST return the set
containing `rewrite`; `PostRewriteWafPlugin#sortBefore()` MUST return the set containing `request`,
`hystrix`, `sentinel`, `generalContext`, `divide` and `springCloud`.
`PostRedirectWafPlugin#sortAfter()` MUST return the set containing `redirect`;
`PostRedirectWafPlugin#sortBefore()` MUST return the set containing `redirectDispatcher`, `request`,
`hystrix`, `sentinel`, `generalContext`, `divide` and `springCloud`.
`RedirectDispatcherPlugin#sortAfter()` MUST return the set containing `redirect`;
`RedirectDispatcherPlugin#sortBefore()` MUST remain empty.

`PluginEnum.POST_REWRITE_WAF`'s default code MUST remain `PluginEnum.REWRITE.code + 1` and is used as
`postRewriteWaf`'s `getOrder()`; `PluginEnum.POST_REDIRECT_WAF`'s code MUST remain
`PluginEnum.REDIRECT.code + 1` and is used as `postRedirectWaf`'s `getOrder()`;
`PluginEnum.REDIRECT_DISPATCHER`'s code MUST remain `PluginEnum.POST_REDIRECT_WAF.code + 1` and is
used as `redirectDispatcher`'s `getOrder()`. Dynamically sorting enabled plugins MUST place
`postRewriteWaf` after `rewrite`, `postRedirectWaf` after `redirect` and before `redirectDispatcher`,
both before `request` when enabled, so the WAF rechecks guard the root-redirect dispatch path and run
before request mutation. Targets that are not enabled MUST NOT cause sorting to fail.

#### Scenario: Rewrite or redirect order changes at runtime

- **WHEN** rewrite's or redirect's configured sort changes and the catalog re-sorts enabled plugins
- **THEN** the corresponding post-WAF check is inserted after its enabled target, preserving `getOrder()` ordering among any other plugins anchored to the same target

#### Scenario: Post-WAF check guards root redirect

- **WHEN** redirect matches a root-path handle, and both `postRedirectWaf` and `redirectDispatcher` are enabled
- **THEN** `postRedirectWaf` runs after `redirect` and before `redirectDispatcher`, rechecks the WAF rules before `redirectDispatcher` dispatches the mutated request, and a WAF rejection prevents the root redirect dispatch

#### Scenario: Post-WAF check runs before request mutation

- **WHEN** `postRewriteWaf`, `postRedirectWaf`, `request`, and at least one of `rewrite` or `redirect` are enabled
- **THEN** dynamic sorting places each post-WAF check after its target and before `request`, ignoring any absent anchor target without failing

### Requirement: Redirect separates external responses from root-path redispatch

For a matched `RedirectHandle` with a non-blank `redirectURI` that does not start with `/`,
`RedirectPlugin` MUST set the configured raw status code and `Location` header on the response
and complete the response without invoking the successor plugin.

For a matched `RedirectHandle` whose `redirectURI` starts with `/`, `RedirectPlugin` MUST store
the handle temporarily in the exchange and continue the plugin chain instead of mutating or
dispatching the request itself. When the handle is missing, blank or invalid, `RedirectPlugin`
MUST continue the chain unchanged.

#### Scenario: External redirect

- **WHEN** an enabled redirect rule matches with a non-root URI such as `http://example.com/path`
- **THEN** `redirect` writes the configured status and `Location` response and does not call the next plugin

#### Scenario: Root-path redirect

- **WHEN** an enabled redirect rule matches with a URI starting with `/`
- **THEN** `redirect` stores the matched `RedirectHandle` in the exchange and invokes the next plugin

### Requirement: RedirectDispatcherPlugin consumes the stashed handle and redispatches

When the internal redirect dispatcher plugin (`redirectDispatcher`, implemented by `RedirectDispatcherPlugin`)
runs, it MUST remove any stashed `RedirectHandle` from the exchange. If the
removed value is a `RedirectHandle` whose URI starts with `/`, it MUST mutate a copy of the
exchange request to the configured URI and dispatch that mutated exchange through the existing
`DispatcherHandler` without invoking the successor chain. Otherwise it MUST invoke the successor
chain unchanged.

#### Scenario: Stashed root-path redirect is consumed

- **WHEN** `redirect` stores a matched handle with URI `/target?q=1` and `redirectDispatcher` runs
- **THEN** `redirectDispatcher` removes the handle, mutates the request URI to `/target?q=1`, and dispatches the mutated exchange

#### Scenario: No root-path handle is present

- **WHEN** `redirectDispatcher` runs without a stashed handle, or with a blank or non-root URI
- **THEN** it does not dispatch a mutated request and invokes the successor plugin chain

### Requirement: Response cache ordering recognizes the post-WAF checks

The post-rewrite and post-redirect WAF plugins MUST be recognized as WAF/security plugins by
response-cache ordering alongside the normal WAF plugin. They MUST participate in the same cache
safety ordering and uncrossable-plugin safeguards as `waf`, so cache placement does not run ahead
of a post-WAF security check when cache reordering is permitted.

#### Scenario: Cache would run before a post-WAF check

- **WHEN** response cache and a post-WAF check are both enabled, cache appears before it, and no uncrossable plugin prevents reordering
- **THEN** the catalog moves cache after the last recognized security plugin, matching the existing handling of the normal WAF plugin

#### Scenario: Uncrossable plugin prevents cache reordering

- **WHEN** an uncrossable plugin lies between response cache and a post-WAF check
- **THEN** existing cache safety rules leave the order unchanged and emit the existing bypass warning instead of crossing that plugin

## Out of scope

- No new WAF model, selector, rule or handle schema is introduced.
- No separate persistence, Admin plugin management or startup configuration property is added for `postRewriteWaf`, `postRedirectWaf` or `redirectDispatcher`.
- No general plugin configuration-sharing SPI is added; matching-name reuse remains the protected `AbstractShenyuPlugin#matchPluginName()` hook overridden by `AbstractWafPlugin`.
- Existing rewrite regex, replacement, percentage, metadata handling and original URI resolution are unchanged.
- No new redirect handle fields, selector/rule schema or persistence are introduced, and `UriUtils` URI creation or request mutation semantics remain unchanged.
- No independent disablement switch is introduced for `redirectDispatcher`; disabling the redirect starter removes both `redirect` and `redirectDispatcher`.
