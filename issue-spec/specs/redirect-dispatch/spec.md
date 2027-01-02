# redirect-dispatch

## Purpose

Define the internal contract for redispatched root-path redirects. When a redirect rule targets a
local path, the `redirect` plugin records the matched handle instead of dispatching inline, and a
separate internal plugin `redirectDispatcher` redispatches the mutated request after `redirect`.
The dispatcher has no independent persistence or configuration and stays hidden from Admin.

## Requirements

### Requirement: Root-path redirects are deferred to the redirect dispatcher

When the matched redirect handle's `redirectURI` starts with `/`, `RedirectPlugin` MUST store the
handle in the exchange under `Constants.REDIRECT_HANDLE` and invoke the next plugin instead of
writing the response or dispatching inline. A matched handle whose `redirectURI` does not start
with `/` MUST keep the existing behavior: write the configured status code and `Location` header
and complete the response without invoking the successor plugin. A blank or missing handle MUST
remain a pass-through.

`RedirectDispatcherPlugin` (named `redirectDispatcher`) MUST consume the stashed handle by removing
it from the exchange. When a handle is present and its `redirectURI` is non-blank and starts with
`/`, the plugin MUST mutate the request URI to the redirect target and dispatch the mutated exchange
through `DispatcherHandler#handle`. Otherwise it MUST invoke the next plugin without touching the
request.

#### Scenario: Root-path redirect is redispatched after redirect

- **WHEN** a redirect rule matches and its `redirectURI` is a root path such as `/target`
- **THEN** `redirect` stashes the handle and continues the chain, and `redirectDispatcher` mutates the request to `/target` and dispatches it

#### Scenario: External redirect writes the response directly

- **WHEN** a redirect rule matches and its `redirectURI` is an absolute target such as `https://example.com/target`
- **THEN** `redirect` writes the configured status code and `Location` header, completes the response, and never stashes a handle

#### Scenario: No redirect matched

- **WHEN** no handle is stashed or the stashed handle holds a blank or non-root `redirectURI`
- **THEN** `redirectDispatcher` passes the exchange through to the next plugin without dispatching a mutated request, and the exchange retains no stashed handle

### Requirement: The dispatcher shares existing lifecycle and stays hidden from Admin

The dispatcher name MUST be `redirectDispatcher` and its identity MUST be
`PluginEnum.REDIRECT_DISPATCHER`. It MUST NOT be separately persisted, configured, exposed in Admin
plugin enum listings or backed by new database seeds, columns, upgrade scripts or startup
configuration properties. `redirect` MUST remain available while `redirectDispatcher` is absent
from Admin plugin enum listings. The redirect starter MUST register `redirectDispatcher` alongside
`redirect` under the existing enablement condition.

#### Scenario: Admin compatibility

- **WHEN** Admin lists configurable plugin enums or loads existing redirect records
- **THEN** `redirectDispatcher` is not exposed as a configurable plugin and existing records require no new columns, seeds or upgrade scripts

### Requirement: Dynamic ordering places the dispatcher after redirect

`RedirectDispatcherPlugin#sortAfter()` MUST return the set containing `redirect`; its
`sortBefore()` MUST return the set containing `request`, `hystrix`, `sentinel`,
`generalContext`, `divide` and `springCloud`. `PluginEnum.REDIRECT_DISPATCHER`'s default code MUST
remain `PluginEnum.REDIRECT.code` and is used as the dispatcher's default `getOrder()`.

Because the dispatcher has no Admin `PluginData`, the gateway resolves its anchor declarations
through `ShenyuPluginCatalog` and `PluginOrderResolver` and applies the effective order through
`ShenyuPlugin#setOrder(int)` without persisting the plugin. `RedirectDispatcherPlugin` MUST
override `setOrder(int)` and store the supplied order in a volatile field returned by `getOrder()`,
because without `PluginData` no `BaseDataCache` copy is written. Inclusive interval bounds,
equal-order constraint ordering, missing-target handling and fail-closed resolution follow the
shared `plugin-dynamic-sort` contract.

#### Scenario: Redirect order changes at runtime

- **WHEN** redirect's configured sort changes and the catalog re-sorts enabled plugins
- **THEN** `redirectDispatcher` follows the resolved effective order of `redirect`

#### Scenario: Plugin shares redirect's configured sort

- **WHEN** `redirect` and another enabled plugin such as `divide` share the same configured sort
- **THEN** constraints place `redirectDispatcher` after `redirect` and before its `sortBefore` targets, independent of input order and after a subsequent re-sort

#### Scenario: Redirect conflicts with a sortBefore target

- **WHEN** redirect's configured sort is greater than an enabled `sortBefore` target's sort
- **THEN** the empty order interval fails closed under the shared resolver instead of silently violating the constraint

## Out of scope

- No new redirect model, handle field or selector/rule schema is introduced.
- No separate persistence, Admin plugin management, database columns/upgrade scripts or startup
  configuration property is added for `redirectDispatcher`.
- Redirect rule matching, handle parsing, cache handling and URI construction semantics are
  unchanged.
