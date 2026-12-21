# http-client-registration

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9212

## Requirements

### Requirement: Validate HTTP registration requests before publication

Admin MUST require nonblank appName and rpcType for metadata, URI and offline, plus path for metadata. API documents require nonblank contextPath, apiPath and rpcType and non-null httpMethod and eventType. Discovery requires nonblank selectorName, name, discoveryType, serverList and pluginName. MCP requires nonblank mcpConfig and a valid metaDataRegisterDTO.

#### Scenario: Invalid registration

- **WHEN** a body is empty or a required value is missing, null or blank
- **THEN** Admin returns HTTP 400 and publishes no event

#### Scenario: Invalid nested metadata

- **WHEN** MCP metadata has a blank path
- **THEN** the error identifies metaDataRegisterDTO.path and no event is published

#### Scenario: Valid registration

- **WHEN** a valid request passes authorization and applicable fencing checks
- **THEN** Admin publishes the event once and returns the existing enqueue acknowledgement

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9212#issuecomment-7869045999

### Requirement: Preserve legacy registration payloads and namespace handling

Admin MUST support legacy payloads without adding framework dependencies or namespace fields to protocol DTOs.

#### Scenario: Legacy optional fields

- **WHEN** otherwise valid metadata, URI or offline requests omit host or contextPath or supply null or empty strings
- **THEN** validation accepts them but rejects whitespace-only values with HTTP 400

#### Scenario: Metadata rule name

- **WHEN** top-level or MCP metadata has an absent, null or empty ruleName
- **THEN** Admin uses path as ruleName and rejects whitespace-only rule names

#### Scenario: Namespace defaults

- **WHEN** a registration DTO with a top-level namespaceId has a null namespaceId
- **THEN** Admin applies the system default and preserves supplied non-null values

#### Scenario: API document authorization

- **WHEN** machine access checks are enabled for v1 API document registration
- **THEN** Admin checks registration permission and default namespace membership before publication without adding a namespace field

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9212#issuecomment-7869046725
