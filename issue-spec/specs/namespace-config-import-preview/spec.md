<!-- issue-spec:type=SPEC id=SPEC-9171001 version=1 -->
# namespace-config-import-preview

Implementation task: [TASK-9173001](https://github.com/apache/shenyu/issues/9173).

## Purpose

Define the long-lived behavior contract for the read-only namespace configuration
import preview.

Proposal Issues:
- https://github.com/apache/shenyu/issues/9171

## Requirements

### Requirement: Read-only namespace configuration import preview

Admin MUST provide `POST /configs/import/preview` for an existing namespace and an
import archive, returning a bounded read-only plan for the supported sections
without writing rows, publishing change events, synchronizing gateways or
creating resources. The plan MUST report deterministic `CREATE`, `REUSE`, `SKIP`
or `REJECT` outcomes with source/target references, reference remapping and
bounded diagnostics, and MUST NOT emit delete or replace actions. Preview and
import MUST share required-field, identity-resolution and rule-handle validation
so that preview outcomes agree with a subsequent import against an unchanged
baseline. Unsupported or unknown sections MUST be reported without parsing and
make `fullyValidated` false. The import endpoint MUST remain backward compatible
with an optional advisory preview token.

#### Scenario: Read-only preview

- **WHEN** an operator previews a valid archive for an existing namespace
- **THEN** the response contains the preview report and no database row, audit
  log, change event, gateway sync or resource is created or modified

#### Scenario: Supported, global and unsupported sections

- **WHEN** the archive contains supported plugin-template, namespace-plugin,
  selector or rule sections and also an unsupported or unknown section
- **THEN** supported objects are planned, unsupported or unknown sections are
  reported without parsing or leaking their contents and `fullyValidated` is
  false; global plugin templates are reported with `GLOBAL` scope and
  `GLOBAL_EFFECT` and are never created by preview

#### Scenario: Deterministic outcomes and reference remapping

- **WHEN** an archive has duplicate names, missing parent references, invalid
  handles or reordered ZIP entries
- **THEN** preview produces deterministic outcomes, diagnostics and reference
  remapping with the same semantic plan for reordered entries, preserves
  duplicate/skip semantics, and never invents deletes or replacements

#### Scenario: Preview and import agreement

- **WHEN** a valid archive is previewed and then imported against an unchanged
  baseline
- **THEN** the import creates exactly the objects and result counts reported by
  preview, required-field and rule-handle validation are shared by both paths,
  and invalid required fields are rejected before writes

#### Scenario: Advisory preview token compatibility

- **WHEN** an existing caller imports without a preview token, or with a stale or
  unverifiable token
- **THEN** the import proceeds and returns a coded `PREVIEW_TOKEN_WARNING` in the
  response data with a log warning; when the token matches the current archive
  and baseline no warning is added

#### Scenario: Input bounds and redaction

- **WHEN** input is malformed or exceeds ZIP or concurrency limits, or sensitive
  values appear in handles
- **THEN** preview returns a stable bounded error or truncates within the outcome
  budget, and report text sanitizes or redacts sensitive values

Source SPEC comments:
- https://github.com/apache/shenyu/issues/9171#issuecomment-7812573478
