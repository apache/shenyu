# Upgrade Guide

> the file `*-upgrade-*-mysql.sql`、`*-upgrade-*-pg.sql` works for MySQL and PostgreSQL.

## To Shenyu Users

### Admin graph publication in 2.7.3

The `2.7.2-upgrade-2.7.3-<dialect>.sql` scripts create
`plugin_graph_draft` and `plugin_graph_revision` and seed the graph view and edit
permissions. The built-in super role receives both grants. Administrators can
delegate them to other roles using the existing permission management UI.

For an installation that has already applied the preceding changes in the
2.7.3 script, apply the graph section at the end of the script. Fresh installations
receive the tables and grants in their initialization scripts. Each namespace
business ID must identify one namespace. The upgrade rejects
duplicate IDs and removes grants whose namespace no longer exists. If a business
ID was reused before upgrading, verify its existing members against the
intended users before granting graph access. Older membership rows identify
only the business ID. Future namespace deletions cascade to membership rows.

With the built-in H2 initializer enabled, Admin installs the same unique and
cascading foreign key constraints when it opens a clean, existing database.
If it finds duplicate namespace business IDs or memberships with a missing
namespace, startup stops before seeding data. Stop all Admin writers and back
up the database. Resolve each duplicate by identifying the intended namespace
and its members. Use a SQL client configured to stop on the first error.
Run the H2 graph section starting at
`-- Plugin graph drafts, immutable publications and Admin permissions.`
in `2.7.2-upgrade-2.7.3-h2.sql`. This section deletes orphaned memberships
and can be rerun after a partial upgrade, including when H2 has already
committed the unique constraint. Apply earlier statements in the version
migration, including column renames, once even when automatic initialization is enabled.

The graph tables start empty. See the
[publication contract](../../issue-spec/specs/admin-graph-publication/spec.md)
for draft, rollback and recovery behavior.

### API-debug request headers in 2.7.3

Stop Admin writers and back up `mock_request_record` before applying the
`2.7.2-upgrade-2.7.3-<dialect>.sql` migration. It changes `header` from
`VARCHAR(1024)` to TEXT (MySQL/OceanBase/PostgreSQL/openGauss) or CLOB (Oracle),
preserving existing rows and header contents. Oracle copies the value to a CLOB
column before replacing the old column because a direct VARCHAR2-to-CLOB type
change is not supported. Run the complete version migration once, then deploy
the updated Admin.

The `2.7.2-upgrade-2.7.3-h2.sql` migration includes the persistent-H2 change
(fresh H2 databases create CLOB directly). The header-specific statement is:

```sql
ALTER TABLE mock_request_record ALTER COLUMN header CLOB;
```

All Admin mapper insert paths store an absent header as an empty value. MySQL 5.7
does not allow a literal default for TEXT, so the column has no default and Admin
normalizes the value explicitly. Custom SQL writers must supply a header value. MySQL/OceanBase TEXT retains the
native 65,535-byte limit. Oracle reads/writes use complete CLOB values and equality
filters compare the whole value, including content beyond the first 4,000 characters.


### `loged` column renamed to `logged` in 2.7.3

Running the `2.7.2-upgrade-2.7.3-<dialect>.sql` script is mandatory for every
existing deployment: it renames the misspelled `loged` column to `logged` on
both the `selector` and `rule` tables, and the new Admin expects `logged`.
Upgrade order matters — the field is part of the Admin-to-bootstrap sync
contract. Upgrade all bootstrap instances before, or together with, Admin:
an Admin emitting `logged` is not understood by older bootstraps. Stop Admin
instances before running the script, then restart them after it completes.
Fresh installations create the renamed columns directly.
The MySQL script uses `ALTER TABLE ... RENAME COLUMN`, which requires
MySQL 8.0 or later; on MySQL 5.7 apply the same rename with the equivalent
`ALTER TABLE ... CHANGE COLUMN loged logged ...` syntax instead.

- 2.7.2-upgrade-2.7.3-mysql.sql

- 2.7.2-upgrade-2.7.3-ob.sql

- 2.7.2-upgrade-2.7.3-og.sql

- 2.7.2-upgrade-2.7.3-oracle.sql

- 2.7.2-upgrade-2.7.3-pg.sql

  > this file is the Shenyu upgrade sql from v2.7.2 to v2.7.3

### Instance identity uniqueness in 2.7.3

The `2.7.2-upgrade-2.7.3-<dialect>.sql` scripts also enforce one
`instance_info` row per `(namespace_id, instance_ip, instance_port, instance_type)`.
Stop **all** Admin writers and back up `instance_info` before running the
one-time migration. Existing duplicate rows are deleted, retaining the complete
row with the greatest heartbeat timestamp, then greatest `date_updated`,
`date_created`, and finally `id`. Distinct identities and namespaces are preserved;
there are no references from gateway configuration to these diagnostic row IDs.
Rows upgraded from 2.7.1 initially have heartbeat `0`, so timestamps and ID decide
the winner until a heartbeat has been persisted.

Apply the schema migration before starting the updated Admin. Fresh installations
create `uk_instance_info_identity` directly. An existing persistent H2 database
requires `2.7.2-upgrade-2.7.3-h2.sql`; rerunning `CREATE TABLE IF NOT EXISTS` does
not upgrade an existing table. H2 databases predating 2.7.2 must first have the
`last_heart_beat_time BIGINT DEFAULT 0 NOT NULL` column added.

The unique key uses all four columns without prefix truncation (434 characters,
at most 1,736 bytes with MySQL utf8mb4). MySQL installations using a legacy
767-byte InnoDB index limit must enable the modern large-prefix/DYNAMIC format
or upgrade before applying it. Prefix indexes would conflate distinct identities.

Concurrent insert conflicts reload and update the canonical row. Updates accept
only an equal or newer heartbeat; equal timestamps still allow liveness state
changes without a fresh heartbeat. Zero or older heartbeats cannot overwrite a
positive newer observation. This orders observations by their reported timestamps;
it does not establish a global clock or break ties between simultaneous states.
Instance diagnostic writes run independently of caller transactions so a duplicate
insert does not leave PostgreSQL conflict recovery in an aborted transaction.

### Data permission uniqueness in 2.7.2

Stop Admin instances before running the `2.7.1-upgrade-2.7.2-<dialect>.sql`
script, then restart them after it completes. Run the version upgrade script
once. It removes duplicate `data_permission` rows with the same
`(user_id, data_type, data_id)`, retaining the complete row with the smallest
existing `id`, and creates the unique `idx_data_permission_user_type` index.
Each distinct grant is preserved. Fresh installations create the same unique
index directly.

### Durable instance heartbeat timestamps in 2.7.2

The same `2.7.1-upgrade-2.7.2-<dialect>.sql` script adds a
`last_heart_beat_time` column to the `instance_info` table, so the last
reported heartbeat survives Admin restarts and master handover. Existing rows
are backfilled with `0`, which means "no durable observation yet"; the real
timestamp is stored on the next heartbeat report.

- 2.7.1-upgrade-2.7.2-mysql.sql

- 2.7.1-upgrade-2.7.2-ob.sql

- 2.7.1-upgrade-2.7.2-og.sql

- 2.7.1-upgrade-2.7.2-oracle.sql

- 2.7.1-upgrade-2.7.2-pg.sql

  > this file is the Shenyu upgrade sql from v2.7.1 to v2.7.2

- 2.7.0-upgrade-2.7.1-mysql.sql

- 2.7.0-upgrade-2.7.1-og.sql

- 2.7.0-upgrade-2.7.1-oracle.sql

- 2.7.0-upgrade-2.7.1-pg.sql

  > this file is the Shenyu upgrade sql from v2.7.0 to v2.7.1

- 2.6.1-upgrade-2.7.0-mysql.sql

- 2.6.1-upgrade-2.7.0-og.sql

- 2.6.1-upgrade-2.7.0-oracle.sql

- 2.6.1-upgrade-2.7.0-pg.sql

  > this file is the Shenyu upgrade sql from v2.6.1 to v2.7.0

- 2.6.0-upgrade-2.6.1-mysql.sql

- 2.6.0-upgrade-2.6.1-og.sql

- 2.6.0-upgrade-2.6.1-oracle.sql

- 2.6.0-upgrade-2.6.1-pg.sql

  > this file is the Shenyu upgrade sql from v2.6.0 to v2.6.1

- 2.5.1-upgrade-2.6.0-mysql.sql

- 2.5.1-upgrade-2.6.0-og.sql

- 2.5.1-upgrade-2.6.0-oracle.sql

- 2.5.1-upgrade-2.6.0-pg.sql

  > this file is the Shenyu upgrade sql from v2.5.1 to v2.6.0

- 2.5.0-upgrade-2.5.1-mysql.sql

- 2.5.0-upgrade-2.5.1-oracle.sql

- 2.5.0-upgrade-2.5.1-pg.sql

  > this file is the Shenyu upgrade sql from v2.5.0 to v2.5.1

- 2.4.3-upgrade-2.5.0-mysql.sql

- 2.4.3-upgrade-2.5.0-pg.sql

  > this file is the Shenyu upgrade sql from v2.4.3 to v2.5.0

- 2.4.2-upgrade-2.4.3-mysql.sql

- 2.4.2-upgrade-2.4.3-pg.sql

  > this file is the Shenyu upgrade sql from v2.4.2 to v2.4.3

- 2.4.1-upgrade-2.4.2-mysql.sql

- 2.4.1-upgrade-2.4.2-pg.sql

  > this file is the Shenyu upgrade sql from v2.4.1 to v2.4.2
