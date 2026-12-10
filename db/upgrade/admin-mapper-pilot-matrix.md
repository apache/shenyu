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

# Admin mapper dialect matrix

The baseline is [`ea93a352d`](https://github.com/apache/shenyu/commit/ea93a352d29fd217618ec431455c513c1b7ea515).
Each row compares that revision's native MyBatis factory, the candidate native
factory with shared selector predicates, and the candidate MyBatis-Plus
3.5.18.1 factory with the isolated Tag mapper. The probe is identical across
factory runs. The production classpath uses native MyBatis. The experimental
factory runs only under the Maven `mybatis-plus-pilot` profile.

## Reproduce

Use JDK 17, Python 3, Git, Docker and the Maven wrapper. Pick a baseline from
before the mapper change. The runner archives it into a temporary directory and
copies the native regression test and its dialect assertions into that tree. Each external engine
loads the fresh initialization SQL once and uses the same container for all
three runs. Each test transaction rolls back. The H2 runs each start with a new
in-memory database initialized from the Admin H2 schema.

On Linux amd64, run all six rows with the following command. Allow the Docker
engine sufficient memory for one OceanBase or Oracle instance. Database ports
are published only on loopback with a dynamically assigned port.

```sh
python3 .github/scripts/mapper-pilot-matrix.py \
  --baseline ea93a352d29fd217618ec431455c513c1b7ea515 \
  --platform linux/amd64 --output /tmp/shenyu-mapper-matrix
```

On arm64 Docker Desktop the pinned openGauss image needs amd64 emulation.
The following commands reproduce the mix used for this measurement.

```sh
export PATH="/Applications/Docker.app/Contents/Resources/bin:$PATH"
baseline=ea93a352d29fd217618ec431455c513c1b7ea515
python3 .github/scripts/mapper-pilot-matrix.py --baseline "$baseline" \
  --database h2 --database mysql --database pg --database ob --database oracle \
  --platform linux/arm64 --output /tmp/shenyu-mapper-matrix
python3 .github/scripts/mapper-pilot-matrix.py --baseline "$baseline" \
  --database og --platform linux/amd64 --output /tmp/shenyu-mapper-matrix
```

The pinned engine images and their initialization scripts come from the
[native SQL matrix](../../.github/scripts/native-sql-matrix.py).
The runner produces Maven logs, the actual Surefire XML for each passing
phase, and a per-database `results.json`. A skipped or missing test fails the run.

## Database evidence

Measured on November 30, 2026 with Eclipse Temurin 17.0.21+9 on arm64.
Each phase loaded 47 XML mappers. Each phase cell gives the result of its JUnit contract and
the count of fully qualified mapped statements. Short aliases are excluded. All 18 target tests ran, with zero skips, errors or
failures.

| Server and SQL mode | JDBC driver | Configured / vendor-only database ID | PageHelper dialect | Before native | After native | After pilot |
| --- | --- | --- | --- | ---: | ---: | ---: |
| H2 2.3.232, MySQL mode | H2 2.3.232 | `h2` / `h2` | `HsqldbDialect` | Pass (575) | Pass (575) | Pass (588) |
| MySQL 8.0.46, strict mode¹ | MySQL Connector/J 8.3.0 | `mysql` / `mysql` | `MySqlDialect` | Pass (575) | Pass (575) | Pass (588) |
| PostgreSQL 15.19 (Debian 15.19-1.pgdg13+2), native | pgJDBC 42.7.11 | `postgresql` / `postgresql` | `PostgreSqlDialect` | Pass (575) | Pass (575) | Pass (588) |
| openGauss-lite 5.0.1 (build 33b035fd), PG compatibility | openGauss JDBC 5.0.0-og² | `opengauss` / `postgresql` | `PostgreSqlDialect` | Pass (575) | Pass (575) | Pass (588) |
| Oracle AI Database 26ai Free 23.26.3.0.0, FREEPDB1 | Oracle JDBC 19.3.0.0.0 | `oracle` / `oracle` | `OracleDialect` | Pass (576) | Pass (576) | Pass (589) |
| OceanBase CE 4.3.5.6, MYSQL tenant | OceanBase Connector/J 2.4.12 | `oceanbase` / `oceanbase` | `MySqlDialect` | Pass (575) | Pass (575) | Pass (588) |

¹ MySQL reported `ONLY_FULL_GROUP_BY,STRICT_TRANS_TABLES,NO_ZERO_IN_DATE,NO_ZERO_DATE,ERROR_FOR_DIVISION_BY_ZERO,NO_ENGINE_SUBSTITUTION`.

² The openGauss driver reports PostgreSQL 9.2.4 for its database metadata and
a Maven property placeholder for its driver version. The artifact in the Admin
POM identifies the driver, and `SELECT version()` identifies the running
openGauss server. The configured database ID selected the openGauss reservation
statement. OceanBase reported `5.7.25-OceanBase_CE-v4.3.5.6` from the same
query.

## What was exercised

- Each factory loads the complete Admin mapper resource set, compiles its
  statements and selects the Oracle Tag existence query and the engine-specific
  registration reservation statement when applicable. The effective dialect
  label, the vendor-only lookup, PageHelper dialect and server settings are
  recorded from the running deployment and JDBC driver.
- The native Tag mapper inserts a caller-assigned ID and timestamp, reads by ID
  and by two fields, preserves an omitted field on selective update, rejects an
  explicit null on a non-nullable column, and reports one then zero affected
  rows on repeated delete. A savepoint permits the transaction to continue
  after the expected constraint error. The pilot exercises its generated single-table
  methods alongside the native XML implementation.
- Two namespaces share identical selector names and plugin IDs. List and count
  must agree for both absent and empty permission lists, for a filter containing
  an ID in another namespace, and for 1,000 bound IDs. A locking read and full
  update clear the nullable handle. PageHelper's second page contains one row
  and its total count remains two. The test makes no ordering guarantee for
  rows with tied keys.
- A real reservation insert is repeated for one business key. A locking read
  retrieves the reservation, and its conditional completion affects one row on
  the first attempt and zero on the second. A second session independently
  verifies that the transaction left no Tag, selector or reservation behind.
- The selector mapping round-trips both Boolean values and a 1,024-character
  handle. The nullable handle distinguishes SQL NULL from an empty string on
  five profiles. Oracle reads both as NULL. The mock-request mapper writes
  an 8,205-character JSON header, reads it back and distinguishes an exact
  match from a one-character suffix through its CLOB/text predicate.
- A two-row data permission insert returns two affected rows and both IDs.
  Dictionary `type` and `desc`, as well as resource `status`, are read from
  initialized rows. Namespace plugin paging filters by the joined plugin name
  and checks the same ordered second row and count as the full join.

The measured combinations bound the compatibility claim. Higher bind counts,
other OceanBase compatibility modes, other server versions, upgrade execution
and throughput are outside this comparison. The [native SQL
matrix](native-sql-matrix.md) separately exercises fresh and upgrade flows.
