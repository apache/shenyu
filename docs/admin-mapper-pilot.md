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

# Admin mapper compatibility and the tag CRUD pilot

Admin's selector list and count now include the same XML predicate. This is the production change for #8162. The MyBatis-Plus comparison is an opt-in, test-scoped experiment. The normal Admin application uses its existing session factory and PageHelper.

## Production query

`SelectorMapper.selectByQuery` and `countByQuery` both include `SelectorQueryWhere`. It keeps the exact namespace match, optional plugin ID, optional plugin ID list, bound name pattern and permitted selector IDs. A null permission filter means unrestricted within the namespace. An empty permission list returns no rows. A nonempty permission list restricts both queries to that set. The list orders by `sort_code` as before; rows tied on that column have no additional ordering guarantee. The count has no ordering clause.

The change removes one copy of the filtering logic. It keeps existing LIKE wildcard semantics, IDs, locks, write SQL, service transactions and configuration-change events. It does not change the database schema or require a data migration. [Selector mapping](../shenyu-admin/src/main/resources/mappers/selector-sqlmap.xml)

## Mapper inventory

The baseline is Apache ShenYu `ea93a352d29fd217618ec431455c513c1b7ea515`. Its 47 Admin mapper XML files contain 625 physical statements, including vendor variants: 344 selects, 94 inserts, 96 updates and 91 deletes. Of these, 575 have no explicit database ID, 48 specify Oracle, one specifies PostgreSQL and one specifies openGauss. A generic statement can still contain a join, access control, locking or engine-sensitive SQL. These counts describe the input, not a list of 575 migration candidates.

| Statement family | Example | Decision |
| --- | --- | --- |
| Single-row CRUD with an application-supplied primary key | `TagMapper.selectByPrimaryKey`, insert and delete by ID | Compare generated SQL for the existing global API-document tag table. Keep the application-assigned ID, timestamps and affected-row checks. |
| Ordinary single-table filters | Tag name | Compare a typed lambda filter by name. Keep the existing parent-ID collection lookup in XML. |
| Business scope and data permissions | Selector list/count, namespace reads, permitted ID lists | Retain the predicates in native XML. Check the same name in distinct namespaces and the null, empty and restricted permission-list cases. |
| Full versus selective writes | Tag full update and selective update | Verify supplied and omitted fields separately. An intentional SQL NULL and a field omitted by an update strategy have different effects. Retain the full writer's constraints in XML. |
| Dialect-dispatched operations | Oracle tag existence check; `app-auth-request.reserveIfAbsent` | Keep vendor-specific statements, transaction rules and database ID dispatch. Inspect the selected mapped statements after loading the entire configuration. |
| Relations, locks, CAS and bulk writes | `SelectorMapper.selectByIdForUpdate`, fenced target locking, auth reservation, `DataPermissionMapper.insertBatch`, relation deletion | Retain hand-written operations. A generic CRUD replacement would require separate concurrency, collection-limit and affected-row evidence. |
| Joins, hierarchy and cross-table projections | Selector/discovery lookup, rule-to-plugin resolution and tag relation lookups | Retain the query's projection, joins, authorization and index use. |

The tag table is global. Its pilot does not grant access to namespace-owned entities or register a generic CRUD service. The real selector query exercises namespace permissions separately. Other concrete examples are in the [tag](../shenyu-admin/src/main/resources/mappers/tag-sqlmap.xml), [auth request](../shenyu-admin/src/main/resources/mappers/app-auth-request-sqlmap.xml) and [data permission](../shenyu-admin/src/main/resources/mappers/data-permission-sqlmap.xml) mappers.

## Pilot, dependencies and rollback

The `mybatis-plus-pilot` Maven profile adds a test-only tag mapping and `MybatisSqlSessionFactoryBean`. It loads the Admin mapper XML and uses the database ID provider, type handlers and PageHelper belonging to the active database profile. The experiment does not install an MP pagination interceptor, tenant interceptor, auto-fill, optimistic locking or logical deletion. Keep the native tag mapper available for the specialized operations.

| Before | Pilot comparison |
| --- | --- |
| XML select or delete by the tag primary key | A `BaseMapper` method operating on an explicitly mapped tag |
| XML for scalar single-table conditions | A lambda wrapper binding the tag name; the existing XML handles parent-ID collections |
| Explicit full/selective write methods and specialized XML | Compare affected rows and persisted values; retain XML for behavior the generated methods do not cover |

The default dependencies retain MyBatis Spring Boot starter 3.0.5, MyBatis-Spring 3.0.5, MyBatis 3.5.19 and PageHelper 5.3.3. The pilot adds four MyBatis-Plus 3.5.18.1 modules with Maven test scope (spring, extension, core and annotation). The four test jars total 670,990 bytes in the resolved dependency set. The existing PageHelper parser remains the only pagination parser. No MP starter or MP SQL parser enters the normal runtime. The MP modules carry the Apache-2.0 license. They and their mapping annotations are test-only and are absent from the release, so the shipped LICENSE and NOTICE contents do not change.

To roll back the trial, run without `-Pmybatis-plus-pilot`. The test profile has its own build directory. Normal packaging needs neither the MP dependencies nor any production mapper migration. The selector XML fragment is independent and can be reverted without touching data.

## Adoption decision

Keep native MyBatis for Admin. The shared predicate removes a real list/count maintenance hazard. The pilot can express several simple tag operations succinctly, but it removes zero production tag statements and introduces another factory, mappings and version compatibility work. The specialized XML, namespace rules and PageHelper coverage remain necessary. No latency or throughput comparison was performed.

## Reproduce the comparison

Use JDK 17, the Maven wrapper, Python 3 and Docker. Run the matrix from the repository root with the checkout containing the pilot. The runner extracts a clean baseline and supplies the same contract assertions to both revisions. Use an output directory outside the checkout.

```bash
python3 .github/scripts/mapper-pilot-matrix.py \
  --baseline ea93a352d29fd217618ec431455c513c1b7ea515 \
  --output /tmp/shenyu-mapper-matrix
```

The [six-family results](../db/upgrade/admin-mapper-pilot-matrix.md) record the actual server and JDBC driver, compatibility mode, selected MyBatis ID, PageHelper dialect, native and generated operations and any deployment limits. Use the [native SQL matrix](../db/upgrade/native-sql-matrix.md) for database image pins and installation details. H2's MySQL mode is a separate row.

To inspect the actual classpath and run the isolated pilot against H2:

```bash
./mvnw -pl shenyu-admin -Pmybatis-plus-pilot org.apache.maven.plugins:maven-dependency-plugin:3.6.1:tree
./mvnw -pl shenyu-admin -am -Pmybatis-plus-pilot test \
  -Dtest=PilotMapperMatrixTest -Dsurefire.failIfNoSpecifiedTests=false
```
