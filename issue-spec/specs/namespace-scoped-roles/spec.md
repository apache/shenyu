# namespace-scoped-roles

## Purpose

Define the long-lived behavior contract for this capability.

Proposal Issues:
- https://github.com/apache/shenyu/issues/8729

## Requirements

### Requirement: Namespace-scoped role bindings

Admin MUST store bindings of a user to a role in one namespace in namespace_user_role, at most once per namespace, user and role. The effective permissions of a user in a namespace MUST be the permissions of the user's global roles in user_role united with the permissions of the roles bound to the user in that namespace. A namespace binding MUST NOT grant anything in another namespace, nor for an object whose namespace cannot be resolved, nor for an operation that spans every namespace. Permissions reserved for the super administrator MUST NOT be obtained through a namespace binding, and the built-in administrator MUST stay permitted in every namespace. Global bindings MUST keep their meaning and MUST NOT be migrated; the upgrade scripts of every maintained dialect MUST add the table empty. Deleting a namespace, a user or a role MUST delete its namespace role bindings.

#### Scenario: Different roles in different namespaces

- **WHEN** a user has no global role, an editor role bound in namespace A, a read-only role bound in namespace B and no role in namespace C
- **THEN** a write that requires the editor grant is permitted in A and refused in B and C

#### Scenario: Legacy global role

- **WHEN** a user's role is bound globally in user_role and the user has no namespace binding
- **THEN** the user holds that role's permissions in every namespace, as before

#### Scenario: Administrator

- **WHEN** the built-in administrator operates any namespace
- **THEN** every check in this capability permits the request

#### Scenario: Upgrade keeps existing permissions

- **WHEN** an existing installation runs the 2.7.2-upgrade-2.7.3 script of its dialect
- **THEN** namespace_user_role exists and is empty, and every user keeps the permissions they had

#### Scenario: Reserved permission

- **WHEN** a role bound in a namespace holds a permission reserved for the super administrator
- **THEN** the binding does not grant that permission in the namespace

#### Scenario: Bindings do not outlive their namespace

- **WHEN** a namespace with role bindings is deleted and a namespace is later created under the same namespace id
- **THEN** the bindings of the deleted namespace are gone and grant nothing in the new namespace

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8729#issuecomment-7269665784

### Requirement: Selector and rule writes are authorized in the namespace of the object

Selector and rule create, update, enable and delete MUST require either the global system:plugin grant of the action or the plugin-specific grant of every plugin the write touches, held through the global roles or through the roles bound in the namespace of each object. A new selector MUST be authorized in the namespace the request names; an existing selector or rule, and a new rule, MUST be authorized in the namespace of the persisted selector or rule, whichever namespace the request names. A batch MUST be permitted in every namespace it touches and MUST otherwise be refused as a whole without writing anything. An object whose plugin or namespace cannot be resolved MUST only be permitted through a grant of a global role. A rule MUST be stored in the namespace of its selector: creating a rule in another namespace than its selector, or moving a rule to a selector of another namespace, MUST be rejected.

#### Scenario: Write limited to the bound namespace

- **WHEN** a user whose editor role is bound only in namespace A creates or updates a selector or rule in A, then in B
- **THEN** the write in A succeeds and the write in B is refused with no change

#### Scenario: Batch across namespaces

- **WHEN** the same user enables or deletes in one batch selectors stored in A and in B
- **THEN** the batch is refused and no selector of either namespace changes

#### Scenario: Plugin-specific grants of a namespace role

- **WHEN** a role bound in A grants only the divide selector and rule permissions
- **THEN** the user writes divide selectors and rules in A, and is refused for another plugin in A and for divide in B

#### Scenario: Rule kept in the namespace of its selector

- **WHEN** a rule of namespace A is updated to point at a selector of namespace B, or a rule is created in B under a selector of A
- **THEN** the request is rejected and the stored rule is unchanged

#### Scenario: Global grants still apply everywhere

- **WHEN** a user holds a global editor role or a global plugin-specific grant
- **THEN** selector and rule writes are permitted in every namespace as before

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8729#issuecomment-7269666898

### Requirement: Permission menu follows the selected namespace

The permission menu returned for a namespace MUST contain the resources of the user's global roles and of the roles bound to the user in that namespace, without duplicates, and MUST NOT contain resources granted only by bindings in other namespaces. Resources reserved for the super administrator MUST stay hidden from other users.

#### Scenario: Menu of a bound namespace

- **WHEN** a user whose role is bound only in namespace A requests the menu of A and then of B
- **THEN** the menu of A contains the resources of that role and the menu of B does not

#### Scenario: Global and namespace roles together

- **WHEN** a user has a global role and a different role bound in namespace A
- **THEN** the menu of A contains the resources of both roles once

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8729#issuecomment-7269667803

### Requirement: Namespace resource operations are authorized in the namespace of the object

Admin MUST accept the required action grant from a global role or a role bound in the target namespace for namespace plugin relations, metadata, application authorizations and discovery writes. Existing action permissions MUST be preserved. Creates, paged lists and user-initiated syncs of all plugins in a namespace MUST use the requested namespace.

GET /namespace-plugin, /namespace-plugin/all/{namespaceId}, /namespace-plugin/snapshot/active and /namespace-plugin/listByNamespace MUST require system:plugin:list in the requested namespace. POST /appAuth/list/search and /appAuth/list/search/adaptor MUST require system:authen:list in the namespace specified by condition.namespaceId. An omitted, null or blank condition.namespaceId MUST require the global list grant.

Details, updates, discovery deletion, application authorization path and secret changes and syncs of a single plugin relation MUST use the stored namespace. If the object cannot be resolved, Admin MUST require a global grant. After authorization, Admin MUST reject an update naming a different namespace without writing or publishing changes.

Metadata updates MUST check system:meta:edit before reporting an unknown ID or a namespace mismatch. Once authorized, Admin MUST return result code 404 for an unknown ID and 400 for a namespace mismatch. An update affecting no row MUST report failure and MUST NOT publish a change.

Admin MUST authorize every namespace a batch can change before writing anything. A denied batch MUST leave all records unchanged. Plugin relation and metadata batches MUST check and affect only the requested namespace. Application authorization batches MUST use the stored namespaces of all selected records. An application authorization batch containing an unresolved ID or an application authorization delete with no IDs MUST require a global grant.

Metadata findAll, findAllGroup and syncData and application authorization syncData MUST retain their global permission checks. Gateway sync, client registration, metadata cleanup for API documents and the internal steps of an authorized configuration import MUST continue to work without a dashboard user's namespace grants.

#### Scenario: Operations limited to the bound namespace

- **WHEN** a user has write grants only in A, metadata and application authorization list grants in A and B, and membership without grants in C
- **THEN** the user can write only in A and can list metadata and application authorizations in A and B only

#### Scenario: Namespace plugin reads

- **WHEN** a user with system:plugin:list only in A requests the paged plugin list, all plugins, the active snapshot or the list by namespace in A and B
- **THEN** each read succeeds in A and is refused in B, and the paged list returns the requested page of plugins in A

#### Scenario: Application authorization searches

- **WHEN** a user with system:authen:list only in A calls either search endpoint for A and then B
- **THEN** the search in A returns only records and a total for A, and the search in B is refused

#### Scenario: Search without a namespace

- **WHEN** either search receives a valid condition object with namespaceId omitted, null, empty or whitespace-only
- **THEN** a namespace-only grant is insufficient, and a user with global system:authen:list or the built-in administrator passes the permission check

#### Scenario: Object stored in another namespace

- **WHEN** a user with the required action grant only in A requests details of a plugin relation, metadata or application authorization stored in B, attempts to update an object in B, deletes a discovery definition in B or syncs a plugin relation in B
- **THEN** Admin refuses the request even if it names A, and the object is unchanged

#### Scenario: Update naming another namespace

- **WHEN** a user authorized to update a plugin relation, metadata, application authorization or discovery definition stored in A submits an update naming B
- **THEN** Admin rejects the update without changing the object or publishing an event to either namespace

#### Scenario: Metadata update errors

- **WHEN** an otherwise valid metadata update names an unknown record ID or a namespace different from the stored namespace
- **THEN** a caller without the required permission receives a permission denial, and an authorized caller receives result code 404 for the unknown ID or 400 for the mismatch

#### Scenario: Metadata update affects no row

- **WHEN** authorization succeeds and the metadata record was found, but the update affects no row
- **THEN** Admin reports failure and publishes no update

#### Scenario: Application authorization batch across namespaces

- **WHEN** a user authorized only in A tries to enable, open or delete application authorizations in a batch containing a record in A and either a record in B or an unknown ID
- **THEN** Admin refuses the entire batch and changes no records

#### Scenario: Plugin relation and metadata batches

- **WHEN** an authorized batch targets namespace A and includes plugin relation or metadata IDs from both A and B
- **THEN** only matching records in A are changed

#### Scenario: Operations that span every namespace

- **WHEN** a user whose roles are only bound in namespaces calls metadata findAll, findAllGroup or syncData or application authorization syncData
- **THEN** the request is refused, and a user with the required global grant passes the permission check

#### Scenario: Global grants still apply everywhere

- **WHEN** a user holds the required global grant or is the built-in administrator
- **THEN** the permission check succeeds in every namespace and the same input and consistency checks still apply

#### Scenario: Internal callers

- **WHEN** a gateway connects, a client registers metadata, discovery or API documents, or a user with the global import grant imports a configuration
- **THEN** the internal calls require no additional dashboard namespace grants

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8729#issuecomment-7411354809

### Requirement: Selector export is authorized in the namespaces of the selectors

Exporting selected selectors MUST require system:manager:exportConfig in every namespace the selectors are stored in, whichever namespace the request names, held through the global roles or through the roles bound in those namespaces, and MUST otherwise be refused before anything is exported. A selected selector that does not exist MUST only be permitted through a grant of a global role. The existing checks of the selector export MUST still apply after authorization: every selector must belong to the namespace the request names, and the selector and rule data permissions are enforced. The export of one namespace MUST keep requiring the global system:manager:exportConfig grant, because it also exports the global plugin templates, plugin handles and dictionaries that its import needs. The export of every namespace and every configuration import MUST keep requiring their global grants.

#### Scenario: Selector export limited to the bound namespace

- **WHEN** a user has an editor role bound in namespace A, a read-only role bound in namespace B and no role in namespace C, and exports selectors of each namespace
- **THEN** the export of the selectors of A succeeds and those of B and C are refused

#### Scenario: Selectors stored in another namespace

- **WHEN** the same user names namespace A in a selector export that includes a selector stored in B, or a selector that does not exist
- **THEN** the export is refused and returns no archive

#### Scenario: Exports and imports that need a global grant

- **WHEN** a user whose roles are only bound in namespaces exports namespace A, exports without naming a namespace, exports every namespace or imports a configuration
- **THEN** the request is refused, and a user with the global grant or the built-in administrator is permitted as before

Source SPEC comments:
- https://github.com/apache/shenyu/issues/8729#issuecomment-7411356110
