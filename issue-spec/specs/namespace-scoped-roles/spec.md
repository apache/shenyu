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
