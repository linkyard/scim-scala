# Entra ID compatibility

The library already normalizes Entra PATCH dialects (capitalized `op`, `active: "False"`, scalar `Add`, pathless/dotted replace, member remove by `value`, manager shapes). Your store still has to search, persist, and page the way Entra expects.

Microsoft docs: [SCIM endpoint](https://learn.microsoft.com/en-us/entra/identity/app-provisioning/use-scim-to-provision-users-and-groups), [protocol compliance](https://learn.microsoft.com/en-us/entra/identity/app-provisioning/application-provisioning-config-problem-scim-compatibility). Covered by `EntraClientSpec`.

## Filters (must be fast)

Entra only sends `eq` and `and`. Empty matches still return HTTP 200 + `ListResponse` (`totalResults: 0`, `Resources: []`) — never 404.

Implement `UserStore.search` / `GroupStore.search` with indexes (or equivalent) for:

| Resource | Filter Entra sends | Typical use |
| --- | --- | --- |
| User | `userName eq "…"` | Match, test connection, incremental sync |
| User | `externalId eq "…"` | Match on Entra `objectId` |
| User | `emails[type eq "work"].value eq "…"` | Alternate uniqueness / joining property |
| User | `userName eq "…" and externalId eq "…"` | Combined `and` |
| Group | `displayName eq "…"` | Group match (must be unique) |

Do **not** scan the whole directory and then call `Filter.evaluate` in memory except for tiny stores. Translate the `Filter` AST (`Equal`, `And`, `ComplexAttributeFilter`) into a DB query. `Paging.start` is **0-based**; Entra’s `startIndex` is 1-based (the REST layer converts).

`GroupStore.get` / `search` receive `includeMembers = false` when Entra sends `excludedAttributes=members` (GET-by-id, list, and POST `.search`). Do not load membership in that case. Returning full membership on every list kills performance and can timeout provisioning. The REST layer still strips `members` from JSON.

## Store behaviour Entra relies on

- Persist attributes **as sent** (no phone/email reformatting).
- `id` on every resource; POST **201** with the new id (library).
- Duplicate `userName` / group `displayName` → **409** uniqueness.
- `active=false` is a soft delete: GET and filter still return the user. Hard delete only on `DELETE`.
- Users and groups need `externalId` (Entra maps `objectId` there).
- Group PATCH membership: Entra adds/removes a few members at a time. Implement `addToGroup` / `removeFromGroup` so you do not load/rewrite the whole member list (`GroupStore` falls back to `update` if you return `None`). Prefer **204** and do not echo all members.
- Page `Users` and `Groups` (`count`/`startIndex`). Entra lists with `count` up to your `ServiceProviderConfig` filter max.
- Test Connection: GET `/ServiceProviderConfig`, then GET user/group with a **random GUID** `eq` filter (empty list is success).

## Performance

- Index `userName`, `externalId`, work email, group `displayName`, and resource `id`.
- Membership delta APIs (`addToGroup` / `removeFromGroup` with `value eq "id"`).
- Never materialize `members` unless `includeMembers` is true.
- Page in the database (`Paging` / `Sorting` helpers are in-memory only).
- Keep PATCH membership to O(changed members), not O(group size).
