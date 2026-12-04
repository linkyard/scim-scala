# WorkOS compatibility

WorkOS Directory Sync talks SCIM 2.0 as a generic client (often on behalf of Okta/Entra). The library handles PATCH add/remove members and `active` replace. Your store still has to match on `userName` **and** `externalId`, PUT replace, and page.

WorkOS docs: [generic SCIM client](https://workos.com/guide/implementing-a-generic-scim-client), [how SCIM provisioning works](https://workos.com/guide/how-scim-provisioning-works). Covered by `WorkOSClientSpec`.

## Filters (must be fast)

WorkOS uses `eq` for matching. Empty matches still return HTTP 200 + `ListResponse` — never 404.

| Resource | Filter WorkOS sends | Typical use |
| --- | --- | --- |
| User | `userName eq "…"` | Match before create / updates |
| User | `externalId eq "…"` | Match on IdP user id |
| Group | `displayName eq "…"` | Group match (must be unique) |

Do **not** scan the whole directory and then call `Filter.evaluate` except for tiny stores. Translate `Equal` into a DB lookup. `Paging.start` is **0-based**; `startIndex` is 1-based (the REST layer converts).

WorkOS adds members only after GET confirms the user exists — GET-by-id must be cheap and correct.

## Store behaviour WorkOS relies on

- Persist attributes **as sent**. Keep `externalId` on users and groups (IdP ids).
- `id` on every resource; POST **201**.
- Duplicate `userName` / group `displayName` → **409**.
- PUT full user / group replacement (profile + `members` on groups).
- PATCH `replace` `path: "active"` boolean; inactive users still match filters until DELETE.
- PATCH user attributes (`displayName`, add email, etc.).
- Groups created empty (`"members": []`).
- Membership: PATCH `add` on `members` (often several ids, sometimes chunked). Implement `addToGroup`.
- Membership remove: `remove` with `path: "members[value eq \"<id>\"]"`. Implement `removeFromGroup`.
- Typical lifecycle: remove memberships → PATCH `active=false` → optional DELETE; reactivate then re-`add` members.
- Page `Users` and `Groups` with `startIndex`/`count`.

## Performance

- Index `userName`, `externalId`, group `displayName`, and resource `id`.
- Membership deltas (`addToGroup` / `removeFromGroup`); chunked adds must not rewrite the whole group.
- Page in the database (`Paging` / `Sorting` helpers are in-memory only).
- GET-by-id after membership changes should not list the entire directory.
