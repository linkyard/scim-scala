# OneLogin compatibility

The library accepts OneLogin’s group member PATCH (`add`/`remove` on `path: "members"` with a `value` array). Your store still has to look up by `userName`, PUT users, list groups **with members**, and page.

OneLogin docs: [implement SCIM API](https://developers.onelogin.com/docs/scim/implement-scim-api/), [user schema](https://developers.onelogin.com/docs/scim/define-user-schema/), [test your SCIM](https://developers.onelogin.com/docs/scim/test-your-scim/). Covered by `OneLoginClientSpec`.

Official OneLogin samples still show SCIM 1.0 schema URNs. This library is SCIM 2.0 (`urn:ietf:params:scim:schemas:core:2.0:*` and RFC 7644 PatchOp).

## Filters (must be fast)

OneLogin’s documented match is `userName eq`. Empty matches still return HTTP 200 + `ListResponse` with **no nulls** in the JSON — never 404.

| Resource | Filter / query OneLogin sends | Typical use |
| --- | --- | --- |
| User | `userName eq "…"` | Probe, match before create, GET-after-create |
| User | `GET /Users?count=&startIndex=` | Full sync (pages of ~100, 1-based) |
| Group | `GET /Groups?count=100&startIndex=1` | Load groups before assign (often **no** filter) |

Do **not** scan the whole directory and then call `Filter.evaluate` except for tiny stores. Translate `userName` `Equal` into a DB lookup. `Paging.start` is **0-based**; OneLogin’s `startIndex` is 1-based (the REST layer converts).

OneLogin lists groups to decide whether to create one — that list must be fast even when groups have members.

## Store behaviour OneLogin relies on

- Persist attributes **as sent** (core + enterprise + custom schemas). `externalId` may be `""`.
- `id` on every resource; POST **201**; id is immutable.
- Duplicate `userName` / group `displayName` → **409**.
- PUT user **without** `id` in the body (library copies id from the URL).
- Suspend: PUT `active: false`. User remains GET-able / filterable until DELETE.
- GET by id after PUT. 404 for unknown id.
- Groups: POST with `"members": []`. List groups **includes `members`** (no `excludedAttributes`).
- Membership: PATCH `add`/`remove` `path: "members"` + `value: [{ "value": "<id>" }]`. Implement `addToGroup` / `removeFromGroup`. Prefer **204**.
- Typical flow: filter `userName` → POST user → list groups → POST missing group → PATCH members. PUT user does **not** assign groups.
- Deactivate/delete: PATCH remove from groups first, then PUT inactive or DELETE (**204**).
- Page users with `count`/`startIndex` (`totalResults` must be the full set size).

## Performance

- Index `userName`, group `displayName`, and resource `id`.
- Page users in the database (sync can request hundreds of users in pages of 100).
- Membership deltas (`addToGroup` / `removeFromGroup`).
- Listing groups with members is required — keep member payloads small (`value` / `display` only) and page if the directory is large.
