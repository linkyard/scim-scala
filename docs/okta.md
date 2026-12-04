# Okta compatibility

The library accepts Okta’s pathless PATCH (`replace` with `{ "active": false }` / password / group `displayName`) and RFC member filters. Your store still has to search, persist, PUT, and page the way Okta expects.

Okta docs: [SCIM 2.0 Protocol](https://developer.okta.com/docs/api/openapi/okta-scim/guides/scim-20). Covered by `OktaClientSpec`.

OIN vs App Integration Wizard (AIW) differ: OIN uses PATCH for activate/deactivate/password; AIW often PUTs the whole user, including deactivation.

## Filters (must be fast)

Okta match queries use `eq`. Empty matches still return HTTP 200 + `ListResponse` (`totalResults: 0`, `Resources: []`) — never 404.

Paging probes run **without** a filter. `totalResults` / `startIndex` / `itemsPerPage` must be JSON **numbers**, not strings.

| Resource | Filter / query Okta sends | Typical use |
| --- | --- | --- |
| User | `userName eq "…"` + `startIndex`/`count` | Match before create, sync |
| User | `GET /Users?startIndex=1&count=2` | Provisioning probe |
| User | `GET /Users?startIndex=1&count=100` | Import / pagination |
| Group | `displayName eq "…"` + `startIndex`/`count` | Group match |
| Group | `GET /Groups?startIndex=1&count=100` | Import / pagination |

Do **not** scan the whole directory and then call `Filter.evaluate` except for tiny stores. Translate `Equal` into a DB lookup. `Paging.start` is **0-based**; Okta’s `startIndex` is 1-based (the REST layer converts).

## Store behaviour Okta relies on

- Persist attributes **as sent**. Keep `externalId` (Okta user/group id).
- POST user includes `password` even when password sync is off — do not 400; drop it if unused.
- POST may send `"groups": []`; ignore, do not treat as membership source of truth.
- `id` on every resource; POST **201**.
- Duplicate `userName` → **409** uniqueness.
- GET by id must return the **full** user: Okta PUTs from your last GET. Missing fields get wiped.
- OIN: PATCH pathless `replace` of `active` / `password`. Inactive users must still match `userName eq`.
- AIW: PUT full user including `active: false`.
- Groups created with `"members": []`. GET-by-id **includes members** (Okta does not use `excludedAttributes=members`).
- OIN group rename: pathless PATCH `replace` of `{ "id", "displayName" }` — ignore `id` in `value` if it matches the URL.
- OIN membership: PATCH `remove` `members[value eq "…"]` then `add` members. Implement `addToGroup` / `removeFromGroup`.
- AIW may PUT the whole group (name + full `members` list).
- Support PATCH `replace` on `members` (replace-all).
- DELETE group → **204**.

## Performance

- Index `userName`, `externalId`, group `displayName`, and resource `id`.
- Page in the database (`count=100` is typical; import walks pages).
- Membership deltas (`addToGroup` / `removeFromGroup`); PUT-replace-all is the expensive path — still required for AIW.
- GET-by-id for groups will load members; list/page groups should still page in DB.
