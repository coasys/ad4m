# Request box

The **request box** holds short requests between the devices of a person's identity in the identity store. A device key posts a request, and the identity's device keys and current master key read it. A request changes nothing in the key log.

**Why:** A device without the current master key cannot sign a revocation, so it leaves a request for a device that has the key. The box keeps the signed store request of each post, so a reader checks the poster without trust in the store.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

1. A request has one of two bodies (`DeviceRequestBody`): `send-master` asks for the current master key; `confirm-revoke` asks for the revocation of 1 to 32 device keys, and for a master key rotation when its `rotate` field is set. The body is not encrypted.
2. Who may do what:

| Action | Key |
|---|---|
| post | a device key without the bot mark |
| list | a device key without the bot mark, or the current master key |
| delete | the poster, or the current master key |

3. The store takes a post as the canonical JSON of `{body, expires}`. A request lives at most 7 days. An identity holds at most 16 open requests, and one key at most 4. A new `send-master` replaces the older one of the same key. A revoked key's requests are deleted with its revocation.
4. A reader checks that the named key posted the request (`check_poster`): the signed store request covers the body, and the key is valid where it signed and at the head.
5. `identity.requests` and `identity.deleteRequest` carry the signed request that the caller passes, else one that the agent's device key signs. The device key always signs `identity.postRequest`. On the main agent only the operator and the custody service may call these, never an app.
6. A holder acts on a request only when the person says yes (`answer`). The request must pass `check_poster` and must not be expired. A `confirm-revoke` must name keys that are valid at the head.
7. For `send-master`, the holder sends the master key to a poster that may keep it ([Device inbox](device-inbox.md)). For `confirm-revoke`, it revokes the keys and writes the [Private record](private-record.md). It refuses a `confirm-revoke` with `rotate`, which needs the 12 words. Then it deletes the answered request with a store request that the master key signs. If the deletion fails (also when the unlock expired by then), the answer stands, `answer` reports the failure and the request stays.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/requests.rs](../../../../ad4m-identity-core/src/requests.rs): `DeviceRequestBody`, `check_post`, `posted_bytes`.
- [ad4m-identity-client/src/flows/requests.rs](../../../../ad4m-identity-client/src/flows/requests.rs): `check_poster`, `answer`.
- [identity-store/src/request_box.rs](../../../../identity-store/src/request_box.rs): `post_request`, `list_requests`, `delete_request`.
- [rust-executor/src/identity/record.rs](../../../../rust-executor/src/identity/record.rs): the executor's calls.
- [docs-src/identity/did-scid-coasys-1.md](../../../../docs-src/identity/did-scid-coasys-1.md): section 17.

</details>
