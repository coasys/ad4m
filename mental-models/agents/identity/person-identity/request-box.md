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
4. A reader checks that the named key posted the request (`verify_posted`): the signed store request covers the body, and the key is valid where it signed and at the head.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/requests.rs](../../../../ad4m-identity-core/src/requests.rs): `DeviceRequestBody`, `check_post`, `posted_bytes`, `verify_posted`.
- [identity-store/src/request_box.rs](../../../../identity-store/src/request_box.rs): `post_request`, `list_requests`, `delete_request`.
- [docs-src/identity/did-scid-coasys-1.md](../../../../docs-src/identity/did-scid-coasys-1.md): section 17.

</details>
