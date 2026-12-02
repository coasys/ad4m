# Migrating communities to a new link language

A neighbourhood's link language is a template filled with its parameters
(`SERVER_URL` and `UID` for the server link language). Its address is the hash
of the bundle and those parameters, and the neighbourhood URL names it. So a
neighbourhood uses the bundle it was published with for as long as it exists.
A new bundle reaches an existing community only when the community moves to a
new neighbourhood: its links are copied into a perspective that is published
again with the new bundle, in a new room, and its members join the new URL.

`scripts/republish-space` does this for server-link neighbourhoods. It needs
Python 3 and the `websockets` package (`pip3 install websockets`).

## When a migration is needed

Only a change inside a link-language bundle needs one: a release whose network
seed names a new link-language template. Changes to the executor or to the
link server need none; every neighbourhood picks them up when the service is
updated.

To tell which kind a release is, compare the seed of the running build with
the new one:

```bash
git diff <running sha> <new sha> -- rust-executor/src/mainnet_seed.json
```

No change to `knownLinkLanguages`: no migration. A changed entry: new
neighbourhoods use the new bundle (`[0]` is p-diff-sync, `[1]` the server link
language) and existing ones keep the old one. The CI workflow
`bootstrap-publish.yml` writes the seed after a merge to `dev` that touches a
language directory or `ad4m-ldk/`, so a PR that changes those paths is the kind
that can need a migration.

A changed bundle does not always force one. Existing communities keep working
on the old bundle as long as the link server still serves it. Migrate when they
need what the new bundle brings, or when the new bundle cannot read what the
old one wrote: the server link language that writes one sealed batch per
commit skips per-link entries, so it cannot take over an older room.

The script handles the server link language only. A p-diff-sync migration
(for example to the DNA that carries `proof.anchor`) follows the same plan, but
the script refuses such a source.

## What moves and what does not

| | After the migration |
|---|---|
| Shared links | Copied with their author, timestamp and proof (signature), so members see the same authors and verdicts. The copy goes through `runtime.exportData` and `runtime.importData` for the operator, through `perspective.snapshot` and `perspective.addLinkExpression` for a managed user; both keep the link expression as signed. |
| Local links | Copied, and stay local: they do not reach the new room. |
| Links with an `invalid` verdict | The operator's copy (`runtime.exportData` reads every stored link) keeps them, and the import judges their proofs again, so they stay `invalid`. A managed user's copy (`perspective.snapshot` leaves them out) does not. |
| Room and keys | A new link-server room (a fresh `UID`) with new room keys. The caller of the script authenticates first and becomes its admin. The old room's ACL and keys do not move. |
| Members | Each member joins the new URL. On an allowlist server they must be admitted to the new room first. Until they join, they stay in the old one. |
| Neighbourhood meta | The source's meta is published with the new neighbourhood. |
| Per-executor state | Settings and mounts tied to the old perspective stay with it. |
| WE's space record | The `we://url` link names the old address. The script prints every link that does. |
| The old room and perspective | Untouched. Links posted there after the run do not move. |

## Release order

1. Deploy the link server that accepts both the old and the new wire format.
2. Release the executor whose seed names the new bundle, and run `init` on each
   executor (the update procedures in `headless-executor.md` and
   `deploy/staging/README.md` do). Once it has run, the executor knows the new
   template, and new neighbourhoods use it.
3. Re-publish each existing community, once, from its owner's executor.

## Who runs it

The owner of the community runs it, on the executor that holds it: the copy
belongs to the caller, and the caller becomes the new room's admin.

- The main agent's spaces: the operator, with `--auth-file` naming a file that
  holds the admin credential.
- A managed user's space (multi-user mode): that user, with `--login <email>`
  (the script asks for the password) or `--auth-file` with their JWT. The
  script refuses the operator on a space the main agent does not own.

`--url` is the executor's WS-RPC endpoint (default
`ws://127.0.0.1:12000/api/v1/ws`).

## One community

1. Inventory. List the server-link neighbourhoods the caller sees: uuid, URL,
   template, owner DID, name.

   ```bash
   scripts/republish-space --list --auth-file ~/.config/ad4m/secrets/admin-credential
   ```

   A source still on the old template shows the old template address; a copy
   already on the new one shows the new address.

2. Dry run. It reads the source and picks the new template, then stops.

   ```bash
   scripts/republish-space <uuid> --auth-file ~/.config/ad4m/secrets/admin-credential --dry-run
   ```

   Expected on stderr: the source URL, its link language, template and params,
   then the new template with a fresh `UID`. It refuses a source that is not a
   server-link neighbourhood, a source already on the new template, and a
   space another agent owns. If the executor knows more than one other
   server-link template, pass `--template <address>`.

3. Run. Drop `--dry-run`. As the operator, `--export-file` sets where the
   executor writes the export (a path on the executor's host; default
   `./republish-<uuid>.json`). The file stays as a backup of the space.

   Expected: stdout is one line, `<old url> <new url>`. Stderr reports the
   links copied, the shared links that go to the new room, and the links that
   name the old address. A second run prints the same line and changes
   nothing. A run that broke before publishing leaves an unpublished copy
   named `<name> (republished from <uuid>)`; remove it with `perspective.remove`
   and run again.

4. Verify. Pass `--verify-url` and `--verify-auth-file` of a second agent on
   another executor. It runs `neighbourhood.join` on the new URL and waits until
   it holds every shared link with the same author, timestamp and link. The
   script exits non-zero if any is missing after `--verify-timeout` seconds.

5. Admit the members (allowlist servers only). The old room's ACL lists them.
   The link-server operator admits each DID to the new room (the new `UID`) on
   the operator page or with `POST /api/rooms/<new UID>/acl`
   (`link-server/README.md`, "Approving DIDs").

6. Tell the members the new URL.

### What a WE user does

A member opens WE's join dialog and pastes the new URL (`neighbourhood://<cid>`
or a `/space/<cid>` link). WE joins it with `neighbourhood.joinFromUrl` and
shows it as a new space beside the old one; the member can leave the old one.

The copied space record still names the old address in its `we://url` link, so
WE shows the new space with the perspective's name and no avatar. The owner
points the link at the new address with `perspective.updateLink` (the new link
is signed by the owner). This step has not been tried in WE.

## All communities on an executor

Each owner runs the loop on their own spaces: the operator for the main
agent's, each managed user for theirs (`--list` shows the operator every
space with its owner DID, so the operator knows whom to ask). Keep the output:
it is the record of old URL to new URL.

```bash
auth=(--auth-file ~/.config/ad4m/secrets/admin-credential)
old=<old template address>
scripts/republish-space --list "${auth[@]}" | awk -v t="$old" '$3 == t { print $1 }' |
  while read -r uuid; do
    scripts/republish-space "$uuid" "${auth[@]}" --dry-run >> migrations.txt || break
  done
```

Read the dry runs, then run the loop again without `--dry-run`.

The loop is safe to run again: a migrated space prints its line again. On a
headless executor or staging, run it on the host with the admin credential
and `--url` of the executor's RPC port (staging: `ws://127.0.0.1:12400/api/v1/ws`).
Then hand `migrations.txt` to whoever tells the members.

## Rollback

The source perspective and the old room are only read, so the old URL keeps
working. To roll back, members go back to the old URL, and the owner removes
the copy with `perspective.remove`. Links posted to the new room in between
stay there; copy them back by hand if they matter. The new room stays on the
link server until its operator deletes it.

## Worked example

A local run: one link server with `--auto-admit`, two multi-user executors.
Alice owns a space on executor 1 with 301 links: 150 by Alice, 150 by Bob
(executor 2) and one WE space record. Both templates are known to both
executors.

```text
$ republish-space <alice's uuid> --login alice@example.com \
    --verify-url ws://127.0.0.1:15430/api/v1/ws --verify-auth-file carol.jwt
  copied      301 links read, 301 in the copy, via perspective.snapshot + perspective.addLinkExpression (0.2s)
  published   neighbourhood://QmzSYwdbjD9L…, …
              301 shared links go to the new room; 0 local links stay on this executor (0.2s)
              1 links name the old address QmzSYwdj5rTB…, e.g. [{'predicate': 'we://url', …}]
  verify      joiner … holds 301 links, 301/301 shared links with the same author, timestamp and link, after 1.1s
neighbourhood://QmzSYwdj5rTB… neighbourhood://QmzSYwdbjD9L…
```

The script ran in 1.4 s. A second run printed the same line in 0.1 s. Bob joined
the new URL on executor 2 and held the same 301 links, 150 by Bob and 151 by
Alice. The source kept its 301 links and its URL, and the copy held the same
links with the same signatures. As the operator, the main agent's space of 301
links copied through export and import (`imported 301, covered 0, skipped 0`)
in 0.1 s, and a joiner held all 301 after 1.0 s.
