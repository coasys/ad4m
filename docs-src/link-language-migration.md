# Moving neighbourhoods to a new link language

This guide tells how to move an existing neighbourhood to a new server link
language. Terms in this guide have the meanings in
[the glossary](../mental-models/GLOSSARY.md).

## How a neighbourhood keeps its link language

The link language of a neighbourhood is a templated language. The executor
makes it from a source language and two template values: `SERVER_URL` and
`UID`. The language address is the hash of the bundle that results. The
neighbourhood expression names this language address. Thus a neighbourhood
uses one bundle for all of its life.

A new bundle can only reach the links of a neighbourhood through a new
neighbourhood. The move has three steps:

1. The owner copies the links of the neighbourhood into a new perspective.
2. The owner publishes the new perspective with the new source language. This
   makes a new link-server room with a new `UID`.
3. Each member joins the new `neighbourhood://` URL.

`scripts/republish-space` does steps 1 and 2 for a neighbourhood on the server
link language. After step 2, the script reads the old neighbourhood one more
time. It adds to the copy each link with the link status `Shared` that the
copy does not have. This is the catch-up pass. Each later run of the script
for the same neighbourhood does the catch-up pass again. Thus the members stop
writing to the old neighbourhood at a time that you tell them. After that
time, you run the script one more time. Then you send the new URL. Refer to
"Move one neighbourhood".

The script needs Python 3 and the Python package `websockets`. To install the
package, run `pip3 install websockets`. To test the script without an
executor, run `python3 scripts/republish-space.test.py`. CI runs this test.

## When to move neighbourhoods

A release needs a move only when it changes a link-language bundle. A change
to the executor or to the link server needs no move. Each neighbourhood gets
that change when you update the executor or the link server.

To find the type of a release, compare the bootstrap seed of the running build
with the bootstrap seed of the new build:

```bash
git diff <running sha> <new sha> -- rust-executor/src/mainnet_seed.json
```

- If `knownLinkLanguages` has no change, no move is necessary.
- If an entry in `knownLinkLanguages` changes, new neighbourhoods use the new
  bundle. Existing neighbourhoods keep the old bundle. Entry `[0]` is
  p-diff-sync. Entry `[1]` is the server link language.

The CI workflow `bootstrap-publish.yml` writes the bootstrap seed. It runs
after a merge to `dev` that changes a language directory or `ad4m-ldk/`. Thus
only a pull request that changes these paths can make a move necessary.

A changed bundle does not always make a move necessary. An existing
neighbourhood continues to work on its old bundle while the link server
accepts that bundle. Move a neighbourhood in these two conditions:

- Its members need a function that only the new bundle has.
- The new bundle cannot read the data that the old bundle wrote.

Example: the server link language that commits one sealed batch for each
commit ignores entries with one link each. Thus it cannot read the
link-server room of an older bundle.

The script accepts only the server link language. A move of p-diff-sync uses
the same three steps, but the script refuses a p-diff-sync neighbourhood. An
example is a move to the p-diff-sync DNA that has `proof.anchor`.

## What the move copies

| Item | Result of the move |
|---|---|
| Links with the link status `Shared` | The script copies each link expression with its author, timestamp and proof. Members see the same authors. As the operator, the script copies through `runtime.exportData` and `runtime.importData`. As a managed agent, it copies through `perspective.queryLinks` and `perspective.addLinkExpression`. Both paths keep the signed link expression. `runtime.importData` skips a link whose predicate is in the metadata vocabulary of the store (`rdf:reifies`, `ad4m://ontology/…`, `ad4m://system/…`). The script shows the number of skipped links and does not count them as copied. |
| Link verdicts | Each executor judges each copied link again when it stores the link in the new perspective. Thus a link verdict can be different from the link verdict in the old perspective. A link of a key that is revoked when the executor stores the copy can get the link verdict `flagged`, also if the old perspective shows `valid`. A `revoke` with a `since` time flags each link that the executor first receives at or after `since`. The executor receives each copied link again. A link can be `cantCheck` until the executor reads the key log of the signer. |
| Links with the link status `Local` | The script copies the local links of the owner's perspective. They keep the link status `Local`, so they do not go to the new link-server room. The local links of other members stay in the old perspective on their executors. The script does not move them, and the new URL does not give them. |
| Links with the link verdict `invalid` | Both paths copy them: `runtime.exportData` reads all stored links, and the script reads with `perspective.queryLinks` and `includeUnverified: true`. The executor judges them again when it stores the copy. The verification in step 7 of "Move one neighbourhood" does not expect them, because `perspective.snapshot` does not show them. |
| Link-server room and room key | The new link-server room has a new `UID` and a new room key. The agent that runs the script authenticates first, so it becomes the admin of the new link-server room. The admitted DIDs and the room keys of the old link-server room do not move. |
| Members | Each member joins the new URL. On a link server with an allowlist, the link-server operator must admit each member to the new link-server room first. A member who does not join stays in the old link-server room. |
| Neighbourhood meta | The new neighbourhood expression has the meta of the old one. |
| Executor data of the old perspective | Settings and mounts of the old perspective stay with the old perspective. Each member sets them again on the new perspective. |
| WE space record | The `we://url` link names the old neighbourhood address (the old URL without `neighbourhood://`). The script shows each link that names the old neighbourhood address. |
| Old link-server room and old perspective | The script does not change them. Each catch-up pass copies the links with the link status `Shared` that the old perspective of the owner has at that time. Links that members add there after the last catch-up pass do not go to the new neighbourhood. Thus the old neighbourhood is read-only after the stop time. |

## Release order

1. Deploy a link server that accepts the old and the new commit format.
2. Release the executor whose bootstrap seed names the new bundle. Run `init`
   on each executor. The update procedures in `headless-executor.md` and
   `deploy/staging/README.md` include this step. After `init`, the executor
   knows the new source language, and new neighbourhoods use it.
3. Move each existing neighbourhood one time, from the executor of its owner.

## Who runs the script

The owner of the neighbourhood runs the script on the executor that holds the
neighbourhood. The copy belongs to the agent that runs the script. That agent
becomes the admin of the new link-server room.

- For a neighbourhood of the main agent, the operator runs the script. Give
  `--auth-file` with a file that holds the admin credential.
- For a neighbourhood of a managed agent (multi-user mode), the user of that
  managed agent runs the script. Give `--login <email>`, and the script asks
  for the password. Or give `--auth-file` with a file that holds the user
  token.

The script refuses the operator on a neighbourhood that the main agent does
not own.

`--url` gives the WS-RPC endpoint of the executor. The default is
`ws://127.0.0.1:12000/api/v1/ws`.

## Move one neighbourhood

In these steps, `<credential file>` is a file that holds the admin credential.

1. Tell the members about the move. Give them a stop time. After the stop
   time, the members must not write to the old neighbourhood. A link that a
   member writes after the stop time does not go to the new neighbourhood.

2. Make a list of the neighbourhoods on the server link language:

   ```bash
   scripts/republish-space --list --auth-file <credential file>
   ```

   Each line shows the perspective UUID, the URL, the source language address,
   the DID of the first owner and the name. A neighbourhood on the old bundle
   shows the old source language address. A neighbourhood on the new bundle
   shows the new source language address.

3. Do a dry run. The dry run reads the neighbourhood, selects the new source
   language and then stops. It changes nothing.

   ```bash
   scripts/republish-space <uuid> --auth-file <credential file> --dry-run
   ```

   Make sure that stderr shows these items:
   - the old URL, its link language, its source language and its template
     values;
   - the new source language and a new `UID`.

   The new source language is the server link language of the bootstrap seed
   in the checkout of the script (`rust-executor/src/mainnet_seed.json`). The
   executor must know it: `runtime.linkLanguageTemplates` must list it. Thus
   run the script from a checkout of the release that the executor runs. To
   use a different source language, give `--template <language address>`.

   The script refuses these perspectives:
   - a perspective that is not a neighbourhood on the server link language;
   - a neighbourhood that already uses the new source language, also with
     `--template`;
   - a neighbourhood that another agent owns.

4. Run the script again without `--dry-run`.

   As the operator, `--export-file` sets the file that the executor writes
   the export to. This path is on the host of the executor. The default is
   `./republish-<uuid>.json`. The file stays after the move as a backup of
   the neighbourhood.

   Make sure that stdout shows one line: `<old url> <new url>`. Stderr shows
   these numbers:
   - the number of links that the script copied, and the number of links that
     `runtime.importData` skipped;
   - the number of links that the catch-up pass added;
   - the number of links that go to the new link-server room;
   - the links that name the old neighbourhood address.

   If the script stops before it publishes, an unpublished perspective stays.
   Its name is `<name> (republished from <uuid>)`. Remove this perspective
   with `perspective.remove`, then run the script again.

5. After the stop time, run the script again without `--dry-run`. Before you
   do this, make sure that the old perspective of the owner has the last
   links of the members. For example, compare the number of links with the
   link status `Shared` on the executor of the owner and on the executor of
   each member. The script finds the copy of step 4 and makes no second copy.
   It does the catch-up pass again and shows the number of links that it
   added. Then it shows the same line as in step 4. A run with `--dry-run`
   does not do the catch-up pass.

6. On a link server with an allowlist, admit the verification agent of step 7.
   The link-server operator admits its DID to the new link-server room. To do
   this, use the operator page or `POST /api/rooms/<new UID>/acl`. Refer to
   "Approving DIDs" in `link-server/README.md`.

7. Make sure that a second agent gets the links. Run the script again with
   `--verify-url` and `--verify-auth-file` for an agent on a different
   executor. The script finds the copy of step 4 and does the catch-up pass
   again. It makes this agent join the new URL. Then it waits until the agent
   has each link of the copy with the link status `Shared`, with the same
   author, timestamp and link. If a link is missing after `--verify-timeout`
   seconds, the script stops with an error. On a link server with no
   allowlist, you can also give these options in step 5.

8. On a link server with an allowlist, admit the members. The admitted DIDs of
   the old link-server room are the list of members. The link-server operator
   admits each DID to the new link-server room, as in step 6.

9. Send the new URL to the members. The old neighbourhood stays read-only.
   Tell the members not to write to it.

### Steps for a WE member

1. Open the WE join dialog.
2. Paste the new URL. Use the `neighbourhood://<cid>` form or the
   `/space/<cid>` link form.

WE joins the new neighbourhood with `neighbourhood.joinFromUrl`. WE shows it
as a new space next to the old space.

Do not leave the old space until the new space has the same number of links
with the link status `Shared` as the old space. The old perspective also keeps
the member's links with the link status `Local`.

The copied space record has a `we://url` link that names the old neighbourhood
address (the old URL without `neighbourhood://`). Thus WE shows the new space with the name of the perspective and with
no avatar. To correct this, the owner changes the link to the new address with
`perspective.updateLink`. The owner signs the new link. This step is not
tested in WE.

## Move all neighbourhoods on an executor

Each owner moves the neighbourhoods that it owns:

- The operator moves the neighbourhoods of the main agent.
- The user of each managed agent moves the neighbourhoods of that managed
  agent.

For the operator, `--list` shows all neighbourhoods and the DID of the owner of
each. Use this list to find the users that must move their neighbourhoods.

With `--mine`, `--list` shows only the neighbourhoods that the caller can move.
The loop below uses `--mine`, thus the script does not stop at a neighbourhood
of a different owner. The operator runs the loop with the admin credential. The
user of a managed agent runs the same loop with
`--auth-file <file with the user token>`.

Keep the output of the loop. It is the record of each old URL and its new URL.

```bash
auth=(--auth-file <credential file>)
old=<old source language address>
scripts/republish-space --list --mine "${auth[@]}" | awk -v t="$old" '$3 == t { print $1 }' |
  while read -r uuid; do
    scripts/republish-space "$uuid" "${auth[@]}" --dry-run >> migrations.txt || break
  done
```

1. Tell the members of each neighbourhood the stop time, as in step 1 of
   "Move one neighbourhood".
2. Run the loop with `--dry-run`.
3. Read the result of each dry run.
4. Run the loop again without `--dry-run`.
5. After the stop time, run the loop again without `--dry-run`. For a moved
   neighbourhood, the script does the catch-up pass and shows the same line
   again.
6. Send `migrations.txt` to the person who tells the members.

You can run the loop again with no risk.

On a headless executor or on staging, run the loop on the host of the
executor. Use the admin credential and give `--url` with the RPC port of the
executor. On staging, the URL is `ws://127.0.0.1:12400/api/v1/ws`.

## Rollback

The script only reads the old perspective and the old link-server room. Thus
the old URL continues to work.

To go back:

1. Tell the members to use the old URL again.
2. As the owner, remove the copy with `perspective.remove`.

Links that members added to the new link-server room stay there. If you need
these links, copy them to the old neighbourhood manually. The new link-server
room stays on the link server until the link-server operator deletes it.

## Example

This test ran on one link server with `--auto-admit` and two executors in
multi-user mode. Alice owns a neighbourhood on executor 1. It has 301 links
with the link status `Shared`: 150 links by Alice, 150 links by Bob, and one
link with the link verdict `invalid`. Bob and Carol are on executor 2. Both
executors know the old and the new source language.

```text
$ republish-space <alice's uuid> --auth-file alice.jwt
  added 301/301
copied      301 of 301 links read, via perspective.queryLinks + perspective.addLinkExpression (not the operator) (0.1s)
published   neighbourhood://QmzSYwdcWPw2…, link language QmzSYwdcuNsU…, perspective dff2513f-…
catch-up    0 shared links of the source added after the first read
            301 links in the copy: 300 shared links go to the new room, 0 local links stay on this executor (3.5s)
neighbourhood://QmzSYwdjDdsW… neighbourhood://QmzSYwdcWPw2…

(Alice adds one link to the old neighbourhood.)

$ republish-space <alice's uuid> --auth-file alice.jwt
already republished as perspective dff2513f-…
  added 1/1
catch-up    1 shared links of the source added
neighbourhood://QmzSYwdjDdsW… neighbourhood://QmzSYwdcWPw2…

$ republish-space <alice's uuid> --auth-file alice.jwt \
    --verify-url ws://127.0.0.1:15430/api/v1/ws --verify-auth-file carol.jwt
already republished as perspective dff2513f-…
catch-up    0 shared links of the source added
verify      joiner … holds 301 links, 301/301 shared links with the same author, timestamp and link, after 2.6s; authors [<alice>, <bob>]
neighbourhood://QmzSYwdjDdsW… neighbourhood://QmzSYwdcWPw2…

$ republish-space <uuid of the copy> --auth-file alice.jwt --dry-run
Refusing: the source already uses the new template QmzSYwdnAcbE…
```

Results:

| Check | Result |
|---|---|
| Time of the first run | 3.6 s |
| Run after the new link | The catch-up pass adds the new link. The next run adds 0 links. |
| Carol joins the new URL on executor 2 | Carol has the 301 links that are not `invalid`: 150 by Bob, 151 by Alice |
| Old perspective | Same links and same URL |
| Copy | The first run copies the 301 links with the same signatures. The `invalid` link keeps the link status `Shared` and the link verdict `invalid`. |
| The copy as the source | The script refuses it |
| Operator: a neighbourhood of the main agent with 301 links | `runtime.importData` gives `imported 301, covered 0, skipped 0` in 0.1 s. A second agent has all 301 links after 1.0 s. |
