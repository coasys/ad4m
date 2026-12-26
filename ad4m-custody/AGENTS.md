# ad4m-custody: the desktop apps' master-key custody

The person's master key never rests in the executor or in a web view. Both desktop apps keep it
here: the Tauri app links this crate into its main process, and the Electron app runs it as the
`ad4m-custody` sidecar beside the executor. One implementation of everything that matters — the vault,
the flows, reading the identity store from the executor — for both shells.

`DesktopVault` keeps master keys over the macOS keychain, or sealed under a passphrase (Argon2id,
XChaCha20-Poly1305) in the Linux Secret Service, or in `<data dir>/coasys/custody/<scid>.bin` (`<data dir>/coasys-production/custody` for a production app, `<data dir>/coasys-dev/custody` for a development build)
(mode 0600) — on Linux where there is no Secret Service (`$XDG_DATA_HOME`), and on macOS where the
build lacks the `keychain-access-groups` entitlement (`~/Library/Application Support`), which the
data-protection keychain requires: an unsigned or ad-hoc-signed build, as a dev build is (the app
writes and deletes a test item once at start: only a write shows the missing entitlement, a read
finds nothing; then a file holds a new key behind a passphrase). The place is
decided per identity, not for the whole app: the folder (`host::custody_dir`) is shared by every
account and every desktop app of the same universe on the computer (a production app has its own folder,
and its names in the keychain and the Secret Service start with `production:`, `host::secret_namespace`;
a development build, one nobody sealed, has the folder `coasys-dev` and the prefix `development:`;
staging keeps the folder and the bare names of the builds made before the universes split, which
were staging builds, so their keys stay found and a production build never sees them; `host::Universe` is `ad4m_ldk::universe::Universe`), so each key is used wherever it already rests — a
`<scid>.bin` stays in the file, opened with its passphrase, while another identity's key in the
keychain beside it asks for none — and only a new key goes to the keychain or the Secret Service
when this build can use one. Nothing moves on its own; a key kept on both sides, or a store that
cannot say whether it holds one, is refused rather than guessed at.

The folder is shared; the macOS keychain is not, in practice. A key in the data-protection keychain
is readable only by a build signed with the same `keychain-access-groups` entitlement, and only on this
Mac: a master key is added as `AccessibleWhenUnlockedThisDeviceOnly`, so a backup or Migration
Assistant does not carry it to another Mac, where it would be a copy of the master key that no count
of copies sees (a key added before this keeps its class until it is written again). The Electron
sidecar carries none, so it reads only the sealed files: a key a signed Tauri build put in the
keychain is not usable from the Electron app, and the identity it belongs to cannot be changed
there. A key in a sealed file opens from either app with its passphrase. On Linux both apps reach
the same Secret Service.

Beside each executor's device key the store keeps this computer's **custody enc key**: an X25519 key
made at random by the first identity step the person starts on that executor, and never derived from
the words, the master key or the device key. It goes in the keychain or the Secret Service as
`coasys.custody.enc/<device key>`, or in the same folder as `<device key>.enc` (mode 0600), wherever
a new master key would go. It asks for no unlock: the main window's state reads the record on every
call, and only looks the key up. With none kept yet, that read opens the record only where the
executor's own wallet can, and reports no master key waiting. A link that may keep the master key lists it in the key log, so the device holding the master
key seals the master key and wraps the record key to it. The crate opens both here
(`CustodyEncKey`, through the identity client's `WithEncKey`), and the executor only passes the
sealed text on (`identity.inboxSealed`). A key lost from the store cannot be made again; the log
then lists one this computer does not have, and `publicState` says `encMismatch`: revoke this
computer from a device that holds the master key, and link it again.

**What the enc key guards, and what it does not.** It keeps a master key in transit out of the
executor's reach: the executor, and anyone who reads its RPC, sees only sealed text. It does not
guard against another process running as the same OS user. In the folder store the key is raw
bytes in a 0600 file, and an unlocked Secret Service collection gives it to any client in the
user's session. Such a process (the executor itself, and the language code it runs, included) can
read the key and open a master key sealed to this computer while one waits in the inbox, and the
record key wrapped to it. The macOS keychain narrows this to builds with the same
`keychain-access-groups` entitlement. A master key at rest is guarded apart from the enc key: by
the keychain's unlock, or by the passphrase of its sealed file. Holding the enc key behind an
unlock too would close the gap, but the main window's state reads it on every call (above).

The crate runs the identity client's flows — make the identity, add a device, unlink one, revoke
one — and reaches the executor only over its RPC with the custody credential. It is its own crate so
nothing of it links the executor; `tests/boundary.rs` keeps it so. No Windows: the desktop apps
start there without identity. The word steps (make from new words, restore, rotate the master key)
are `ad4m-identity-steps`, which the phone's `ad4m-phone-custody` runs too; this crate holds the
identity window's conversation and its vault around them.

An **unlink** retires a device: it signs nothing new, and what it signed before stays valid. A
**revoke** is for one lost or stolen, and takes the time the person no longer trusts it from
(`since`, ms, asked on the confirm screen; none is the revoke's own time). The store refuses a
`since` in the future or before the device was added, and the confirm screen says so. A revoke may
follow an unlink. The master key signs both, so this computer cannot change its own key; the key
unlinking itself needs the device key, which custody does not hold. A revoke asked by another
device's `confirm-revoke` request carries no `since` on its first try; the retry after a published
rotation (below) takes one.

Only the **identity window** runs a flow. Its front end is shared too (`packages/identity-window`);
each app opens it, gates its calls to that window, and answers the main window with how a step
ended — never a screen. See each app's `DEVELOPMENT.md`.

## The sidecar

`ad4m-custody --executor-port <port> --universe <development|staging|production|local> [--custody-dir <dir>]`. The
universe is required (exit 2 without it): an app of one universe keeps its master keys, pending incepts and
Secret Service / keychain item names apart from the other two's (see below). A `--custody-dir` override must
name a different directory for each universe, or the two share one file vault. It reaches the executor with the
**custody credential** — the one the executor's `--custody-channel` admits, distinct from the admin
credential the app's window gets — and reads it from the **first line of its stdin**, before any
request. Never an argument (`ps` shows arguments to every user) and never the environment (a process's
`/proc/<pid>/environ` is readable through the executor by whoever holds the admin credential): the
sidecar refuses to start with `AD4M_CUSTODY_CREDENTIAL` or `AD4M_CUSTODY_CREDENTIAL_FILE` set, or
without a non-blank first line ending in a newline (exit 2). The executor takes the same credential
the same way: started with `--custody-channel`, it reads the first line of its own stdin and exits 78
if either variable is set. It takes no identity store setting: it asks the executor which store it
uses, as below. After the credential line it speaks lines of JSON on stdin and stdout
(`src/sidecar.rs`):

```text
→ {"id": 1, "method": "start", "params": {"step": {"kind": "create"}}}
← {"id": 1, "result": {"screen": {"screen": "show-words", "words": […]}, "outcome": null}}
```

| Method           | Params    | Result                                        |
| ---------------- | --------- | --------------------------------------------- |
| `publicState`    |           | `CustodyPublic`                               |
| `forgetUnlinked` |           | `null` ("Unlinking this computer", below)     |
| `credentials`    |           | the identity's credentials ("Guardians and recovery", below) |
| `keepCredential` | `{sealed}` | `{vrc, reply}`: writes one credential into the record; `reply` is the sealed accept for a proposal, else `null` |
| `acceptShare`    | `{code}`  | `null`: keeps a guardian's share of an owner  |
| `start`          | `{step}`  | `{screen, outcome}` — the step's first screen |
| `step`           | `{input}` | `{screen, outcome}` — the next screen         |
| `cancel`         |           | `null`, or `{screen, outcome}` (below)        |

**`publicState` reads.** It publishes no identity, sends no master key and takes none that waits in
the inbox. Whatever changes something is a step the person starts, or `forgetUnlinked`, with one
exception: after a rotation it brings the kept master key up to the key log ("Devices and the master
key" below). That exception asks the person nothing. It never puts up an unlock prompt: on a locked
Secret Service keyring the kept and staged keys' indexes read as unknown, and nothing is brought
forward until a read can see them. An inbox that cannot be read counts as one where a master key
waits, so nothing is taken from it.

It also makes one write on purpose: reading the private record raises that record's high-water mark
(`record-seen.json`, "Marks and kept publishes" below) to what was served. The mark is what refuses
an older record served back later, and a read that did not note what it accepted would leave every
record seen only on screen open to that rollback.

`cancel` answers `null` once the open step is ended and wiped, and the host may close the window.
Cancelling a shown code ends it on the executor (`identity.endPrepared`): its ticket read stops,
and every claim of it is cancelled, including one whose event has not reached custody yet. A cancel
that cannot finish answers `{screen, outcome}` instead, and the host shows that screen and keeps the
window open. That happens when the executor did not answer in 10 seconds, when it refused the call
or gave an unknown answer before custody saw a claim, when this computer had already joined, or
when the add of a host was already published (`cloud-added`, with its `note`). The retry of
pending pushes after an add runs beside that wait: neither the add's reply nor a cancel waits for it.
The reply goes first, and the retry then runs to its end, so the mark of a push that failed is never
lost half way. A cancel that comes meanwhile is answered at once (`null`), a state read too, and any other request is refused as busy. A keychain unlock that blocks inside the retry still holds the custody thread.
When the executor refuses or gives an unknown answer after custody saw a claim, custody cancels that
claim with `identity.cancelJoin`: the executor stops reading the code after its first claim, so a confirmed
cancel answers `null`, and an unconfirmed one answers the screen.

`outcome` is `done`, `failed` or `null` until a screen ends the step. Failures are
`{"id", "error": "<sentence>"}`, and a line that is not a request is answered with `"id": null`. No
error repeats what a request carried. Answers come as they are ready, not in order: a `wait-claim`
step can wait for minutes while `cancel` and `publicState` are answered. When stdin closes the open
step is cancelled and the process exits 0, so it never outlives its host; a bad configuration exits 2.
Log lines go to stderr and carry no secret.

A request line is at most 64 KiB (`MAX_LINE`); a longer one is answered `"line too long"` with
`"id": null`, and the line after it is read as usual. A last line of exactly that length, ended by
the end of input rather than a newline, is read.

**What is wiped, and what is not.** The master key, the seed and the words are held in `Secret`s and
`Zeroizing` buffers inside this crate, wiped when the step that made them ends. A word or a passphrase
the person types reaches the sidecar in a request line, and from there the copies this crate makes
are wiped (the exceptions are listed below): the line is read into a buffer allocated once (`sidecar::Lines`) and wiped as soon as its request
has been read, before custody is asked to answer it; its params are
read from the line's own text with no intermediate JSON value, and the step input holds each secret
in a `TypedSecret`, which wipes itself when dropped — when the step reads it, refuses it, is
cancelled before reading it, or the input is malformed. `tests/step_input_wipe.rs` replaces the
allocator and checks that no byte block (alignment 1: strings and byte buffers) freed while the
sidecar serves still holds the secret; a copy inside a block of larger alignment is not seen. The Tauri
app's command takes the same `StepInput`, so the copy custody keeps is wiped there too.

The copies made before the sidecar have no such guarantee, and cannot be given one:

- **The identity window.** The words and the passphrase are the values of `<input>` fields in a web
  view. The window empties the fields when a step leaves them, but the JavaScript strings, the DOM's
  copies and anything the engine kept are freed by its garbage collector, never wiped.
- **The host's IPC.** The Electron app sends the step input over IPC to its main process, which
  writes it to the sidecar's stdin as a JavaScript string; the Tauri app's command arguments arrive
  as a JSON message that Tauri parses before the command sees it. Both are the runtime's copies,
  freed when it chooses.
- **Below the line buffer.** Tokio reads stdin through buffers of its own (the `BufReader` and the
  blocking stdin reader's), which are reused and freed at exit, not wiped.
- **An escaped string.** serde_json unescapes a string with a `\` escape in it into a scratch buffer
  of its own, and an internally tagged input is buffered once to find its `kind`: a word list has no
  escapes and is borrowed from the line, but a passphrase with a `"` or a `\` in it leaves an
  unescaped copy in that scratch buffer.

## The identity store

**The universe names its identity store, not the app.** The executor's bootstrap seed carries
`identityStore: { url, keys }` — the store's URL and the keys that sign its heads — and the
executor uses that store unless it is given another. An app holds no store URL or key of its own; the
mainnet seed names its store and key (`https://store.coasys.id` in a production release,
`https://store-staging.coasys.app` in a staging build, fixed when it is built), so an ordinary build
makes, links and revokes identities with no configuration. Every seed field is required: an account
set up before seeds carried `identityStore` keeps its old `mainnet_seed.seed` (both apps run `init`
only when there is none), and an executor built for a release that still defaulted the missing
fields reads it; a seed that does not parse as the current full shape is refused — `init`
writes nothing over it. To recover, remove the old `mainnet_seed.seed` and run `init` on the
folder again: it writes the build's seed (the rest of the folder predates the universes and
belongs to staging, so a build of another universe's should start on a fresh folder instead).

A staging or dev build on another store passes it to the executor as two settings, named as the executor's own CLI
names them: `AD4M_IDENTITY_STORE_URL` (where the store is) and `AD4M_IDENTITY_STORE_KEYS` (its
signing keys, comma-separated multikeys — the executor accepts a head from the store only when one
of these signed it). Given, they win over the seed's store. The Tauri app reads each from its
run-time environment, and otherwise from the value the build was compiled with (`option_env!`), so
a build handed to somebody carries them; the Electron app passes its environment to the executor it
starts. Either app only passes them on: nothing in an app — this crate and the sidecar included —
reads them to decide anything. A production build refuses either setting and does not start: it
uses only the store its sealed seed names.

```sh
# A demo Tauri build that carries its store. Set both while compiling; cargo rebuilds when they change.
AD4M_IDENTITY_STORE_URL=<store url> AD4M_IDENTITY_STORE_KEYS=<store key> pnpm tauri:build

# Development, or to point either app at another store for one run:
AD4M_IDENTITY_STORE_URL=<store url> AD4M_IDENTITY_STORE_KEYS=<store key> pnpm tauri:dev
AD4M_IDENTITY_STORE_URL=<store url> AD4M_IDENTITY_STORE_KEYS=<store key> pnpm electron:dev
```

`tests/live.rs` starts a local store and sets both.

**What store the executor uses, and whether it trusts it, is the executor's answer:**
`identity.status` reports `store: { url, trusted } | null`. The custody service asks it before every
step and for its public state (`status_and_store`, `trusted_store` in `src/service.rs`), in the Tauri
app and the sidecar alike; it restates no rule of the executor's. Link a device names `store.url` in
its offer link, which the claiming device publishes through.

**With no store, or one the executor trusts no key for, nothing can make or change an identity, and
the app says so.** That is a universe whose seed names no store, or a build that names a store URL
without its key: the executor would refuse every publish (`no-store-keys`). So the custody service
refuses make, add-device, unlink and revoke before anything starts — before any words are made — and
reports `blocked` in its public state. The first-run screen then draws "Make my identity here"
disabled with the reason, and "Start now" is the way in. While the executor is not answering yet,
nothing is known and nothing is reported blocked; the step itself asks again.

The executor's agent language has to serve identity: the default mainnet agent language answers a
publish with "the agent language does not serve identity-append". ad4m's identity suite, and
`tests/live.rs`, run the executor with the centralized agent language for that reason.

## The email check

`create` checks an email address before it makes the identity, when the executor's universe sets
`identityServices` (`runtime.info`; `Platform` in `src/platform.rs` calls its
`/api/vouch/email/start` and `/verify`). The check follows the confirmed words, because the DID is
known from them and the executor's device key, and the vouching token is bound to the DID. Screens
`enter-email` and `enter-email-code` take the inputs `email`, `email-code`, `new-code` and
`change-email`. The one-use token goes with event #0 as `identity.publish`'s `vouchToken`. A
universe without `identityServices` (`local`) asks for no email. A kept incept that is published
again (see below) goes without a token, until the store answers `vouch-required` or `vouch` (not
refused for good): `create` then offers the email check again for the pending DID and publishes
the incept with the new token. The vouching service answers the same note for the same address
and DID, so this always gets the person out.

## Pending identities

`create` keeps the identity's incept in `<custody dir>/pending-incepts.json` until its publish is
confirmed, and the next attempt publishes it again: `create` (or `show-code`, before it shows a
code) when the person starts it, with no unlock; never a state read, which reports it as `pending`.
That folder is shared by every account on the
computer, so an account only finishes — or reports — an incept that lists its own executor's device
key. An incept that can never be published is not retried forever: one whose executor already
speaks for another identity is forgotten, and one the store refused for good (its key already in a
key log, a different log under its identifier, an event it calls invalid) is shown with its cause
when the person next makes an identity, with "Discard" to forget it. Discarding forgets the
incept only; the master key stays where it rests.

## Marks and kept publishes

The same folder keeps what the identity client asks its vault to remember, none of it secret:

- `pending-publishes.json`: a signed key-log event not yet seen in a served log, one per identity, so
  a publish whose answer was lost is sent again rather than signed over. Keeping is a
  compare-and-set: a flow that finds another event at its seq or past it, in that slot or in the head
  mark below, keeps and publishes nothing, unless it is the kept event its log check chose to
  rotation. One whose publish the store refused stays kept, written with `"refused": true`, and is not
  sent again, also after a restart. Keeping an event again clears the mark, and forgetting the event
  removes it.
- `head-used.json`: the newest key-log head a use of the master key was served with. A log that is
  older, or another branch, is refused before the master key signs or seals anything. Noting a head
  is a compare-and-set under the folder's lock: the mark rises only to a head whose log holds it.
  Where the mark holds another event at that seq, or is below it on a branch the head's log does not
  have, it stays and the flow stops. A head below the mark leaves it.
- `record-seen.json`: what this computer has accepted of the private record (its version, and the
  counters of the recovery attestations and of each device's holder fact, `holderFacts`), so an older
  one served back is refused.

The two mark files are noted in `custody-metadata.json` and never removed. One that is noted but gone
is an error, not an empty start, since an empty start would accept the older log or record. No step in
the app resets a lost mark (`src/pending.rs`).

`holder-facts.json` keeps, per identity, this computer's holder fact once the kept master key has
proven it (below). It is kept only beside a key at the index it names, goes when that key is rotated out
or forgotten, and is not secret.

One more list, `owed-marks.json`, names the identities whose private record may not yet say what
this computer keeps of their master key. The entry is made before a key is stored or promoted, under
the same lock, so a stop at any point leaves it; a link or a rename that lists this computer while
its kept key has no proven fact makes it too. It is cleared only when the holder mark written from
the kept key lands, the vault keeps the proof of a kept key, and the custody epoch is still the one
that write started from, compared and removed under one lock: the entry stays when the kept key
changed during the write. A mark a flow wrote itself does not clear the entry, so the next try writes
it once more. A link, unlink, revoke, answered request, master key rotation and restore try before
their last screen, with no key sent again; `publicState` does not. Writing a fact already proven
needs only the device key (the identity client's `hold_mark`). Proving one, and a record whose
recovery key waits for the master's attestation, need the master's signature
(`complete_pending_mark`): those steps give it where the store unlocks itself (on macOS the keychain
may ask for the person) or they hold the passphrase. Forgetting a key adds no entry.

Beside it, `custody-notes.json` holds the identity client's custody notes: per identity and device
key, that device's account of its own custody decisions (a key kept here whose record mark is owed,
a release). The notes do not replace `owed-marks.json`. The client reads the note to know that a
take or promote here still owes its mark, so `publicState` runs `refresh_master` for it, and while
it stays owed `publicState` answers `recordOwed`, apart from `masterWaiting`, so that `take-master`
makes the mark from the note, after asking a sealed item's passphrase. A take that kept the key and
failed its record write leaves the inbox message too, so both can be true; which card the app shows
then is item 11 of `mental-models/agents/identity/person-identity/README.md` (the waiting key, whose
take makes the mark). With only `recordOwed`, the Devices page shows "Finish setting up this
computer", and a
make whose record write failed ends on `identity-ready` with a `note` that says so. The notes are not secret, and a notes file that was
written and is gone is an error, never "no note".

A kept key can also be lost with no removal (a wiped store, a reinstall), and the record then still
counts this computer as a copy. When the vault keeps no key (`keeps_master`, which asks whether the
item exists and reads none) while the record claims a key for this computer, `publicState` runs
ad4m's `unlist_lost_master`, which lists it as holding none and does nothing else. It reads no
inbox, so a master key that waits there, or arrives during the read, is not taken: it waits for
`take-master`. The claim is ad4m's `claims_master`: the entry says `holdsMaster: true`, or says
`false` beside this computer's own fact that it keeps one. A store that cannot look says nothing,
and an item that does not open or says no index is still kept. This needs the computer's enc key
still kept: without it the record cannot be read.

## Guardians and recovery

The guardian paths of format 2 run in `src/service/guardian_steps.rs`; the window drives them with
`IdentityStep`s and draws the `Screen`s they return, and the secrets (the 12 words, the share key,
the new words of a recovery) stay in this process. The store's delays come from the store: `GET
/v1/health` names `changeDelayS`, `minRecoverDelayS` and `maxRecoverDelayS`, and a store that does not
is refused (no delay is guessed). The identity-client flows (`guardians`, `approve`, `recover`,
`cancel`, `vouch`) do the work; custody adds the steps and the unlock.

| Step                     | Where                          | Screens and inputs |
| ------------------------ | ------------------------------ | ------------------ |
| `choose-guardians`       | a computer with the master key | `choose-guardians` (people with a credential, `eligible`/`daysLeft`, the delays) → input `guardians {guardians, threshold, delayS?}` → `enter-words` (`guard`) → `twelve-words` → `guardians-queued` (`dueAtMs`, a `handovers[].code` for each guardian, the recovery `card`) |
| `approve-recovery`       | a guardian's computer          | `enter-ask` → input `ask {code}` → `approve-recovery` (whose recovery, the context) → `confirm` → `recovery-approved` (`code`, `qrSvg`) |
| `recover-with-guardians` | a computer of no identity      | `enter-identity` → `identity {did}` → `enter-policy` (when the record cannot be read) → `policy {card}` → `show-words` (the new words) → `recovery-asks` (one ask per guardian) → `approval {code}` each → `confirm` → `recovery-waiting` → `check` → `guardian-recovered` |
| `cancel-pending`         | a computer with the master key | `enter-words` (`cancel`) → `twelve-words` → `pending-cancelled` |

Only a person with a credential at least `changeDelayS` old can be chosen (`CredentialTooYoung`; the
screen says the days left). Each approval answers its own ask, and a `recover` waits the delay the
owner chose. The share a guardian keeps arrives as the `handovers[].code` text through
`acceptShare`; the approval goes back to the recovering computer as text (`recovery-approved.code`).
The words and share key of a recovery live in memory while the delay waits: quitting the app ends it,
and a new recovery starts again. `cancel-pending` takes the 12 words, as `cancel` derives the master
from them.

`credentials` lists `[{did, context, madeAtMs, credential}]` (`credential` is the `Vrc` object
`neighbourhood.requestAdmission` takes in `vrcs`). `keepCredential` takes the sealed text of a
vouch proposal or accept, writes it with `vouch::receive`, and answers `{vrc, reply}`: for a
proposal, `reply` is the sealed accept to carry back to the proposer (the executor opens a message
once, so nothing else can give it); `acceptShare` writes a handed-over
share into the guardian's record. All three run with no step open and are `busy` while one is.

The feature `format-2` builds the format-2 events; the steps' tests need it. The test against a real
store (`identity_store::router`, in process) covers the choice, the shares, the approvals and the
posted `recover` landing after its delay; it stops there because the test executor (`ViaStore`)
cannot read a log that holds a landed `recover`, which the executor can.

## Devices and the master key

The steps the main window may open (`IdentityStep`) besides `create`, `unlink` and `revoke`
(of another device):

| Step               | Where                          | What it does                                                                                                                                                                                                                                                                      |
| ------------------ | ------------------------------ | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `add-device`       | a computer with the master key | gives a server an offer link (QR and text), then the match code, then signs the `add`                                                                                                                                                                                             |
| `add-bot`          | a computer with the master key | `add-device` with a bot offer, which the bot claims itself; its key joins the log marked as a bot                                                                                                                                                                                 |
| `add-cloud-device` | a computer with the master key | adds a host (Coasys cloud, or one by address) as a device: asks for an invite where the host wants one, then the host's managed agent claims the offer, the match code, and the `add` (see Cloud devices and hosts)                                                               |
| `scan-device`      | a computer with the master key | "Enter code": takes the `coasys:device:1:…` code a new device shows and sends it the offer Also takes a browser's link (`https://<auth domain>/link#<code>`). The code says what shows it (`DeviceString::kind`): for a browser's the match screen carries `browser: true`, and the device is listed as a Browser that never gets the master key |
| `show-code`        | a computer of no identity yet  | "Show code": its device code as a QR code and a copyable link, until a holder links it                                                                                                                                                                                            |
| `take-master`      | a linked device                | "Accept master key": keeps the master key another device sent here                                                                                                                                                                                                                |
| `retry-send`       | a computer with the master key | "Send master key": unlocks and sends again each master key on the retry list                                                                                                                                                                                                      |
| `ask-master`       | a linked device                | "Ask for master key": posts a `send-master` request for a holder to answer                                                                                                                                                                                                        |
| `answer-request`   | a computer with the master key | answers another device's `send-master` or `confirm-revoke` request, on the person's yes                                                                                                                                                                                           |
| `rename`           | a computer with the master key | names a device in the identity's private record                                                                                                                                                                                                                                   |
| `rotate-master`    | a device of the identity       | "Rotate master key": takes the 12 words and publishes a `rotate`; this computer keeps the new key                                                                                                                                                                                 |
| `restore`          | a computer of no identity yet  | "Restore with recovery phrase": finds the identity, ticks its devices to lock out (with the "Missing since" time), rotates, revokes them and adds this computer                                                                                                                   |
| `remove-master`    | a computer with the master key | on sign out: forgets this computer's copy of the master key; refused when it is the only copy                                                                                                                                                                                     |

The guardian steps (`choose-guardians`, `approve-recovery`, `recover-with-guardians`,
`cancel-pending`) are in "Guardians and recovery" below.

`restore` asks the executor whether this computer speaks for an identity twice: when the step starts,
and again once the devices to lock out are chosen, right before the rotation. A computer that joined
one while the choice was open gets "This computer already speaks for …", and nothing is signed.

`revoke` carries `rotate`: "Also rotate master key", ticked by default when the key log says the
device revoked may still hold the master key (`mayHoldMaster`, below). A revoke alone leaves that copy valid; with the choice the window takes the 12
words, publishes a `rotate` to master _n_+1 that names no key (the device to revoke is never sent
the new master key), then a separate `revoke` signed by _n_+1, so the revoked copy signs nothing
any more. The "Missing since" picker stays on the screen with the choice ticked, and its time goes
with that second event, as it does for a plain revoke.

**`rotated-not-revoked`.** The rotation is public once published; when the revoke after it fails
(the store refuses a `since` before the device's add or after now, or the executor does not answer),
the step does not say nothing changed. It shows "Device not revoked yet" (or "Devices not revoked
yet"): the master key was rotated, the devices are not revoked, and why (the store's refusal of the
time in words; any other refusal as a plain sentence, never the executor's raw error, which only the
log keeps). It names each device by the record's name (`names`, parallel to `keyIds`), by key id where
the record names none. The names are read before the rotation, which rewrites the record without the
devices it unlinks; `revoke-confirm` does the same with `name`. It is not
a last screen. "Revoke now" (`retry-revoke`, with a corrected `since` if the person changes it)
asks the 12 words again — the service keeps none between steps, and the words go to the call and are
wiped, never to a screen or the log; the first call's words are dropped before the wait for the
retry, so a long wait holds none — and publishes only the revoke (`finish_revoke`; for an
answered `confirm-revoke` request `requests::finish_answer`, which then deletes the request). It never
rotates again; if the log moved on, the client refuses and the step says so. A restore holds the
words in its flow, so its retry asks nothing (`RestoreFlow::revoke_locked_out`, which then enrols
this computer; until it succeeds `enrol` and `finish` refuse). "Close" leaves the rotation standing.

The pending revoke (`PendingRevoke`) lives only in the running step. Closing the window, or a
restart of the app, ends the retry and its `since`; nothing resumes it. The devices stay unlinked by
the rotation, which blocks new links but does not flag the links they already made. The manual way
is the Devices list: Revoke on the unlinked key, with "Also rotate master key" unticked.

The retry signs from the words and never stores a key, and when the first call fails after the
rotation, the client does not say whether this computer kept the new master key. So after a retry
that publishes, the service asks the vault: a key the rotation left staged is promoted, and when no
key at the rotation's index or later is kept, the step shows `master-not-kept` ("Enter recovery
phrase" rotates the master key once more) instead of `master-rotated`. For an answered request the
same check runs. A restore needs none: its `enrol` keeps the key and reports a failure as
`restore-not-linked`.

The 12 words are typed into twelve fields (a paste fills them from the field it lands in). A word
that is not in the list is refused by its position only ("Word 3 isn't a recovery phrase word"), never by
what was typed, and no suggestion is made; words of another identity, or no identity, are refused
without publishing anything. Once a step leaves the words screen the fields are emptied and no
later screen, log line or reply carries a word.

After a rotation the other devices that kept the master key hold a rotated-out one. Each `publicState`
compares the master index this computer keeps with the log's: a rotated-out key is forgotten and the
current one asked for from a holder (`send-master`, through `refresh_master`). While a master key
waits in the inbox it leaves both as they are, and the person accepts it. A log read behind never
makes it forget a current key. Nobody started that read, so it opens no key
(`DesktopVault::unprompted`) and the operating system asks the person nothing: a key it promotes has
no proof yet, and its holder mark stays owed (Marks above). The current
master key sealed to each holder goes on the same retry list as a link's push (`pending-pushes.json`).

**A device holds the master key by a proven holder fact only.** Its entry in the private record
carries the fact: whether it keeps the key, which index, and a counter, signed by its device key, and
for a kept key also by the master it names. The executor signs the device part for the custody
channel alone (`identity.signHolderFact`; a caller it does not admit gets none). The master part is
made once, when a step has that key open, and the vault keeps the proven fact; later writes copy it
and open nothing. The ad4m client writes one with a create, a taken or promoted key, a rotation's
keep and `remove-master`. When a link or a rename lists this computer, the service writes the kept
proof, or owes the mark where there is none. A new master key goes only to a device whose fact says
it kept one, and `remove-master` counts another copy only by such a fact: `holdsMaster` in an entry,
which any linked device can write, is what the Devices page shows and decides neither. `publicState`
reports `anotherCopy` by the same rule, and the confirm for unlinking this computer warns by it that
the copy here is the only one.

**Each kept master key carries its index.** The index can be read without an unlock and cannot be
changed separately from the key. A sealed item has it in its header, inside the AEAD's associated
data, so an item whose index was edited does not open. A keychain item has it as an attribute
(`coasys-master-index:<n>`) written in the same `SecItemAdd` as the key. An item kept before the
index was stored with the key answers `null`; it still unlocks, and the log decides whether it signs.
`publicState` reports `holdsMaster: { index }`.

That index is not worked out afterwards: a key saved without one (by an earlier development build)
is not rotated ("Also rotate master key" on a revoke included), restored over or removed here. Each
of those steps says so and changes nothing, and
"Remove from this computer" reports the key removed only when the vault no longer holds it. To go on,
delete the item by hand: `coasys.identity/<scid>` in the macOS keychain (service `org.coasys.app`) or
the Linux Secret Service, or `<scid>.bin` in the custody folder. A keychain that cannot give an item's
attributes without the person reads the same way.

**A rotation stages the new key before it publishes.** The new master key goes to a staged slot
beside the kept one (`coasys.identity.staged/<scid>`; `<scid>.staged.bin` in the folder), in the
same store and sealed the same way. Once the `rotate` is published, the staged key is promoted over
the kept one: a rename of the file, or a copy and a delete in the Secret Service. The macOS keychain
cannot rename over an item, so the kept item is first renamed `coasys.identity/<scid>.previous`, then
the staged one takes its name, and the previous one is deleted; a move that fails puts it back. A stop
between the first two leaves the kept slot empty until the next promote of the staged key, which
finishes the switch. With nothing in the kept slot, the staged key is renamed in the store that holds
it. If the publish is refused, the staged key is discarded — only the one
that rotation staged. Each stage carries the staging flow's token beside its index, authenticated the
same way: in a sealed item's header (`coasys-custody/3`), or after the index in the keychain comment
(`coasys-master-index:<n>;owner:<hex>`). A rotation's discard names its token and leaves a key
another app staged since. A stage replaces any staged key at its index or behind, whoever staged it;
one that comes late, over a key staged at a later index, writes nothing and the step asks to try
again. A key staged
before tokens were kept has none, and only a read whose log is past it discards it. A read that
forgets a rotated-out kept key (the log is past it and no key waits in the inbox) leaves the staged slot
alone, since a rotation's publish may be on its way. `remove-master` (the logout) writes the record
first (this computer keeps no master key), then acknowledges every master-key message waiting in its
inbox, so a later take cannot bring the removed key back, and only then forgets the kept
key. A write or an acknowledgement that is not answered stops it there, with the key still in the
vault: the remove screen says so and asks again (`remove-master` with `error`). It also discards a staged key at or behind the log's current master, which the next read would
otherwise promote or keep, bringing back the key just removed; a staged key ahead of the log is
another app's rotation in flight and stays for its owner. That rule is the identity client's
(`remove_master`); the service removes nothing after it.

**Every write of the slots, and each public read named here, is made under the custody folder's
lock** (`pending-incepts.lock`, an advisory lock every current build takes): store, stage, promote,
discard and forget, and the reads `master_index`, `staged_index`, `holds` (also `keeps_master`) and
`needs_passphrase_for`. Those reads on another
handle therefore wait out a write under way rather than seeing it half done (the keychain replaces an
item by delete, then add). The read of the key itself to unlock it takes no folder lock, so one made
between that delete and add can find nothing. The vault's own steps, which already hold the lock, read
through lock-free helpers; the lock is never taken twice.

**Where the Secret Service keeps an item is noted beside the files** (`<scid>.platform`,
`<scid>.staged.platform`), so that while the service cannot be reached an item it may hold is refused
rather than taken for absent. The note is written, and synced to disk with its folder, before the
service is asked to keep the item (a note that cannot be synced sends nothing), and
removed only once the service says the item is not there, under a lock of its own (`platform.lock`):
a stop, a power loss or a lost reply can leave a note with no item, never an item with no note.

**A key prepared for one store is written only to that kind of store.** The Argon2id seal is slow, so
the key is made ready — sealed, or kept as it is for a store that unlocks itself — before the lock is
taken. Under the lock the vault asks again where the key would land; if that changed (the keychain
became unreachable, or another build kept this identity in a file meanwhile), it prepares the key
again for where it lands now, or refuses when there is no passphrase to seal it with. As defence in
depth, a store that keeps only sealed items (the file, the Secret Service) refuses an unsealed one
outright, so the raw master never reaches a file.

**The custody epoch** (the ad4m client's `custody_epoch`) changes with every change of the kept key. It
is kept in `custody-epochs.json` as a random 32-bit incarnation drawn when the identity's entry is
made, and a checked count (it errors rather than wraps), so within one incarnation it never repeats.
Entries are never dropped, so a forget leaves its count behind. An identity's entry is made with its
first stage or its first change of the kept key, whichever comes first, so a second identity restored
into a folder that already counts another's is an ordinary first entry, and so is each identity a
build before epochs kept here. `custody-metadata.json` records which notes the folder has made and,
per note, each identity it has made an entry for; it is written after the note it records, both
durably, so a stop between the two leaves an entry that is there and not yet listed, read as it is
(and listed with its next change), never a listed identity with no entry. A note it lists that
has gone (`custody-epochs.json`, `record-seen.json`), or an entry gone for an identity it lists, is an
**error**, never a fresh start, because a counter that started again could match a removal that read
the old value and delete custody installed since; an identity it does not list simply has no entry
yet. `DesktopVault::recover_custody_epoch` is the explicit recovery: it makes a new entry in a fresh
incarnation, so a value read before the loss matches again only if the new incarnation happens to
equal the old one — a 1 in 2³² chance per recovery, improbable but not impossible, and the chance
adds up over many recoveries of one identity. The same holds when the epochs file and its note are
lost together: the folder then looks as if it never counted, and the next entry is a fresh
incarnation. Neither is rollback protection against a whole custody folder restored or deleted.

The person reaches that recovery with their 12 words: through **"Rotate master key"** on a
computer linked to the identity, and through **"Restore with recovery phrase"** on one not linked
yet (where "Rotate master key" is refused) — before the restore's rotation stages, and again before each
"Try again" at linking after it. When the identity's epoch is lost, the step first checks that the
typed words make the log's current master (the check the client's `rotate` makes before it
publishes), then recovers the epoch, then goes on. Words that are not the identity's recover
nothing, and another identity's lost epoch stays lost. Any step that stops on a lost epoch says what
happened and names both steps. Forgetting a record's high-water mark (`record_seen_reset`) is likewise explicit, and
leaves a mark that it was reset rather than lost; it is also how a lost `record-seen.json` (or one
identity's mark in it) is repaired, one identity at a time: another identity's mark that went with
the file stays an error until it is reset too.

A `record-seen.json` of another layout (one written by an earlier development build) fails the same
way, never as a reset, and `record_seen_reset` cannot repair it: it reads the whole file first, and
nothing in the app calls it. Repair it by hand with both apps closed. The file is a JSON array with
one entry per identity: replace only the entry that does not read with
`{"scid":"<scid>","seen":null}`, and keep the others. Every identity that
`custody-metadata.json` lists under `entries` → `record-seen.json` must keep an entry. The next record
served for a replaced identity is accepted as the first. Deleting the file instead makes every listed
identity an error.

The epoch is bumped, durably, **before** the key is written, under the same lock. A write that then
fails may still have bumped it, so the epoch can change when the kept key did not. The client's
contract says the epoch changes "never otherwise"; this is a deliberate reading of it: a spurious
change costs a removal one more read (it answers `Kept`), while an epoch written after the key could
let a crash between the two leave a newer key under an old epoch, which a stale removal would delete.

Promoting can fail after the publish, for example when the keychain refuses the update or the unlock
is cancelled. The key **was** rotated all the same. The window says so ("New master key not saved",
`master-not-kept`), and "Enter recovery phrase" rotates once more and keeps that
key. The note of that second rotation replaces what the first left undone of its hand-over (apps not
reached, device list not updated); a warning that an answered request was not removed and may still
show in Requests stays. A staged key left by a failed promote is promoted the next time `publicState` reads the key log
and finds its index current. Every app on the computer shares this folder, so a read may meet a
rotation in flight: a staged index ahead of the log is left alone until its publish lands, and only
a staged index behind the log is discarded. Promotion is tied to the master index, which the words
make deterministic. The staged key is not checked against the log's commitment, and reading a
sealed item's index while locked does not check its tag: that guards against a split write, not
against tampering.

Restore works the same way: the rotation is published first, then the lock-out is a `revoke` of the
ticked devices from the `since` the person picked (the same "Missing since" wording as the revoke
screen; empty is now). A failed revoke is `rotated-not-revoked` above. When "Revoke now" itself fails
for another reason (the log cannot be read or has moved), the step still says the master key was
rotated, and to restore with the phrase again to revoke the devices. A computer not linked yet that
already keeps a sealed key of this identity asks for that key's passphrase, once the words have named
the identity, even where a new key would go to a store that asks for none. If adding this computer fails after
that, the window says the identity is restored but this computer is not linked yet
(`restore-not-linked`), and "Try again" adds it from the same flow. No screen after a publish says
"Nothing changed". Neither screen is a step's last: closing the window cancels what is waiting, and
the rotation stands.

On the match screen of a link the person names the new device, names this computer too when the
private record does not list it yet, and — for a device that may keep it (a desktop app, not a
server) — chooses "Send it the master key". The `add` is published first; the device's
entry in the private record and, if chosen, the master key sealed to the device's inbox follow it.
What did not happen yet is said on the last screen (`Linked.note`):

- **The master key** a device was given waits in `<custody dir>/pending-pushes.json` until the store
  answers its put: it took it, or refused it for good (any refusal but a 5xx or 429). A failure
  before the put keeps it. The list is retried when a step the person started unlocks this computer's
  master key (a link, an answer, an unlink, a revoke, a rotation or a restore), and by `retry-send`,
  which does only that. `publicState` says `unsent` while the list holds one.
- **The private record** (names, kinds, who keeps the master key) is written after each link,
  revoke, rename and answer; the client merges a write that raced another device's. A write that
  fails is said on the last screen and not retried: the device shows by its key id until it is
  named, and `rename` writes its whole entry when the record lacks one (this computer's own holder
  fact is owed instead, see Marks above). A write the store's answer
  does not prove is said as "Saved, but this device could not confirm it. Try again."

On the device, a master key waiting in its inbox stays there (`masterWaiting`) until the person takes
it with `take-master`. Where the store unlocks itself (the macOS keychain) it asks for nothing more:
the key is then behind the OS unlock like any other, and the device marks itself a holder in the
private record (a mark that fails is owed, see Marks above). An error from the identity service
reaches a screen only as a sentence (`ad4m-identity-steps` `rpc_sentence`); the raw code and
message go to the log. A refusal of the identity itself (publish refused for good) is said by
`refusal_sentence`, which points at Discard and never says to try again. A create retried after
its publish failed finishes the kept incept; its screen carries the "device list wasn't saved"
note while the custody receipt is still owed. A sealed store (a passphrase file, the
Linux Secret Service) asks for the passphrase, or for a new one when this computer keeps no master
key yet.

A take keeps the key, writes the record, and only then acknowledges the inbox message. A record
write that fails leaves the message, so `masterWaiting` stays and a later take writes the record, or
finds it written by the owed mark (above), and acknowledges (`MasterTaken.note` says the device list
does not show it yet). A write refused because the record's recovery key waits for the new master's
attestation is made by the master just taken, and the message is then acknowledged (the identity
client's `complete_taken`; `refresh_master` does both itself). An acknowledgement that
fails is logged, and the next take only acknowledges.

`publicState` carries what the Devices page draws: `devices` (the private record's names, kinds and
`holdsMaster`: `true`, `false` or `"offered"`), `requests` (what other devices asked, never their
signed parts), `masterWaiting`, `recordOwed` (the mark or the device list is still owed, apart from `masterWaiting`; both are defined in `mental-models/agents/identity/person-identity/README.md`), `pending`, `unsent`, `masterLeft`, `blocked` (the store is untrusted or out of date: `identity.status.store.outdated`, said as "The identity service is out of date": while it is set, no step that publishes to or writes the store starts, and the state read skips its automatic refresh of keys and record; its reads and the forgetting of a key kept for an identity this computer no longer speaks for (`forget_unlinked`) still run. `remove-master` does not: its safe removal acknowledges a master key waiting in the inbox and may write the record, so it is refused whole with the same sentence, the kept key staying. One check, `store_block` (which also says `NO_STORE`), is applied by `trusted_store` (create, link, scan, show-code, answer, revoke, unlink, rotate, restore), by `holder_of` (so also retry-send and rename), and by the take-master, ask-master and remove-master steps) and `encMismatch` (the log lists another enc key for this computer
than the one kept here: a master key sent to it cannot be opened, and `take-master` and `ask-master`
say to revoke this computer and link it again). Saying no to a request is closing the window: the
request waits until it expires.

What a card or a confirmation says about a device comes from the key log, never from the private
record, which any linked device can write. A request card names who asks by its key id and the
fingerprint of its signing key; a `confirm-revoke` card names each key it would revoke the same way
(`targets`), with the record's name only beside it ("listed as “…”"), and refuses a key the
log does not list. Whether a device **may still hold a valid master key** — on that card and on the
`revoke` step's confirmation (`mayHoldMaster`) — is the log's too: it made the identity, or the
claim it joined with said `canKeepMaster`. A record saying `holdsMaster: false` does not hide that,
and a revoke does not change the master key, so the person is told to rotate it. Nor does an
unlink: the status lists every revoked or unlinked key that may still hold it (`endedHolders`, from
`keylog::ended_holders`), and the device list warns on those rows. A key counts only when the log let
it keep the master key and its first end (its unlink or its revoke, whichever came first) is after
the last rotation: a rotation rotated out what a device that ended before it could hold. "Revoke and
rotate master key" and a restore's lock-out rotate at seq _r_, unlinking the devices they revoke
(the new key goes to none of them), then revoke them at _r_+1. Their first end is the rotation, so
they are not listed. The device list (`deviceRows`) follows the same rule. A `confirm-revoke`
request that also asks to rotate the master key goes on, after the yes, to the 12 words, and the
answer is the same: a `rotate` that unlinks the targets, then a `revoke` of them signed by the new
master key.

## Cloud devices and hosts

A host is an executor that takes tenants. The `add-cloud-device` step adds one as a device of the
identity, and the same identity then signs in to it as a tenant. The step is
`{ kind: 'add-cloud-device', host: { kind: 'coasys' } }` for Coasys cloud, or
`{ kind: 'add-cloud-device', host: { kind: 'address', url } }` for a host the person types. The
identity window shows four screens for it: the invite (`cloud-invite`), the wait while the host sets
up (`cloud-joining`), the match code the holder confirms (`cloud-match`) and the end (`cloud-added`). The first three carry
`address`, the URL the person opened, and the window shows it next to the host's own name. The
service keeps the `joinHandle` of a join that did not end, per person and host, and a retry sends it,
so the host replaces its own pending record.
The master key stays on the person's own devices: the host gets a device key only.

`host.info`, `host.join` and `host.joinStatus` go to the host with no credential, because each
carries its own proof (`src/cloud.rs`). The service reads an invite from a link or from its code
alone, words every refusal of `host.join` for the person, and follows the join until the host serves
them (`ACTIVATION_WAIT`, one deadline for the calls and the pauses; the connection has its own,
`CONNECT_WAIT`, and a cancel ends either wait, as it ends the first `host.joinStatus` look). A host that kept the person's data serves them as
`host.join` returns, so the step ends there with no code to confirm. The invite's secret goes over
the socket, so `host_url` refuses a plain `http` or `ws` address unless it is this computer's. If
the confirm's record write fails, `cloud-added` carries a `note`; the add stands, and a cancel while the host sets up after the confirm ends on `cloud-added` too, with the `note` and `active: false`: the pending step and the `cancel` request both get that screen, so a host that closes the window on `cancel`'s reply still shows the note. **The host's sign-up policy alone decides who joins**: the service asks for
an invite only where `host.info` says `by_invite`, and checks no email. A host that is closed or not
a host is refused before the person unlocks anything. `host.info` takes no identity; a full host
refuses at `host.join`.

**Coasys cloud's address is one value.** `DEFAULT_CLOUD_URL` in `src/cloud.rs` is
`https://cloud.coasys.app`, and `coasys_url()` is the only place it is read. `WE_COASYS_CLOUD_URL`
replaces it (a staging host, or one on this computer); a value that is not an address is an error,
not a fall back to the default. The service passes the address to the app as `cloudUrl` in its public
state, so the app holds no copy.

**The tenant session is the app's, not the service's.** The app signs in to a host with its own
executor's `agent.signSessionStatement` under `coasys:session`. The token stays in the page's memory
and never reaches a store or storage. Usage, leaving, export and import all go through that one
session. A host that holds a tenant answers every call except reading, exporting, usage, leaving and
`host.join` (which promotes a held tenant) with `not-admitted`, and the app then shows the held state. The host side is in
`mental-models/agents/executor/tenants.md`.

## Known limits

- **A device's key is linkable to its identity.** The executor's `identity.keyOwner` answers which
  identity a public key belongs to, and the identity store's public-key index answers the same to
  anyone who asks it. A device key used elsewhere can be traced back to the person's identity; no
  unlinkability between a person's devices, or between a device and its identity, is claimed.
- **Restore's default lock-out ticks are a hint.** Which devices `restore` ticks to lock out by
  default comes from the private record's `kind` for each device (`locked_out_by_default` in the
  identity client: an app, or a device the record does not name, is ticked; a server, a community
  host, Coasys cloud or a bot is not), and any linked device can write the private record, so a
  device that calls itself a server starts unticked. The person sees every device and decides; the
  default is not proof of what a device is.
- **Removing the master key is logical removal, not secure erasure.** `remove-master` deletes the
  item, and a staged one at or behind the log, from the keychain or the Secret Service, or unlinks the encrypted files. The bytes may stay on
  the disk, in the store's database or in a backup until overwritten. They are encrypted (sealed
  under the passphrase, or under the keychain's own protection), so what remains is as strong as
  that protection, not gone.
- **Copies of what the person types** outside this process are not wiped (above, under the sidecar).

## Unlinking this computer

The app unlinks its own computer through the executor (`identity.unlinkSelf`), with no master key
and no identity window. An unlinked computer keeps nothing that can act as the person, so the app
asks custody to delete the master key kept here, with `forgetUnlinked`, twice:

1. **Before the unlink**, while the executor still speaks for the identity: custody notes the
   identity and this computer's device key in `<custody dir>/leaving-keys.json` (no secret).
   Afterwards the executor has re-keyed and nothing says which key left. Where this fails, the app
   unlinks nothing.
2. **After it**: for each noted key whose identity the executor no longer speaks for, custody reads
   that identity's key log, and only if the log shows the key unlinked or revoked deletes the
   identity's master key, a key a rotation staged beside it, this computer's custody enc key, its
   retry-list entries and then the note.

A delete that fails, or an unlink whose publish was not seen yet, leaves the note. `publicState`
then says `masterLeft` once the log shows the key ended, and Settings offers "Delete master key",
which is the same call. No unlock is asked: deleting reads nothing. `forgetUnlinked` is refused while
a step is open.

The note covers the master key kept when it was written. The folder is shared, so another account on
the computer can link the same identity and keep its master key before a failed delete is tried
again. Every write of a master key is given a random id first (`master-stored.json`, public), the
note records the one current then, and a delete that finds another leaves the master key and its
retry-list entries, deletes the old device key's enc key and drops the note. Writing a master key
and deleting a left one both hold `masters.lock`, across processes.

Unlinking the computer that holds the only copy of the master key deletes that copy; the confirm
says so first. A device that was only sent the key, and has not accepted it, holds no copy.

## Testing

```sh
cargo test -p ad4m-custody       # vault, sealing, screens, the sidecar, the executor boundary
```

The word steps (replace, restore, revoke with the replace, remove on sign out, the stale-master
refresh) are tested against a canned executor in `service.rs`: each test also checks that no word
of the phrase, and nothing typed, reaches a screen or a published event.

It is a member of the ad4m workspace and depends on the ad4m crates by path. `tests/boundary.rs`
fails if its code, its manifest or its dependency graph (`cargo tree`) names the executor.

The tests that read the Tauri app's own files (its capabilities, its manifest template, its
`tauri.conf.json`) live with the app, not here.

The end-to-end test runs the three flows against a real identity-store and real executors, and a
desktop executor (`--custody-channel`, the custody credential on stdin, no `--operator`) whose first
link records its operator, after which another identity's offer is refused `first-link`; see the
header of `tests/live.rs` for what it needs. The executor is `AD4M_EXECUTOR`, else this
workspace's `target/debug/ad4m-executor`; the identity-store binary and the `tests/js` language
directories come from this repository (`AD4M_REPO`, default the workspace root):

```sh
cargo build -p ad4m -p identity-store
CUSTODY_LIVE=1 cargo test -p ad4m-custody --features cheap-kdf --test live -- --nocapture
```

The Secret Service tests (`tests/secret_service*.rs`) skip unless `CUSTODY_SECRET_SERVICE=1` and a
D-Bus session with an unlocked keyring.
