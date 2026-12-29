# p-diff-sync: why two executors stall, and the change that removes it

Status: built (proposal items 1 and the first option of 2; the bounded pull walk, options A and D, at the end). The test
`stall_tests::non_scribe_with_moved_head_receives_the_remote_link` in
`bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/link_adapter/pull.rs`
passes, and two sweettests with two conductors that commit without pause
(`test_convergence`, both roles) fail on the old zome and pass now.

What was built:
- `election.ts`: the election key is `get_online_status().did` of the agent's own cell (fallback
  `myDid`), also used as `my_did` of `commit` and `sync`.
- `LocalHashReference.pending`: a non-scribe's non-fast-forward pull applies the new diffs once,
  keeps its head and records the revision. `commit` takes the head and the valid pending
  revisions as parents. The scribe's merge, `render` and the broadcast fast-forward count them.
- Limits: a pending revision reaches the graph only at the next commit or scribe merge; the
  changed integrity code gives a new DNA hash; on a multi-user host the DID of the status can
  change between members, so peers can hold two keys for one agent for up to 30 s.

## What happens

Only the scribe (lowest DID among the online peers and itself) may merge two diverged
revisions (`pull.rs`, `pull`). Any other agent can only fast-forward: it follows a revision
only while its own head is an ancestor of it.

The stall needs two facts:

1. A host that commits all the time (a multi-user executor with active members) moves its head
   every few hundred ms. The scribe merges the host's head `X` with its own `R` into `M`. By the
   time the host pulls `M` (the next 3 s sync tick), the host's head is `X'`, a child of `X`.
   `X'` is not an ancestor of `M`, so the host applies nothing and keeps `X'`. Every tick
   repeats this, so the host never receives a link from the scribe while its members write
   (late mode). When the members stop, the head holds still for one tick and the pull
   fast-forwards (all links arrive at once).
2. The two ends do not agree who is the scribe, so there can be no scribe at all (never mode).
   The language elects with `myDid`, the DID of the executor's main agent (`agentDid()`,
   `rust-executor/src/languages/mod.rs`, `AgentContext::main_agent()`). A peer sees the host
   under two other names: the `broadcast_author` of a signal is `myDid`, but
   `get_online_agents` asks `get_online_status`, which returns the first DID link of the
   host's Holochain agent (`telepresence/status.rs`, `get_my_did`). On a multi-user host this
   is probably the DID of the first member (the runs fit it, no log shows it), because `ensureDidLink` links `myDid` only when no member
   is registered. With remote DID `r`, host main DID `m`, host first-member DID `o`:
   - host elects itself when `m < r`; the remote elects itself when `r < min(m, o)`.
   - `m < r`: the host is scribe: ok.
   - `r < m`, `r < o`: the remote is scribe, the host is not: late.
   - `o < r < m`: nobody is scribe: never.

## Evidence

Nine runs of the 28 Dec partition sweep with the DIDs of both sides (`dids.remote`,
`dids.hostOwner` = `o` in the run JSON; `m` = the first `Published agent did:key:` line of
`run.log`, the host's main agent):

| Run | Outcome | r < m | r < o |
|---|---|---|---|
| scribe-4, old-c, old-e | ok | no, no, no | no, no, yes |
| scribe-3, scribe-6 | late | yes, yes | yes, yes |
| scribe-1, 2, 5, old-d | never | yes, yes, yes, yes | no, no, no, no |

Ok is exactly `m < r`; late and never split exactly on `r < o`. The earlier note
compared `r` with `o` only, which cannot tell never from ok.

## Proposal

1. One identity per agent for the election. The language uses the DID that peers see
   (`get_online_status().did`, fallback `myDid`) as its own election key and as `my_did` in
   `commit` and `sync` (the signal's `broadcast_author`), so every peer holds one key per
   agent and both ends compute the same lowest key. Alone this turns never into late.
2. A non-scribe must be able to follow a merge while it commits. Options, smallest first:
   - The non-scribe's next commit takes the unmerged revision it pulled as a second parent.
     The scribe then fast-forwards to it. No merge-only entry is made by the non-scribe, so
     two agents cannot merge the same pair against each other.
   - A non-scribe merges when `theirs` descends from an ancestor of its head and is itself a
     merge (a catch-up merge). Needs a convergence test with two conductors: both agents
     commit without pause for 30 s, then both heads equal.
   Either one needs sweettests with two conductors that commit without pause; the unit test
   above only pins the pull decision.

## Limits

`m` is the first `Published agent` line, not a logged `myDid`. The match is nine of nine,
but no log line names the host language's `myDid` or its election set. Log `myDid`,
`allPeers` and `isScribe` in `gossip` for one run of each outcome to confirm.

## Delay growth under load: the pull walks the whole history

Question: why does the delay of links between two executors grow with the time a space has
been busy?

Cause. `pull` calls `gap`, which calls `Workspace::build_diffs`. That walk looks for one
common ancestor of `theirs` and our head, and then for one more for every merge parent it left
unexplored (`unexplored_side_branches`), each against the last one found. While both agents
commit without pause, the two histories are rungs of a ladder: every merge and every commit
that follows a pending revision links the two sides, and no entry exists that all later
entries pass through. The walk then runs to the first entry. A pull of the 2 to 30 entries
that are new loads every entry since the start (`loaded` = `sorted` = `seen` below), and every
entry costs one `get` of about 1 ms (the `get` is a local read: the DHT is full-arc). So the
cost of a pull grows with the time both agents have committed, and the 3 s sync tick starts
the next pull later (`syncMutex`), which delays every link.

Evidence (all from this worktree, 2 conductors, host writes 5 links per 500 ms, remote one
link per 2 s, 3 s tick; logs in `sweep-out-2026-12-29-growth/`):

| Time (s) | Entries loaded by the pull | Walk time (ms) |
|---|---|---|
| 3 | 30 to 33 | 4 to 10 |
| 30 | 284 | 229 to 275 |
| 60 | 541 to 565 | 383 to 616 |
| 100 | 846 to 853 | 1003 |

- The entries loaded grow by about 28 per tick, the number of links written in a tick. The
  pull itself returns 1 to 3 links (host) or 25 to 30 links (remote).
- One pull runs 14 common-ancestor searches at 47 s (`cas` in `run4.short`) and 21 at 64 s, one
  for each merge parent the walk left open.
- The cost drops when a merge makes a single entry that all later entries pass through
  (a sawtooth: 718 ms at 72.7 s to 56 ms at 76.5 s in `run1.log`).- A unit test with a mock graph (`walk_tests::test_ladder_pull_loads_a_bounded_number_of_entries`) pulls 2 new entries:
  on the old walk 215 `get` calls at 50 rounds, 1812 at 400.
- Scale check (arithmetic, not measured): 10 rounds/s for 300 s is about 3000 entries, at 1.2 ms
  about 3.6 s per pull; the instrumented bundle showed 5 s.

Why it is not a local fix. `unseen = ancestors(theirs) \ ancestors(ours)` is exact only when
the walk knows an order of the entries (a generation number). The entries have none:
`diffs_since_snapshot` sums the parents. A bounded walk without an order can wrongly count an
entry we hold as new, and then the executor receives a link twice.

Options:

| Option | Effect | Cost |
|---|---|---|
| A. A `generation` field in `PerspectiveDiffEntryReference` (1 + the highest parent generation). The walk takes the highest generation first and stops when all open entries are held by both. | Exact. A pull visits about the new entries. | Integrity change: a new DNA hash, so a new network. Old entries have no generation: a migration or a fallback to the full walk below the first entry that has one. |
| B. Order by the action timestamp of the record (needs `Retriever::get` to return it), as git did before generation numbers, with a slop of some entries. | No DNA change. | Not exact under clock skew between agents: a skew larger than the slop gives a link twice or a missed link. Validation does not enforce the order. |
| C. A local private index of seen revisions (hash, generation), filled by each pull. | Exact for entries the agent saw. | A new private entry type: a DNA change too. Grows with the history. |
| D. Keep the walk, remove its constant cost: load each entry once per call (2.3 `get` per entry now, 1812 for 801 entries), drop the `Vec::contains` and the `clone` of both searches in each step, drop the `println!` in the walk. | About 2x faster. | The growth stays. |
| E. Merge more often so that a cut entry exists (the scribe waits for a quiet moment). | Resets the walk now and then. | Needs a pause in the writes; with 20 writers there is none. |

Proposal: A, with D in the same walk.

Built (29 Dec): A and D.
- `PerspectiveDiffEntryReference.generation` is required (no serde default): the integrity
  change of the pending revisions already gives a new DNA hash and a new network, so no entry
  without a generation exists. `commit`, `merge` and the snapshot reference set it; the
  integrity `validate` checks `generation == 1 + max(parent generations)` from the parent
  records it already loads with `must_get_valid_record` (no extra get).
- `link_adapter/walk.rs` (`History::gap`) replaces `Workspace::build_diffs` and the code only
  it used (`topo_sort`, the common-ancestor searches, `NoCommonAncestorFound`). It paints
  `ancestors(theirs)` and `ancestors(ours)` from a max-heap on the generation and stops when
  no entry that only `theirs` reaches is left in the queue. One `History` per `pull` loads each
  entry once for the head and for every pending revision. A generation that does not increase
  is an error.
- The unseen entries come oldest generation first (ties by hash), no longer in the Kahn order
  of the old walk. The sets are the same.

Before and after:

| Measure | Before | After |
|---|---|---|
| Ladder test, `get` calls for a pull of 2 new entries | 215 at 50 rounds, 1812 at 400 | 9 at 30, 50 and 400 rounds |
| `test_pull_cost_does_not_grow_with_time`, 120 s, mean pull ms by 30 s window | 4 to 10 (3 s), 229 to 275 (30 s), 383 to 616 (60 s), 1003 (100 s) | 13 to 14, 17 to 21, 17 to 22, 20 to 24 (3 runs) |

The test stays on (not ignored): it takes about 127 s. `render`, `squashed_diff` and
`collect_only_from_latest` walk one source down to the snapshots, not two sides; `render` is
called by the language's `render()` only, not on the 3 s tick, and the walk is bounded by the
snapshot interval. They are not the same mechanism, so they stay.

Limits. The reproduction has two agents, not 21 (20 writers and a remote). The full harness
was not run: the sweettest shows the cause, and the scale check matches the reported 5 s.

## Status lookup cost

Evidence (two-executor run, 200 members, 600 s load): the language isolate was 80 to 100 %
busy from minute 3 to 4. In minute 9 the `sync` language call took 11 to 13 s, of which
`get_online_status` (4.3 s host, 2.9 s remote) and `get_online_agents` (2.9 s and 4.6 s, each
active agent answers `get_online_status` by remote call) made 10 to 11.5 s, while the zome calls
`sync` and `pull` stayed under 0.6 s.

Cause (verified). `get_online_status` found the status with `newest_private_record(6)`, a window
back from the chain head that doubles until it holds a status record. The status is set rarely
and every commit appends actions, so the window grows to cover all actions since the last
`set_online_status`. Holochain does not help: `SourceChain::query` pushes only the action type
and the sequence range into SQL, not the entry type (holochain_state `source_chain.rs`,
`query`), so a plain `query` filtered by entry type would load the whole chain.

Options. (a) A query filtered by entry type: no gain, see above. (b) A pointer to the newest
status in the head entry `LocalHashReference`, which every commit and pull already rewrites and
reads in O(1): chosen. (c) Rewriting the status on read: a write in a getter, rejected.

Change. `LocalHashReference` gets `status: Option<ActionHash>` (`serde(default)`, so the
integrity zome changes and with it the DNA hash, as the rest of this stack does).
`set_online_status` writes the status and a copy of the head with `status` set; the head write
(`update_current_revision_with_pending`) carries the field forward, or finds the status by one
scan when no head exists yet (a short chain). `get_online_status` reads the head, then the one
record. `get_my_did` is unchanged: it is one `get_links` on the agent key, O(DidLinks of this
agent), about one per member on a multi-user host, and local.

Language: `refreshKey()` ran in `acquireRevision` and in `gossip`, so twice per `sync()`. It now
runs once (in `acquireRevision`), through `refreshedKey` in `election.ts`, which keeps the last
key on error and has unit tests.

Before and after, `test_get_online_status_cost_does_not_grow_with_commits` (best of 5 calls,
status set once, one link per commit):

| Commits since the status was set | Before | After |
|---|---|---|
| 0 | 1.9 ms | 1.9 ms |
| 200 | 5.5 ms | 2.8 ms |
| 1000 | 25.5 ms | 3.1 ms |
| 2000 | 75.9 ms | 4.1 ms |

Limits. The numbers are one commit per link on one conductor, not the 200-member load; the
real chain gains more actions per commit, so the before cost there was larger. The language-side
change is covered for the key logic only; that `sync()` calls it once is not tested without a
conductor.

## Snapshot cost

Evidence (two-executor run, 200 members, 600 s load, about 120k links at the end): from minute
5 to 9 the language isolate was 71 to 99 % busy, mostly in the zome call `commit`. About 75 % of
the commit time was in calls of 5 s or more (about 10 per executor over those minutes, 48 to 57 %
of the isolate); they grew from about 6 s at 210 s into the load to 29 s at 577 s, and a commit of
one link took 29 s. Of 14 long remote commits, 13 overlapped a long host commit.

Cause (verified). Every `SNAPSHOT_INTERVAL` (100) entries since the last snapshot, `commit` calls
`generate_snapshot`. The snapshot was cumulative: it loaded the chunks of the previous snapshot (every
link), added the new diffs, wrote all additions and removals again as chunk entries, and wrote
`included_diffs`, every diff hash of the history. A snapshot cost O(all links + all diffs ever),
and merges bring the next one sooner (`diffs_since_snapshot` adds the parents' counts). The test
`test_snapshot_writes_only_what_is_new` (100 commits of 100 links, then 100 commits of one link)
failed before the change: the second snapshot wrote 10,100 links for the 100 new ones. The long
commits of the run are this write; the cost grows with the perspective, matching 6 s to 29 s.

Options.

- A larger interval: fewer snapshots, each as costly, and a longer walk for `render`. Rejected: the
  cost per snapshot still grows with the perspective.
- Compaction every k snapshots: bounds the chain, but every k-th snapshot is a cumulative write
  again, so the stall comes back at k times the interval.
- A snapshot that holds what is new and names the snapshots it builds on (chosen). Its write cost
  follows the entries since them. No hash list is needed: the walk of `walk.rs` (generation
  order) tells which entries a snapshot holds, because everything below a snapshot is held.

Choice. `Snapshot` is `{ diff_chunks, previous }`: the links of the entries that no snapshot
below holds, and the revisions that carry those snapshots (`included_diffs` is gone, so is the
old walk of `generate_snapshot`). `generate_snapshot` runs `History::since_bases` from the new
revision: it takes entries newest generation first, treats a revision that carries a visible
snapshot as a base (its ancestors count as held, so the walk ends there), and stops when no
entry only the new revision reaches is left; its cost follows the new entries. `render` and the
first pull (`collect_only_from_latest`) take the chunks of each snapshot they meet and continue
with its `previous`: their cost is O(links + entries + snapshots), as before plus one read per
snapshot (one per 100 entries). A snapshot link that has not reached this agent yet makes the
revision an ordinary entry, and the walk goes on below it to older snapshots: the result stays
correct, and costs the entries between. `render` and pull results do not change (all sweettests,
including render, convergence and growth, and the zome tests pass).

Before and after, `test_snapshot_writes_only_what_is_new` (links in the chunks of each snapshot):

| Snapshot | Before | After |
|---|---|---|
| first (100 commits of 100 links) | 10,000 | 10,000 |
| second (100 commits of one link) | 10,100 | 100 |

Limits. Numbers are from one conductor, counting the links a snapshot writes, not the 200-member
run, where the write was 120k links and the commit 29 s; not re-measured there. A long perspective
has one snapshot per 100 entries, and `render` reads each. No compaction exists; if that count
grows too large, compaction can fold `previous` snapshots into one without changing the form.

## Fallback sync cost

Evidence (two-executor run, 200 members with 40 active): every 300 s the executor's fallback sync
(`ensure_public_links_are_shared`) checked that the link language held each local shared link.
p-diff-sync has no `perspectiveSyncMissing`, so the pass called `render()`, the whole perspective,
in the language's one JS isolate: about 50 to 65 us per link, 7 to 11 s at 150k to 220k links,
18 to 33 s at 275k to 395k. Every sync and commit waited behind it (queue waits up to 31 s), and at
about 120k links one `render()` hit the isolate's 1 GiB heap and the language stopped.

Cause. The fallback exists to catch the local shared links a commit missed. A link this
executor's agents wrote went through this executor's own cell, so the room holds it if and only if
that cell's source chain holds a diff entry with it. Asking the room about every link of the
neighbourhood answers a question the fallback does not have.

Choice.

Second evidence (two-executor load test, 600 s: a multi-user host executor with 200 members, 40
active, and one remote executor). With the zome `missing` alone, the median sync delay went from
5.5 s to 22.4 s when the host's second pass started. That pass asked 17,000 links in 34 calls of
`MISSING_BATCH` (500). Each call took 8.8 to 9.6 s, against 444 ms in the first pass (375 commits
on the chain; 9,264 ms at 1,156 commits). Each call reads the chain back from the head to the
batch's oldest timestamp less 5 minutes (`own_diff_entries_since`, `chain_cutoff`), and the pass
asks from 120 s before the last pass started, so every call read the same window again. The calls
filled 91 to 108 % of the host isolate's minutes 7 to 10, and the host's commits dropped to 0. A
control run with a bundle without `missing` (the render path) stayed flat (5.3 s). An executor
whose first pass asked about every local write asked 94,021 links in 189 calls, and that pass never
finished.

So the cost of the zome `missing` follows the chain, and a pass repeats it for each batch. The
language already knows what it committed.

Choice.

- p-diff-sync implements `perspectiveSyncMissing(links)` from the links it committed itself. Each
  successful `perspectiveCommit` records the key of each addition (author, timestamp, source,
  predicate, target) with the time of the commit, only after the zome commit returned. The coverage
  starts at the later of the language's start and `COMMITTED_HORIZON_MS` (1 hour) before now. The
  language drops the keys committed before that start. A link stamped at or after the coverage start
  was committed at or after it, so the record decides: a recorded key is held, any other is
  missing. No zome call runs. A link stamped before the coverage start, or with a timestamp that
  does not parse, goes to the zome extern `missing(links)`, in one call for the batch. That path
  serves links written before an isolate restart or more than one hour ago. The zome reads the
  cell's own `PerspectiveDiffEntryReference` entries (a chunked commit writes its chunks as entries
  of the same chain, each with its part inline) back from the chain head, in windows of sequence
  numbers that double until one holds an entry older than the oldest asked timestamp (less 5
  minutes), and returns the asked links no entry holds. A link removed later still counts as held
  (the question is whether it was committed); entries of other agents are not on this chain, so
  links they carry are never reported as held, and are never asked. The answer is null when that
  zome call fails or answers something else.
- The executor asks (batches of `MISSING_BATCH`) only about the Shared links its own agents
  wrote (the author is an owner of the perspective, `event_recipients`) with a timestamp from 120 s
  before the start of the last successful pass (the watermark). The watermark starts at the
  creation of the `PerspectiveInstance`, not empty. The pending-diffs table holds the unsent
  additions written before, and the queue sends them, so the first pass need not ask about them. The
  watermark is in memory. An import, which adds links with older timestamps, clears it, and the
  next pass asks about every local link. A language without the capability still compares the whole
  `render()`.

Cost. A pass asks about the local writes since the previous pass, so its ask is bounded by the
write rate times 300 s plus the overlap. The language answers from memory, so a pass costs no zome
call for links written in the last hour after the language started. With no writes since the last
pass it asks only about the links of the overlap, and `render()` is not called.

Limits. A link written before the watermark whose commit was then lost without queueing is not
asked again until a restart or an import. A link written before the instance started, and still
unsent, is in the pending-diffs table, and the queue sends it. The record lives in the language's
isolate, so an isolate restart empties it, and the zome answers for the links older than the
restart. The link's timestamp is taken before its commit, so the record covers it; clocks that
differ by more than the zome's 5-minute margin hide an old link from the zome. A link of a foreign
author that an import put in the store is no longer pushed by the fallback (the old pass sent
every shared link the room lacked).

## Convergence flake

`test_both_commit_without_pause_scribe_first` and `..._scribe_second` failed about 1 run in 7
(`2 of 27` runs of the first with the diagnostics on). Two causes.

1. The test counted only what a pull returned. A revision that announces itself on the head of
   the receiver (`handle_broadcast`) fast-forwards it and reaches its executor by signal alone,
   so the links of those revisions (59 of 402, 81 of 384 in the two runs kept) were not in
   `emitted`: "bob: 344 of 402 links of the other agent reached the executor". How many
   arrive that way depends on whether the other agent committed when the revision came. The
   test now subscribes to each agent's signals and counts a link as heard when a pull returned
   it or a signal carried it, once by signal and at most once by pull result (a pull both
   returns and signals what it applies), and its settle waits for that count instead of time.
2. A real defect, which the first fix made visible: a scribe's merge pull signals the diff
   (`emit_signal`) and then writes the merge entry, whose parent `theirs` must be valid on the
   scribe's DHT. While it is not, the flush fails with `DepMissingFromDht`, the call rolls
   back, the head stays, and the next tick applies and signals the same diff again: the
   executor got a link 2 to 5 times (`{(1,1): 298, (1,2): 66, (1,3): 40, (1,4): 22, (1,5): 22}`
   as (returned, signalled) -> links) and, with the pull result counted alone, the scribe's
   executor seemed to get nothing for 8 s (`alice got no link of bob while both commit`: eight
   failed pulls in a row in the runs kept, each preceded by a signal). `pull` now checks that `theirs` and the
   head are valid (`PerspectiveDiffRetreiver::is_valid_on_dht`, `must_get_valid_record`) before
   it applies anything on the merge path, and leaves a followed revision that is not valid yet
   in `pending`. Zome tests: `the_scribe_applies_nothing_while_theirs_is_not_valid_on_the_dht`,
   `the_scribe_leaves_a_followed_revision_that_is_not_valid_yet_pending`.

What is left after both fixes is the network's delay, not the pull logic:

3. The DHT of one agent can take from seconds to a minute to validate the other's revisions
   while both flood it (about 100 commits a second). In the failing runs the scribe's pulls
   failed 100 to 140 times in a row with `a parent of the merge is not valid on the DHT yet`
   or `Could not find entry` (bob had no failures), and the scribe's first successful pull came
   after the busy phase; in one run the heads had not met after the 70 s settle. The same delay
   makes a commit fail with `DepMissingFromDht` for several seconds (one commit retried 27
   times), which leaves the peer nothing new to pull. The test no longer fails the check
   at 8 s (`alice got no link of bob while both commit`) when that agent's pulls failed on a
   missing revision, or the peer's commits failed on one; it still fails when pulls succeed and
   deliver nothing. Its final `render` retries while an entry has not arrived (`Workspace::get_snapshot:
   Could not find entry`), as the executor does.

A check that is still open: one run in about 40 counted a link twice by signal for one pull
(`(1,2)`), with no pull failure in its log. A guess, not shown: `handle_broadcast` fast-forwards
and signals while a concurrent `pull` writes the same head, and the later flush fails with a
moved head after its signal went out.

Runs of the two tests after the changes (`--test integration`, one test per run, `RUST_LOG=warn`):
39 of 40 passed (20 of 20 of the second, 19 of 20 of the first; the failure was the settle limit
of 70 s with 140 failed pulls of the scribe). Before the changes: 2 of 14 to 2 of 27 runs failed.
