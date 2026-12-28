# p-diff-sync: why two executors stall, and the change that removes it

Status: built (proposal items 1 and the first option of 2). The test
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
