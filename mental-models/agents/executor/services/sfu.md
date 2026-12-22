# SFU

The **SFU** (selective forwarding unit) is a WebRTC media server inside the executor, built on `str0m`. It holds **SFU rooms**, keyed by neighbourhood URL and room name. Each participant sends its media once, and the SFU forwards it to the others. It does not transcode, so every participant's connection negotiates only codecs that every browser decodes: Opus, VP8 and VP9. A neighbourhood's **call policy** decides whether its calls use the SFU. The SFUs of several executors can form a **cascade** and pipe media between them.

**Why:** In a **mesh** call every participant uploads its stream to every other participant, which fails beyond a few people. An SFU on an always-on executor needs one upload per participant. Media needs native UDP sockets and real-time code, so the SFU is in the executor, not in a language. How an app opens a call is on [Neighbourhood calls](../../../perspectives/neighbourhoods/calls.md).

**Parent:** [Executor services](README.md)

<details><summary>How it works</summary>

1. The call policy is a link `<neighbourhood url> ad4m://sfu_config <literal:json:{mode, maxMeshParticipants}>`. Only validly signed links by the **neighbourhood creator** count; the newest wins. The link syncs like any shared link.
2. `mode` takes one of four values:

   | `mode` | Media path |
   |---|---|
   | `mesh` (default) | directly between participants; the executor forwards no media |
   | `designated` | this executor's SFU |
   | `gateway` | this executor's SFU, as for `designated`: the SDK takes every non-`mesh` mode as "sfu" and joins its own executor's SFU ([Session.ts](../../../../core/src/neighbourhood/Session.ts)). `sfu.sfuPeerForNeighbourhood` returns the string `"gateway"` and `sfu.sfuPeersForNeighbourhood` returns `["gateway"]` (`sfu_peer_for_neighbourhood`, `sfu_peers_for_neighbourhood` in [service.rs](../../../../rust-executor/src/sfu/service.rs); SDK calls in [NeighbourhoodClient.ts](../../../../core/src/neighbourhood/NeighbourhoodClient.ts)) |
   | `cascaded` | this SFU and its configured cascade peers |

3. A member calls `sfu.callJoin(neighbourhoodUrl, roomName, sdpOffer)`. The handler checks that the caller is a neighbourhood member (`member_did`) and returns an SDP answer. With `acceptRedirect`, the SFU may send the caller to the least-loaded SFU in the cascade.
4. Cascade SFUs announce their capacity over TCP gossip (`sfu_cascade_listen`, `sfu_cascade_peers`, a static list of peers). They move media over str0m-to-str0m pipe transports. An SFU's identity in the cascade is the config string `sfu_local_did`, read in `run()` ([lib.rs](../../../../rust-executor/src/lib.rs)); it is separate from the executor's agent DID.

`sfu.getConfig` also returns the **ICE servers** callers use, from the executor setting `sfu_ice_servers`. For an entry that holds a TURN relay's shared `secret`, the executor mints the caller their own pair (TURN REST API: username `<expiry>:<DID>`, credential the base64 of an HMAC-SHA1 of it, valid 24 hours); the relay checks it with the same secret and never asks the executor. The secret stays in the executor, and the SFU's own media path does not use the list.

Two checks decide who controls calls:

| What | Who | Code |
|---|---|---|
| the call policy | the **neighbourhood creator**, the author of the neighbourhood expression | `config_store.rs` |
| SFU room start and stop on one executor (`require_owner`) | the first local **owner** of the neighbourhood's perspective on that executor | `sfu_ws.rs` |

`sfu.ensureMembership` lets the operator register any DID as a neighbourhood member, for tests and bridges.

A simulcast sender sends one video as up to three layers, and the SFU forwards one of them to each receiver, within the receiver's bandwidth estimate (`LayerSelector` in [simulcast.rs](../../../../rust-executor/src/sfu/simulcast.rs)). It steps up one layer at a time:

1. A 2 s hold starts when the estimate is at least 1.25 times the traffic with the cheapest step up. An estimate that no report has replaced for 10 s needs only that traffic.
2. A dip does not end the hold. A collapse of the estimate, an estimator that cannot probe, a change of tracks or ceiling, a committed switch, or no step left does.
3. At its end, only the cheapest step is granted, and only if the latest estimate is at least the traffic with that step. Else nothing is granted.
4. A further step needs a new hold.

| Limit | Value |
|---|---|
| rooms per executor | 256 |
| rooms per neighbourhood | 16 |
| calls per DID | 4 |
| mesh size | ≤ 32 |
| empty room closes after | 10 minutes |

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/sfu/mod.rs](../../../../rust-executor/src/sfu/mod.rs): module map.
- [rust-executor/src/sfu/service.rs](../../../../rust-executor/src/sfu/service.rs): `SfuService`, limits, `call_join`, `sfu_peer[s]_for_neighbourhood`.
- [rust-executor/src/sfu/server.rs](../../../../rust-executor/src/sfu/server.rs), [room.rs](../../../../rust-executor/src/sfu/room.rs), [simulcast.rs](../../../../rust-executor/src/sfu/simulcast.rs): media loop.
- [rust-executor/src/sfu/config_store.rs](../../../../rust-executor/src/sfu/config_store.rs): `CallPolicy` as a link.
- [rust-executor/src/sfu/cascade.rs](../../../../rust-executor/src/sfu/cascade.rs), [gossip/](../../../../rust-executor/src/sfu/gossip), [relay.rs](../../../../rust-executor/src/sfu/relay.rs), [reachability.rs](../../../../rust-executor/src/sfu/reachability.rs).
- [rust-executor/src/api/sfu_ws.rs](../../../../rust-executor/src/api/sfu_ws.rs): `sfu.*` RPC, `member_did`, `require_owner`.
- [tests/js/helpers/sfu/invariants.ts](../../../../tests/js/helpers/sfu/invariants.ts): the wind tunnel’s shared Monitor checks media per track, logical and bound physical connection replacements, rosters, signalling latency, departures and asymmetric reception against scenario-owned membership and injector-owned fault windows. Departures use prior membership and identity bindings; same-millisecond removals apply, while additions stay after the event. Media freshness tracks each required counter independently; a missing sample retains the last counter schema without granting growth, and an unmute owes new growth before readiness. Recovery requires both post-clear growth and currently fresh counters. Physical replacements and SDK rebuild reports share one authorization decision covering either endpoint; failure evidence stays for the call and authorizes only the failed connection or repaired link in that session. E15 acquires its network lease before fault registration and extends its cut with additive filters. Its 4 s and 30 s windows start when impairment succeeds; confirming video loss consumes that window rather than extending it. Scenarios bound expected media-outage departures to the participant ID observed at fault registration and a finite time window; a host restart allows every user's pre-fault ID for 90 s, and socket-only faults permit none. Stopping requires membership and initial-media evidence: a running Monitor samples pending obligations through their remaining grace, bounded by the largest pending deadline; complete evidence adds no wait. wrtc and browser probes report observations. wrtc Monitor counters exclude retired receivers, so a replacement owes its own initial media; legacy snapshots retain cumulative totals. Violation evidence defaults to `$TEST_ARTIFACTS/sfu-evidence` when set, otherwise `evidence`; an explicit directory takes precedence.
- [rust-executor/src/sfu/types.rs](../../../../rust-executor/src/sfu/types.rs): `SfuConfig` and wire types.
- [rust-executor/src/sfu/ice_servers.rs](../../../../rust-executor/src/sfu/ice_servers.rs): `IceServerSetting`, TURN credential minting.

</details>
