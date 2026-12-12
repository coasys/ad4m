# SFU

The **SFU** (selective forwarding unit) is a WebRTC media server of the executor, built on `str0m`. It holds **SFU rooms**, each with a neighbourhood URL, a room name and its own room key. Each participant sends its media once, and the SFU forwards it to the others. It does not transcode, so every participant's connection negotiates only codecs that every browser decodes: Opus, VP8 and VP9. A neighbourhood's **call policy** decides whether its calls use the SFU, and can name the SFU service that holds their rooms. The SFUs of several executors can form a **cascade** and pipe media between them.

**Why:** In a **mesh** call every participant uploads its stream to every other participant, which fails beyond a few people. An SFU on an always-on executor needs one upload per participant. Media needs native UDP sockets and real-time code, so the SFU is in the executor, not in a language. How an app opens a call is on [Neighbourhood calls](../../../perspectives/neighbourhoods/calls.md).

**Parent:** [Executor services](README.md)

<details><summary>How it works</summary>

1. The call policy is a link `<neighbourhood url> ad4m://sfu_config <literal:json:{mode, maxMeshParticipants, service?}>`. Only validly signed links by the **neighbourhood creator** count; the newest wins. The link syncs like any shared link. `service` is the `ws://` or `wss://` public URL of an SFU service, run by a member's executor or by anyone else; a stored value that is no such URL does not count.
2. `mode` takes one of four values:

   | `mode` | Media path |
   |---|---|
   | `mesh` | directly between participants; the executor forwards no media |
   | `designated` | the SFU service the policy names, else this executor's |
   | `gateway` | as for `designated`: the SDK takes every non-`mesh` mode as "sfu" and joins through its own executor, which sends a join without a target to the service the policy names, else to its own SFU (a room target wins over both) ([Session.ts](../../../../core/src/neighbourhood/Session.ts)). `sfu.sfuPeerForNeighbourhood` returns the string `"gateway"` and `sfu.sfuPeersForNeighbourhood` returns `["gateway"]` (`sfu_peer_for_neighbourhood`, `sfu_peers_for_neighbourhood` in [client.rs](../../../../rust-executor/src/sfu/client.rs); SDK calls in [NeighbourhoodClient.ts](../../../../core/src/neighbourhood/NeighbourhoodClient.ts)) |
   | `cascaded` | this SFU and its configured cascade peers |

   A neighbourhood that stores no policy gets `designated`; an executor with no SFU service answers no call config (`read_policy` in [config_store.rs](../../../../rust-executor/src/sfu/config_store.rs)).

3. A member calls `sfu.callJoin(neighbourhoodUrl, roomName, sdpOffer, target?)`. The handler checks that the caller is a neighbourhood member (`member_did`) and returns an SDP answer and the **SFU room target** of the room (`room`). The room key and the agent's statement admit a join: the service mints the key for a join without one and never logs it, and no executor keeps it. A join with a target carries the target's key and reaches the room that has it; when none does, it opens a room with that key, so the holders of a key meet again after their room closed or the service restarted. A join without a target goes to the service the policy names, else to the executor's own (`sfu_service_url`'s, when set). It gets a room that holds no session: the one of that name if it is empty, else a further one. So two members who join without a target at once get two rooms, and an app moves them to one by passing on a target. Each room has a random instance name for its lifetime, which the join reply, the rosters and the data messages carry. A target with a URL sends the join to that service. A target without one names a local-only service, which takes joins only from its own executor. A refusal carries a code in the RPC error data (`SfuRefusalData`): `sfu-unreachable` (a local-only service of another executor, or a service the executor cannot connect to). The executor sends each later request about the session (answer, ICE candidate, leave, resume) to the service that the join went to (`SfuClient::send` for answer, ICE candidate and leave, `SfuClient::resume` for resume; both in [client.rs](../../../../rust-executor/src/sfu/client.rs)). With `acceptRedirect`, the SFU may send the caller to the least-loaded SFU in the cascade.
4. Cascade SFUs announce their capacity over TCP gossip (`sfu_cascade_listen`, `sfu_cascade_peers`, a static list of peers). They move media over str0m-to-str0m pipe transports. An SFU's identity in the cascade is the config string `sfu_local_did`, read in `run()` ([lib.rs](../../../../rust-executor/src/lib.rs)); it is separate from the executor's agent DID. The cascade knows a room by neighbourhood and name, so it connects only the first room of a name on each node, and each node's room has its own key.

The executor reaches the SFU only through one contract ([contract.rs](../../../../rust-executor/src/sfu/contract.rs)): it sends an `SfuRequest` through its `SfuClient` and gets an `SfuReply` or an `SfuError`; the SFU sends each `SfuEvent` (renegotiation offer, data, roster, session replaced, migrate) with the DIDs that get it, and the client publishes it to those agents. All of them are serde types. The SFU owns rooms, sessions, room capacity, rosters and their revisions, the media loop, simulcast and the cascade, and it reads no executor state. The executor owns the RPC checks (`member_did`, `require_owner`), the call policy, the ICE servers and the publishing of events. It sends each room open and join with the room capacity, four times the policy's `maxMeshParticipants` (`room_capacity` in [config_store.rs](../../../../rust-executor/src/sfu/config_store.rs)); with no stored policy that is 128, four times the largest mesh size.

The SFU runs in the executor's process (`SfuTransport::InProcess`), or with `sfu_process` in a child process `ad4m-executor sfu-worker` with its own CPU budget ([process.rs](../../../../rust-executor/src/sfu/process.rs)). The child runs the whole SFU, with its UDP socket and its cascade gossip. The executor reaches the child and the service of another executor through the same link (`SfuTransport::Link`, [link.rs](../../../../rust-executor/src/sfu/link.rs)); only the stream differs: the child's stdin and stdout with one JSON message per line, or a WebSocket with one message per text frame. Each request crosses with an id and its reply with the same id, and the events in order with the replies. A request with no reply in 30 s fails as a timeout. The join check (`SfuJoinGate`) does not cross: on every transport the executor asks it before it sends a join and again on the reply, and leaves the new session when it no longer holds. The child stops when its stdin closes.

One map in the client (`SfuSessions` in [client.rs](../../../../rust-executor/src/sfu/client.rs)) holds each session of the executor's agents: its service and the signer of its agent. It also holds the room instance of each session and the joins and resumes in flight. A session leaves the map when it is left, when its service says that it was replaced or that a stop ended it, or when a newer roster of its room leaves it out. Whatever ends a session while a join or resume of it is in flight is recorded against that attempt, so a later reply places nothing. The executor does not trust a service behind a link: it publishes an event of that service only to an agent that it admitted there.

- An offer, a replacement notice or a migrate event names one session. It passes when that session is on this service (a migrate event only in the room instance of that session), or a resume of exactly that session is in flight there. A join in flight has no session id yet, so the event waits for the reply that names it. For a session that is not placed, a migrate event that a resume covers also waits, for the reply tells which instance the session is in. A held event goes out before any later event of its session; one of a stream that the link retired meanwhile is dropped. A session on another service takes nothing from this one.
- A roster or data event names a room. It reaches an agent with a session in that room instance on this service. A roster also reaches a join in flight, so the one before the join reply passes. Else, while a join, or a resume of a session that is not placed, is in flight in that room, the event waits for its reply.
- The executor binds each room instance to the service that names it (`scoped_instance`), so a service cannot name the room of another. A join reply that names a session of another service is refused.

So what a service that a call policy or a room target names sends cannot pass for another service's call. It does see and write everything in the calls on it.

When a link's stream ends, the link fails its waiting requests and opens again after a growing pause: it starts a new child, or connects again while it holds sessions on that service. Then it resumes each session of that service with a new statement of its agent; a stream on which that fails is closed before the next one opens, and none of its events is published after that. The link takes no request until the service has the executor's state: it also resumes each join that had its reply and was not yet in the map, and makes each leave that no reply answered, one that timed out included. An ICE candidate sent meanwhile waits for this, at most 30 s; every other request fails at once. The link forgets each session that the service does not list (a new child knows none). When the last roster the link published for that room instance lists the session, the link sends its agent that roster without it, so the client asks `sfu.callResume`, gets `listed: false`, and rebuilds or ends the call. Else the link sends no roster for it. That roster takes the revision after the highest the link carried, which the service's next roster can also take: the SDK (`SfuManager`) applies a roster whose revision equals the last applied one, and drops only an older one. After a roster, a replacement notice, a leave or a loss, which can end a session's place, and when a join or resume ends, a link keeps only the cached rosters of rooms where this executor has a session on that service or a join or resume in flight there. It checks and drops in one step, under the lock under which every roster is noted.

Several executors can share one SFU service. An executor with `sfu_service_public_url` and `sfu_service_listen` serves other executors over a WebSocket ([listener.rs](../../../../rust-executor/src/sfu/listener.rs)), in process or from its child. An executor with `sfu_service_url` runs no SFU and sends its requests there over a link ([remote.rs](../../../../rust-executor/src/sfu/remote.rs)). A join with a room target that names a URL uses the same kind of link. There is one link per service URL, opened on the first request; a connect that fails refuses the join with `sfu-unreachable`. Its clients still signal through their own executor, and their media goes to the address the answer names. The service takes every connection, its own executor too, through its hub ([hub.rs](../../../../rust-executor/src/sfu/hub.rs)):

- A join or a resume carries an **SFU statement** that the agent's key signed for this service ([statement.rs](../../../../rust-executor/src/sfu/statement.rs)). The service checks it against the agent's `did:key` alone, so it trusts no executor.
- A request about a session comes from the connection that owns it. The executor that runs the service may also act on a session that nobody owns; a network connection may not, and its leave of one does nothing. A resume with the agent's statement from another connection moves the session there, once the service has resumed it, unless the session ended meanwhile. A resume does not take a session whose join still waits for its answer: that join gives the session its one route.
- Each event goes only to the connections whose sessions it is about (for a roster or data, sessions in that room instance), and a roster comes before the reply of the request that made it.
- A network connection may not start or stop rooms or read the diagnostics (`sfu.startRoom`, `sfu.listRooms`, `sfu.stopRoom`, `sfu.cascadeStatus`, `sfu.qualityPreferences` answer 403 on an executor with `sfu_service_url`); a join opens its room, and it may send at most 20 joins at once and 5 a second after that.
- A room stop sends each agent of the room a roster without it, and a join that the stop overtook is refused. The hub names each join in flight's session when the service makes it (the service asks the join gate with the new session id under the room lock, before the session exists), marks the join when a later join of the same device replaces that session, and checks that a joined session still exists before it answers: a session that is gone and was replaced is a 409 `Replaced`, any other end (a stop, a leave) is a failure. An initial join rethrows either; a rebuild of a session stops on the 409 and retries a failure within its retry window. The first roster of a room that leaves a session out goes to its agent too, whichever departure sends it.
- The listener closes a connection that leaves too much unread. The executor pings the service and takes a socket that stays silent as ended.
- When a network connection ends, its sessions and their events wait 120 s. The executor connects again and resumes each of its sessions, as above; a restarted executor knows none, and its clients resume them with `sfu.callResume`. When the 120 s end first, the service leaves the sessions, each on its own, so a leave that does not finish does not hold the others.

`sfu.getConfig` also returns the **ICE servers** callers use, from the executor setting `sfu_ice_servers`, also while the executor's own SFU service does not answer (`serviceUnavailable`). `sfu.getIceServers` returns them alone and asks the service nothing. For an entry that holds a TURN relay's shared `secret`, the executor mints the caller their own pair (TURN REST API: username `<expiry>:<DID>`, credential the base64 of an HMAC-SHA1 of it, valid 24 hours); the relay checks it with the same secret and never asks the executor. The secret stays in the executor, and the SFU's own media path does not use the list.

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
| room names per neighbourhood | 16 |
| concurrent calls per DID on one service (a call is a neighbourhood and room name pair) | 4 |
| mesh size | ≤ 32 |
| empty room closes after | 10 minutes |

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/sfu/mod.rs](../../../../rust-executor/src/sfu/mod.rs): module map.
- [rust-executor/src/sfu/contract.rs](../../../../rust-executor/src/sfu/contract.rs): `SfuRequest`, `SfuReply`, `SfuError`, `SfuEvent`.
- [rust-executor/src/sfu/client.rs](../../../../rust-executor/src/sfu/client.rs): `SfuClient`, `SfuTransport`, `SfuSessions`, `publish_to_clients`, `get_config`, `sfu_peer[s]_for_neighbourhood`.
- [rust-executor/src/sfu/link.rs](../../../../rust-executor/src/sfu/link.rs): `SfuLink`, the messages `ToService`, `FromService`, `serve_message`.
- [rust-executor/src/sfu/process.rs](../../../../rust-executor/src/sfu/process.rs): the child's stream, `run_worker` (`sfu-worker`).
- [rust-executor/src/sfu/hub.rs](../../../../rust-executor/src/sfu/hub.rs): `SfuHub`, connections, routing, the resume window.
- [rust-executor/src/sfu/listener.rs](../../../../rust-executor/src/sfu/listener.rs), [remote.rs](../../../../rust-executor/src/sfu/remote.rs): the service's WebSocket for executors, and the executor's stream to it.
- [rust-executor/src/sfu/statement.rs](../../../../rust-executor/src/sfu/statement.rs): `SfuStatement`, domain `coasys:sfu-join:v1`.
- [rust-executor/src/sfu/service.rs](../../../../rust-executor/src/sfu/service.rs), [service_requests.rs](../../../../rust-executor/src/sfu/service_requests.rs): `SfuService`, limits, `call_join`, `handle`.
- [rust-executor/src/sfu/server.rs](../../../../rust-executor/src/sfu/server.rs), [room.rs](../../../../rust-executor/src/sfu/room.rs), [simulcast.rs](../../../../rust-executor/src/sfu/simulcast.rs): media loop.
- [rust-executor/src/sfu/config_store.rs](../../../../rust-executor/src/sfu/config_store.rs): `CallPolicy` as a link, `call_policy`, `room_capacity`.
- [rust-executor/src/sfu/cascade.rs](../../../../rust-executor/src/sfu/cascade.rs), [gossip/](../../../../rust-executor/src/sfu/gossip) (`SfuGossipConfig`), [relay.rs](../../../../rust-executor/src/sfu/relay.rs), [reachability.rs](../../../../rust-executor/src/sfu/reachability.rs).
- [rust-executor/src/api/sfu_ws.rs](../../../../rust-executor/src/api/sfu_ws.rs): `sfu.*` RPC, `member_did`, `require_owner`.
- [rust-executor/src/sfu/types.rs](../../../../rust-executor/src/sfu/types.rs): `SfuConfig` and wire types.
- [rust-executor/src/sfu/ice_servers.rs](../../../../rust-executor/src/sfu/ice_servers.rs): `IceServerSetting`, TURN credential minting.

</details>
