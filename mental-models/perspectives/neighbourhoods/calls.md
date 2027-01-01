# Neighbourhood calls

A **call** is an audio and video connection among members of a neighbourhood, opened by an app with `NeighbourhoodProxy.createSession(roomName)`. A call runs in one of two **call topologies**. In **mesh**, every participant connects to every other over WebRTC, signalled through neighbourhood signals. In **SFU**, participants connect to the executor's selective forwarding unit. The mesh roster comes from online status, not from join messages.

**Why:** A small call needs no server: mesh uses only the neighbourhood's telepresence, which every link language with a telepresence adapter provides. Mesh cost grows with every participant's upload, so larger rooms use the SFU in the executor. A crashed peer never sends a "leave" message. With online status as the roster, it drops out when the link language stops reporting it online, or when its beats stop.

**Parent:** [Neighbourhoods](README.md)

<details><summary>How it works</summary>

1. `createSession(roomName, { topology: "mesh" | "sfu" | "auto", sfuConfig? })` builds a call (SDK class `Session`, not the auth session). The **call topology** is the client's choice for one call:

   | `topology` | Result |
   |---|---|
   | `mesh` / `sfu` | that topology |
   | `auto` with an `sfuConfig` | decided by the config's mode |
   | `auto` without one | SFU only when the executor's SFU is public and `sfu.servesAllMembers` says every member is hosted on this executor; else mesh |

   The neighbourhood's **call policy** (`SfuConfig`, stored as a link) is a second setting. It names the mode (`mesh`, `designated`, `gateway`, `cascaded`) and the mesh size limit, and so which SFUs serve the neighbourhood. An SFU join with `acceptRedirect` may then move to the least-loaded SFU of a cascade ([SFU](../../agents/executor/services/sfu.md)).

   The **ICE servers** (STUN and TURN) of a call are the executor's; the neighbourhood never sets them. The session starts with the `sfuConfig` the app passes. A call reads `sfu.getConfig` again before each new connection and each ICE restart, because a TURN login ends (the relay checks it only when it makes an allocation, so a call keeps the allocations it has) and a connection made late in a long call needs the current one: the mesh before a new pair's connection and before its restart, the SFU path before a join or rebuild and with each restart. A read that fails or is slow keeps the servers the call has; the passed config serves until a read answers. `sfu.getConfig` returns the executor's setting `sfu_ice_servers`, or without it the relay the seed's relay-login service grants the member, beside the call policy ([SFU](../../agents/executor/services/sfu.md)). With none to use, the SDK uses public STUN.
2. On join, each device adds a link `<mesh peer id> ad4m://session/in-call <roomId>` to its agent's online status ([Presence and signals](presence-and-signals.md)). A mesh peer id (`meshPeerId`) names an agent and a device. In mesh, the device also adds a marker link `ad4m://session/in-call-beat` and sends a `beat` signal every 20 s; beats are never stored.
3. **Mesh** (`MeshManager`): every 3 s the session polls `onlineAgents()` ([NeighbourhoodClient.ts](../../../core/src/neighbourhood/NeighbourhoodClient.ts)) for other agents and `ownOnlineStatus()` for this agent's other devices; devices whose link names the room form the roster. A device with the marker that this session has not heard beat for 90 s leaves the roster, and the session takes its own stale devices out of its status. `MeshManager.setRoster` connects to roster members that appear and drops those that disappear. SDP and ICE travel as neighbourhood signals (`createTelepresenceChannel`). A description carries the ICE candidates gathered by then; later ones follow as signals of their own. A device holds a candidate until it has applied the description with the same ICE username fragment. The channel sends a refused signal for one peer again ([full queue](presence-and-signals.md)) while the connection that sent it exists, and schedules no resend for 10 s or later after the first send: after a leave, a peer leaving the roster or a rebuild, a peer that never heard from that connection would take its offer for a newer one. Offers are numbered per connection, and an answer from a sender that has made an offer names its last one (`superseded`): it ends every offer the sender made up to that number, so a receiver drops such an offer when it arrives after the answer. A device removes Firefox's VP9 receive limits from a peer's SDP before it applies it ([meshSdp.ts](../../../core/src/neighbourhood/meshSdp.ts)): with them, WebKit on GStreamer sends no VP9 video. An app with a mesh of its own can negotiate with an SDK mesh peer in the same call only when it uses the same signal predicate (`RTC_PREDICATE`), protocol version (`CALL_PROTOCOL_VERSION`) and message format; the receiver drops other messages (header of [MeshManager.ts](../../../core/src/neighbourhood/MeshManager.ts)).
4. **SFU** (`SfuManager`): negotiate with the executor's SFU over `sfu.*` RPC (`sfu.callJoin`, `sfu.callAnswerServerOffer`, `sfu.addIceCandidate`, `sfu.callResume`, `sfu.callLeave`). These handlers admit only the neighbourhood's members on this executor (`member_did`). When the room's `sfu-room-roster` leaves this session out (`noticeRoster`), the session asks `sfu.callResume` at once; it rebuilds the call when the reply says it is not listed and no roster newer than the ask lists it, or when its connection fails. A call that ends without a `leave()` emits one `ended` event, whose `reason` is `replaced`, `gave-up` or `refused`. The SFU and cascading between executors are in [SFU](../../agents/executor/services/sfu.md).

</details>

<details><summary>Where in the code</summary>

- SDK: [core/src/neighbourhood/Session.ts](../../../core/src/neighbourhood/Session.ts) (`createSession`, `resolveTopology`, call-presence predicate), [MeshManager.ts](../../../core/src/neighbourhood/MeshManager.ts), [meshSdp.ts](../../../core/src/neighbourhood/meshSdp.ts), [SfuManager.ts](../../../core/src/neighbourhood/SfuManager.ts), [SfuTypes.ts](../../../core/src/neighbourhood/SfuTypes.ts), `createSession` in [NeighbourhoodProxy.ts](../../../core/src/neighbourhood/NeighbourhoodProxy.ts).
- Executor: [api/sfu_ws.rs](../../../rust-executor/src/api/sfu_ws.rs) (`sfu.*` RPC, `member_did`, `require_owner`), [sfu/](../../../rust-executor/src/sfu).

</details>
