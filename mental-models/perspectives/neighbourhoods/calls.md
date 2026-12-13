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

   The **ICE servers** (STUN and TURN) of a call are the executor's; the neighbourhood never sets them. Mesh takes them from the `sfuConfig` the app passes to the session. The SFU path reads `sfu.getConfig` itself before each new connection and keeps what it has when that read fails; the passed config serves until a read answers. `sfu.getConfig` returns the executor's setting `sfu_ice_servers` beside the call policy ([SFU](../../agents/executor/services/sfu.md)). With none to use, the SDK uses public STUN.
2. On join, each device adds a link `<mesh peer id> ad4m://session/in-call <roomId>` to its agent's online status ([Presence and signals](presence-and-signals.md)). A mesh peer id (`meshPeerId`) names an agent and a device. In mesh, the device also adds a marker link `ad4m://session/in-call-beat` and sends a `beat` signal every 20 s; beats are never stored.
3. **Mesh** (`MeshManager`): every 3 s the session polls `onlineAgents()` ([NeighbourhoodClient.ts](../../../core/src/neighbourhood/NeighbourhoodClient.ts)) for other agents and `ownOnlineStatus()` for this agent's other devices; devices whose link names the room form the roster. A device with the marker that this session has not heard beat for 90 s leaves the roster, and the session takes its own stale devices out of its status. `MeshManager.setRoster` connects to roster members that appear and drops those that disappear. SDP and ICE travel as neighbourhood signals (`createTelepresenceChannel`). Offers are numbered per connection, and an answer from a sender that has made an offer names its last one (`superseded`): it ends every offer the sender made up to that number, so a receiver drops such an offer when it arrives after the answer. A device removes Firefox's VP9 receive limits from a peer's SDP before it applies it ([meshSdp.ts](../../../core/src/neighbourhood/meshSdp.ts)): with them, WebKit on GStreamer sends no VP9 video. The mesh wire format is the one of WE Framework's call module, so a WE mesh peer and an SDK mesh peer in the same call negotiate with each other (header of [MeshManager.ts](../../../core/src/neighbourhood/MeshManager.ts)).
4. **SFU** (`SfuManager`): negotiate with the executor's SFU over `sfu.*` RPC (`sfu.callJoin`, `sfu.callAnswerServerOffer`, `sfu.addIceCandidate`, `sfu.callResume`, `sfu.callLeave`). These handlers admit only the neighbourhood's members on this executor (`member_did`). When the room's `sfu-room-roster` leaves this session out (`noticeRoster`), the session asks `sfu.callResume` at once; it rebuilds the call when the reply says it is not listed and no roster newer than the ask lists it, or when its connection fails. The `sfu.callJoin` reply's stream mapping has no roster revision, so a roster received before the join lands cannot be ordered against it: only the newest such roster applies, and it only adds participants. Once the join lands, the session then asks `sfu.callResume` and applies the reply's roster as complete, even at the held roster's revision, so a departure during the join takes effect without a later roster event. If that ask fails (a timeout, a dropped socket), it is retried up to 3 times with backoff (0.5, 1.5 and 4 s); a retry stops on success, a newer roster, `leave()` or a replaced connection, and never queues a follow-up behind an ask already in flight. After the third failed retry the session logs a warning and leaves its state as it is. A timeout is different while the roster at the current revision leaves this session out: the session asks once more (`MAX_RESUME_RETRIES`, 1), and a further timeout rebuilds the call. The backoff retries do not apply to that case. This is distinct from a terminal refusal or an unlisted-session reply, which are handled as above. A call that ends without a `leave()` emits one `ended` event, whose `reason` is `replaced`, `gave-up` or `refused`. The SFU and cascading between executors are in [SFU](../../agents/executor/services/sfu.md).

</details>

<details><summary>Where in the code</summary>

- SDK: [core/src/neighbourhood/Session.ts](../../../core/src/neighbourhood/Session.ts) (`createSession`, `resolveTopology`, call-presence predicate), [MeshManager.ts](../../../core/src/neighbourhood/MeshManager.ts), [meshSdp.ts](../../../core/src/neighbourhood/meshSdp.ts), [SfuManager.ts](../../../core/src/neighbourhood/SfuManager.ts), [SfuTypes.ts](../../../core/src/neighbourhood/SfuTypes.ts), `createSession` in [NeighbourhoodProxy.ts](../../../core/src/neighbourhood/NeighbourhoodProxy.ts).
- Executor: [api/sfu_ws.rs](../../../rust-executor/src/api/sfu_ws.rs) (`sfu.*` RPC, `member_did`, `require_owner`), [sfu/](../../../rust-executor/src/sfu).

</details>
