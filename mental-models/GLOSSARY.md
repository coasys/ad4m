# Glossary

This file defines each term that ADAM uses in its own way, once, in alphabetical order. Each entry gives the term, its code names in brackets, the definition, one usage example, and the page that owns the term. "not: …" lists words that pages must not use for the term. A word is on a "not:" list only when it never names anything else in the repository. General technical terms and external products keep their usual meaning and have no entry, such as DID, SPARQL, RDF, SHACL, JSON-RPC, WebSocket, JWT, WebRTC, SFU, ICE, MCP, Holochain and Unyt. An entry states only what is specific to ADAM.

**Abstract class** (`model_query/abstract_classes.rs`, built-ins `ad4m://TextContent`, `ad4m://Mentioning`, `ad4m://Container` in `model_query/builtin_classes.rs`): A subject class that reads the instances of several concrete classes and sends each write to the instance's own classes. No caller can create an instance of an abstract class. Example: "`ad4m://TextContent` is an abstract class that reads every instance with text." [Subject classes](perspectives/social-dna/subject-classes.md)

**Access check** (`Guard` in `api/guards.rs`, `get_perspective_with_access`): The code that applies a session's grant to one RPC call or MCP tool call. It checks a capability, an ownership, or both. Example: "The access check refuses a call on a perspective that the session's agent does not own." [Access checks](agents/access/checks.md). Event delivery: [Events](agents/interfaces/events.md). Language calls: [Signing and verification](agents/identity/signing-and-verification.md)

**Action** (`AD4MAction`, `Command`): A JSON list of commands that a subject class stores for its constructor, its destructor, or the setter, adder or remover of a property. Example: "The constructor action of the class writes one `ad4m://type` link." [Subject classes](perspectives/social-dna/subject-classes.md)

**ad4m-connect** (`@coasys/ad4m-connect`, `connect/`): The deprecated browser and Node library that finds an executor, runs a login flow and gives an app an authenticated `Ad4mClient`. [Connect](agents/interfaces/typescript-sdk/connect.md) replaces it. Example: "The old app still gets its `Ad4mClient` from ad4m-connect." [ad4m-connect](agents/interfaces/typescript-sdk/ad4m-connect.md)

**ad4m:host** (`rust-executor/src/js_core/host.js`): The ES module that every language imports to call the executor: agent, Holochain, HTTP, hash, context, emit and storage functions. Example: "The language reads its agent DID through `ad4m:host`." [Language isolates](languages/runtime/isolates.md)

**Admin credential** (`Ad4mConfig.admin_credential`, `is_admin_credential_token_on`, `insecure_no_admin_credential`): The static secret token that makes a caller the operator. `run` does not start the executor without one, unless the config sets `insecure_no_admin_credential`. Example: "The launcher holds the admin credential." [Operator and main agent](agents/access/operator-and-main-agent.md)

**Agent** (`AgentContext`, `did_for_context`): An Ed25519 key pair in the executor's wallet, named by its `did:key` DID. The executor signs and stores data on behalf of the agent. Example: "The executor signs the link as the agent." [Agents](agents/README.md)

**Agent context** (`AgentContext::{Main, Managed { did }}`): The value that names the agent a call acts as. Each language call carries its own; the call's script holds it as a call token. Example: "A language call runs in the agent context of the main agent." [Identity](agents/identity/README.md)

**Agent language** (`LanguageController::get_agent_language`, `bootstrap-languages/centralized-agent-language/`): The expression language behind the `did` alias. Its expressions are agent profiles, keyed by DID. Example: "`agent.byDID` reads the profile from the agent language." [Agent languages](languages/other-kinds/agent-languages.md)

**Agent profile** (`Agent` in `types/domain.rs`): A DID, its public perspective and the address of its direct-message language. Example: "Other agents find an agent profile by DID alone." [Agent profiles](agents/identity/profiles.md) — not: public profile

**Agent session** (`perspective.runAgent`, `run_agent_session`): A conversation with an LLM in one perspective, which the harness runs as the caller. The LLM gets the perspective's static MCP reads and the writes that the caller names. Example: "`perspective.runAgent` starts an agent session in one perspective." [MCP server](agents/interfaces/mcp-server.md)

**AI model** (`ai.addModel`, `ai_models` in the config file): A name that the AI service registers for one model on one endpoint. Example: "`ai.addModel` registers `qwen` on the llama-server endpoint." [AI service](agents/executor/services/ai.md)

**AI service** (`AIService`, `ai_service/endpoints/`, `ai_service/local/`): The executor service that sends LLM, embedding, transcription and speech requests to models on endpoints. One-click local AI (`ai.localInstall`) installs model servers on the device and registers them as endpoints. Example: "The AI service sends the prompt to the model's endpoint." [AI service](agents/executor/services/ai.md)

**AI session** (`AiSession`, `ai.sessionSend`, `ai_sessions` and `ai_messages` tables): A conversation with the executor's AI that the executor stores in its own database. Each turn runs the harness with the MCP tools, within the session's capabilities and the caller's own. Example: "`ai.sessionSend` adds a turn to the AI session." [AI service](agents/executor/services/ai.md)

**AI task** (`AITask`, `ai.addTask`, `tasks` table): A stored system prompt with examples, bound to one AI model. `ai.prompt` sends a prompt through a task. Example: "The AI task `summarise` holds the system prompt for summaries." [AI service](agents/executor/services/ai.md)

**ALDK** (`ad4m-ldk/`, `defineLanguage`, `ad4m_language!`): The AD4M Language Development Kit. Developers use it to write languages in TypeScript or in Rust compiled to WASM. Example: "This link language uses the ALDK `defineLanguage`." [Language interface](languages/runtime/interface.md)

**Alias** (`LanguageController::language_aliases`): One of the names `did`, `lang`, `neighbourhood`, `perspective` and `file-storage`, each of which stands for the address of a system language. Example: "`did://<did>` is an expression URL with the alias `did`." [Language addresses](languages/expressions/addresses.md)

**Anchor** (`proof.anchor`, `identity::anchor_for`): The seq of the signer's key log that a link or an agent record names. The executor judges the signing key at that seq. Example: "The link's anchor is before the revocation of its key." [Link verdicts](perspectives/links/verdicts.md)

**App grant** (`generate_capability_token`, `grants::mint`): The grant that an app gets when the owner of an agent approves the app's capability request. The app holds it as a JWT. Example: "The app grant lets the app read `perspective` on `*`." [App grants](agents/access/app-grants.md)

**Auto-processor** (`AutoProcessorConfig`, `auto_processor_supervisor`): An instance in a perspective that makes the executor run interpretation on new messages in a scope, with no caller. Example: "The auto-processor runs interpretation on each new message in the channel." [Auto-processor](perspectives/social-dna/interpretation/auto-processor.md)

**Balancer** (`shard/balancer.rs`, `choose_move`, `--balancer-interval-ms`): The timer in the directory process that moves one space shard off an instance whose load is over the high mark, to one that stays under the low mark. Heat is its signal: the writes per second one perspective takes. Example: "The balancer moved `p1` from `acme` to `acme-b` because `acme` took 90 writes per second." [Shard balancer](agents/executor/balancer.md)

**Base** (`FlowInstance.subject`, `expression_address` in `create_subject_raw`): The URI that an instance, an interpretation overlay or a flow instance is about. Write "base", or "base URI" where a type name needs it. Example: "A flow instance binds one flow to one base." [Flows](perspectives/social-dna/flows/README.md) — not: base expression

**Batch** (`create_batch`, `commit_batch`, `batch_store`): A set of link changes in memory that the executor stores and commits as one perspective diff. Example: "The batch commits 40 link additions as one perspective diff." [Link write path](perspectives/links/write-path.md)

**Billing** (`rust-executor/src/billing.rs`, `deduct_credits_and_log`, `host_rates` table, `get_free_hosting_enabled`): The charge of compute credits to a managed agent for link writes and AI calls, at the prices in `host_rates`. Free hosting is on by default and bills nothing. Example: "Billing deducts credits for each link write of a managed agent." [Billing and hosting](agents/executor/services/billing-and-hosting.md)

**Bootstrap languages** (`bootstrap-languages/`, `bootstrap-languages/local/`): The language packages in this repository that bootstrap seeds point at. `bootstrap-languages/local/` holds plain JavaScript system languages that need no Holochain and no central service. Example: "The tests use the bootstrap languages in `bootstrap-languages/local/`." [Bootstrap languages](languages/runtime/bootstrap-languages.md)

**Bootstrap seed** (`BootstrapSeed`, `seeds/<universe>.json`, one per universe): The JSON file that gives an executor its language-language bundle, the system language addresses, the known link languages and the seed's trusted agents. Example: "The executor reads the system language addresses from the bootstrap seed." [Bootstrap languages](languages/runtime/bootstrap-languages.md)

**Broadcast** (`PerspectiveInstance::send_broadcast`, `neighbourhood.sendBroadcast`): A signed payload that the link language sends to all agents of a neighbourhood and does not store. Example: "A device sends a `beat` as a broadcast every 20 s." [Presence and signals](perspectives/neighbourhoods/presence-and-signals.md)

**Call** (SDK `Session` in `core/src/neighbourhood/Session.ts`, `createSession`, `SessionTopology`): An audio and video connection among members of a neighbourhood. Media goes directly between the participants (mesh) or through the executor's SFU. In RPC pages, "method call" names a request to an RPC method. Example: "Three members join the call through the SFU." [Neighbourhood calls](perspectives/neighbourhoods/calls.md)

**Call policy** (`CallPolicy`, `SfuConfig`, link predicate `ad4m://sfu_config`): A link by the neighbourhood creator that sets the neighbourhood's call mode and mesh size. The call modes are `mesh`, `designated`, `gateway` and `cascaded`. Example: "The call policy sets the call mode `designated`." [SFU](agents/executor/services/sfu.md)

**Bot** (`KeyLife::Bot`, `byBot`): A device key that a person's key log lists with the **bot mark**, and the agent that signs with it. It does not speak for the person. Example: "The bot writes a link, and the link has `person` and `byBot`." [Bots](agents/identity/person-identity/bots.md)

**Capability** (`Capability { with: Resource, can }` in `agent/capabilities/types.rs`): A domain, a list of pointers and a list of verbs that together name one kind of action a caller may take. For languages, see Language capability. Example: "The capability `perspective` `QUERY` on `*` lets a caller query any perspective that it owns." [Capabilities](agents/access/capabilities.md)

**Capability request** (`agent.requestCapability`, `agent.permitCapability`, `agent.generateJwt`): An app's request for a set of capabilities on one agent. The operator, or a session of that agent with `agent/PERMIT`, approves it, and the app redeems it with a six-digit code. Example: "The app sends a capability request and shows the six-digit code." [App grants](agents/access/app-grants.md)

**Connect** (`@coasys/connect`, `connect-lib/`): The app's side of Coasys Connect on the web. It asks the app's signer to sign in, redeems a one-time code with a PKCE verifier, and keeps the token in memory. Example: "The app gets its `Ad4mClient` from Connect." [Connect](agents/interfaces/typescript-sdk/connect.md)

**Consensus rule** (`ConsensusRule` in `shacl_parser.rs`, `ConsensusRule.from_role`): The number of different DIDs that must sign a transition proposal before the transition settles. An optional role is a model query that each voter must match at the time of the vote. Example: "The consensus rule needs two DIDs with the role `reviewer`." [Flows](perspectives/social-dna/flows/README.md)

**Current value** (`current.rs`, `supersedes`, `ad4m://derived/current`, `ad4m://derived/current-shared`): The one value of a single-valued property that the executor selects from the links: the latest timestamp (compared as instants), then the greater target. Example: "The query reads the current value of the title." [Current values](perspectives/querying/current-values.md)

**Custody epoch** (`Vault::custody_epoch`): A value in the vault that changes each time the vault stores, promotes or forgets the kept master key of an identity, and each time a removal reserves it. A flow compares it to learn whether the kept key changed, or its removal began, during its work. Example: "The removal forgets the key only at the custody epoch that it read." [Master key](agents/identity/person-identity/master-key/README.md)

**Custody note** (`CustodyNote`, `Vault::custody_note`, `swap_custody_note`): What the vault keeps for one device key of a person identity about the master key mark that the private record owes: a stack of intents, receipts and releases. Example: "The next refresh reads the custody note and writes the mark." [Copies](agents/identity/person-identity/master-key/copies.md)

**Custody service** (`--custody-channel`, `Principal::Custody`, `identity::custody`): The part of the desktop app that keeps the person's master key. It calls the executor over the custody channel with the custody credential. Example: "The custody service reads the sealed message from the executor's joined inbox." [Custody channel](agents/identity/person-identity/client-flows/custody-channel.md)

**Device inbox** (`InboxAddress`, `InboxPayload`): The place in the identity store that holds sealed messages for one device of a person identity. A master key signs each message. Example: "The new device finds the offer in its device inbox." [Device inbox](agents/identity/person-identity/store-data/device-inbox.md)

**Device key** (a `did:key` in a `did:scid` key log, `record_agent_if_listed`): A key that the person's key log lists as one of its devices. When it is an agent's key, the agent then speaks for the person, unless the key has the bot mark. A device without an executor has its own device key. The executor holds device keys only, never the master keys. Example: "The laptop's agent is a device key of the person's identity." [Person identity](agents/identity/person-identity/README.md)

**Device string** (`DeviceString`, `identity.prepareDevice`): The short-lived text, shown also as a QR code, that names a device's signing key, encryption key, random value and identity store. A holder of an identity reads it and sends an offer to the device. Example: "The phone scans the device string of the headless executor." [Joining](agents/identity/person-identity/joining.md)

**Endpoint** (`Endpoint`, `EndpointKind`, `ai_endpoints` table, `ai.addEndpoint`): A model server that the AI service sends requests to, such as Ollama, llama-server, vLLM, OpenAI, Anthropic or a speech server. It holds the URL, the key, the health and the request limits. An AI model names one endpoint. A managed endpoint is one that local AI registers. Example: "`ai.addEndpoint` registers the llama-server at `127.0.0.1:12460`." [AI service](agents/executor/services/ai.md)

**Entanglement proof** (`EntanglementProof`, `entanglement_service`): Two signatures, one in each direction, that link the main agent's DID to another key, such as a device key or a Holochain agent key. Example: "The entanglement proof ties the Holochain agent key to the main agent's DID." [Signing and verification](agents/identity/signing-and-verification.md)

**Event** (`Event` and `Topic` in `events.rs`, `event_specs()`, `events.watch`): A typed message that the executor pushes to each socket that watches its type with `events.watch`. A socket gets it only when its session is in the audience that the publisher names and holds the event's capability; a custody session needs no capability. The key log's `Event` in `ad4m-identity-core` is a different thing. Example: "The socket sends `events.watch` for `flow-state-changed` and then gets that event." [Events](agents/interfaces/events.md)

**Epoch** (`TenantRecord::epoch`, `NodeRequest` epoch): The number the tenant directory raises on every change of where a hosted tenant is placed. A node agent refuses a request with an epoch below the one it holds. Example: "The node refused `ensure` at epoch 3 because it holds epoch 4." [Tenant directory](agents/executor/directory.md)

**Executor** (crate `ad4m-executor`, `rust_executor::run`): The ADAM process that hosts agents, perspectives, language isolates, executor services and the APIs. Example: "The app connects to the executor over the RPC API." [Executor](agents/executor/README.md) — not: ADAM node

**Executor service** (`ai_service/`, `sfu/`, `holochain_service/`, `billing.rs`): A Rust module in the executor that is not a language, such as AI, SFU, Holochain, billing or the runtime service. Example: "The SFU is an executor service." [Executor services](agents/executor/services/README.md)

**Expression** (`Expression<T>`, `create_signed_expression`, `ExpressionProof`, `verify_expression_proof`): Data that an agent signs, in the form `{author, timestamp, data, proof}`. The executor that reads it marks the proof `valid` or `invalid`. Example: "The executor marks the expression's proof `valid`." [Expressions and addresses](languages/expressions/README.md)

**Expression language** (`Capability::ExpressionGet`, `ExpressionCreate`): A language that stores one kind of expression and exports `expressionGet` and usually `expressionCreate`. Example: "The agent language is an expression language for agent profiles." [Other language kinds](languages/other-kinds/README.md)

**Expression URL** (`ExpressionRef::try_from`, `parse_expr_url`): The address of one expression: `<language address or alias>://<expression address>`, a DID, or a `literal:` URL. Example: "`neighbourhood://Qm…` is the expression URL of a neighbourhood expression." [Expressions and addresses](languages/expressions/README.md)

**Flow** (`SHACLFlow`): A state machine that social DNA stores: states, transitions, transition guards and a consensus rule. Example: "The flow moves a task from `todo` to `done`." [Flows](perspectives/social-dna/flows/README.md)

**Flow instance** (`FlowInstance`, `run_flow_spawn_pass`): One run of a flow on one base. The flow spawn pass starts flow instances on the instances that an interpretation run creates. Example: "The flow spawn pass starts a flow instance for each new task." [Flows](perspectives/social-dna/flows/README.md)

**Flow receipt** (`FlowReceipt`): A content-addressed record of a finished flow instance. Any executor checks it by running the fold again. Example: "A verifier outside the neighbourhood checks the flow receipt." [Flow receipts](perspectives/social-dna/flows/receipts.md)

**Fence** (`Fence` in `node/fence.rs`): The node agent's half of its lease: while the lease does not hold, or the directory does not place a tenant on the node, the node refuses the tenant's proxy and `ensure` and kills the tenant's executor with no snapshot. Example: "The paused node woke up, found its lease over and fenced all its tenants." [Tenant directory](agents/executor/directory.md)

**Fold** (`fold`, `fold_read_set`, `ReadSet`, `DerivedState`): The pure function that computes the state of a flow instance. It walks the flow from its first state over the signed proposals, votes, role grants and role revocations. The `fold` of `ad4m-hash-chain` computes chain state and is a different thing. Example: "Every executor runs the fold and gets the same state." [Flow consensus](perspectives/social-dna/flows/consensus.md)

**Gateway** (`ad4m-executor gateway`, `rust-executor/src/gateway/`): The process in front of hosted executors. It reads the instance from the host name (`<instance>.<base domain>`), asks the tenant directory which node runs it, and relays the client's HTTP and WebSocket through that node's proxy; it checks no token of its own, and closes the client's socket with 1012 when the instance moves. Example: "The gateway closed the client's socket with 1012 and the SDK reconnected." [Gateway](agents/executor/gateway.md)

**Grant** (`LiveGrant` in `agent/grants.rs`, table `grants`): The executor's record behind an issued token: the agent it acts as, its capabilities or the operator role, the app that holds it and, from a key login, the bound device key. A token works only while its grant is active and not expired. Example: "The operator revokes the grant, and the token stops working." [App grants](agents/access/app-grants.md)

**Hard-wired class** (`hardwired_class.rs`, `hardwired_sdna/`): A subject class that the executor registers itself from bundled JSON, such as `FlowInstance`, `InterpretationRun` or `AutoProcessor`. Example: "`InterpretationRun` is a hard-wired class." [Social DNA](perspectives/social-dna/README.md)

**Harness** (`ai_service/harness/`, `run_with_tools`): The tool-calling LLM loop that runs agent sessions and AI sessions. Interpretation can use it in place of one prompt. Example: "The harness lets the LLM call MCP tools in a loop." [Interpretation](perspectives/social-dna/interpretation/README.md)

**Hold** (`HoldReason` in `gateway/router.rs`): What the gateway does with a call that finds no node ready (the instance is starting, moving or failed over): it waits, asking the directory again, until the answer or a deadline, then ends the call `429 overloaded`. Example: "The call was held while the tenant moved." [Gateway](agents/executor/gateway.md)

**Holder** (`ad4m-identity-client`): An app that keeps the master key of a person identity and signs with it. Example: "The holder compares the match code and adds the device key." [Person identity](agents/identity/person-identity/README.md)

**Holder fact** (`HolderFact`, `identity.signHolderFact`): A device's own signed word, in its entry of the private record, on whether it keeps the master key of the person identity, and in which vault, with a counter that rises with each new one. A claim to keep a master also carries that master's signature, made once and carried unchanged by later writes. Example: "The rotation sends the new key only where the holder fact says the device kept one." [Private record](agents/identity/person-identity/store-data/private-record.md)

**Holder mark** (`hold_mark`): The write of a device's `holdsMaster` in the private record from what its vault and custody note say. Example: "The holder mark names the vault id of the copy." [Copies](agents/identity/person-identity/master-key/copies.md)

**Holochain service** (`HolochainService`, `HolochainServiceInterface`): The executor service that runs the embedded Holochain conductor behind one actor channel. Example: "Languages call Holochain through the Holochain service." [Holochain service](agents/executor/services/holochain.md)

**Hosted mode** (`wallet_backend = "shared"`, `db_backend = "shared"`, `SharedWallet`, `SharedDb`, `wallet_backend_url`, `db_backend_url`): An executor that reads its wallet, its users and the shared perspective metadata over HTTP from a hosting service. All other tables stay in the executor's own SQLite database. Identifiers keep the word `shared`. Example: "In hosted mode the executor reads its wallet from the hosting service." [Executor data](agents/executor/data.md)

**Identity store** (`identity-store/`, `identity.storeUrl`, `identity.storeKeys`): The shared store of key logs, agent records, device inboxes, private records and request boxes that the agent language reads and writes. The executor accepts a log head only when one of `identity.storeKeys` signed it. Example: "The agent language fetches the key log from the identity store." [Person identity](agents/identity/person-identity/README.md)

**Installing (a language)** (`language_by_ref`, `install_language`, `install_language_from_address`): Getting a bundle by its address, checking its hash, saving it and loading it into a language isolate. Example: "Installing a language checks the bundle's hash against its address." [Installing languages](languages/runtime/installing/README.md)

**Instance** (`perspective.mutate`, MCP `instance_*` tools): A base whose links match the shape of a subject class. The full name is subject instance. Example: "`instance_create` makes an instance of `Message`." [Subject classes](perspectives/social-dna/subject-classes.md)

**Interpretation** (`run_interpretation`, `InterpretationRun`): An executor pass that sends a transcript and the perspective's subject classes to an LLM and writes what the LLM extracts as instances. Each run stores an `InterpretationRun` with the model, prompt version, time and sources. Example: "The interpretation run extracted three tasks from the call transcript." [Interpretation](perspectives/social-dna/interpretation/README.md)

**Interpretation overlay** (`InterpretationOverlay`): A second instance on the same base that records the values the LLM inferred and the run that wrote them. A person uses it to accept or reject those values. Example: "The person accepts the interpretation overlay, and the values go to the real instance." [Interpretation overlay](perspectives/social-dna/interpretation/overlay.md)

**Key log** (`KelCache`, `ad4m-hash-chain/`, `ad4m-identity-core/`): The signed chain of events that defines a `did:scid` identity: its master keys and its device keys. The executor keeps each log it checked and trusts it up to the seq of the last store-signed head. Example: "Removing a device adds an event to the key log." [Person identity](agents/identity/person-identity/README.md)

**Key login** (`user.loginWithKey`, `identity/key_login.rs`, `KeyBinding`): A login with a device key of a person's identity, which mints a grant bound to that key. A key session is a session on such a grant. Example: "The key login of the operator's phone gets the operator role." [Key login](agents/identity/key-login.md)

**Keystore** (`AgentStore.keystore`, `KeystoreEnvelope`): The encrypted form of all wallet keys in `agent.json`. Example: "The operator's passphrase unlocks the keystore." [Wallet and keys](agents/identity/wallet-and-keys.md)

**Language** (`rust-executor/src/languages/`): A JavaScript bundle that runs in its own language isolate. Each language capability it exports adds one job: create and get expressions, commit, sync, render and query links, list peers, or carry telepresence. Example: "The language exports `expressionGet`, so it is an expression language." [Languages](languages/README.md)

**Language address** (`content_hash`, op `hash`): The ID of a language: a CIDv1 (raw codec `0x55`) over the SHA-256 of the bundle text, base32-lower, so it starts with `bafk`. Languages published before the switch keep their legacy `Qmz…` address (`ad4m-legacy-hash-v0`). Example: "Installing checks that the bundle hashes to the language address." [Language addresses](languages/expressions/addresses.md)

**Language capability** (`Capability` in `languages/capability.rs`): One function group that a language exports. The executor detects it once at load, and the presence of the export is the capability. Example: "The language has the capability `PerspectiveCommit`, so the executor can commit to it." [Language interface](languages/runtime/interface.md)

**Language controller** (`LanguageController`): The global registry of loaded languages. Rust code calls a language only through it. Example: "The executor asks the language controller for the agent language." [Language controller](languages/runtime/controller.md)

**Language isolate** (`JsCore::new_for_language`, `LanguageRuntimeHandle`): One Deno worker, on its own OS thread, that runs one language bundle in a sandbox. Example: "Each language runs in its own language isolate." [Language isolates](languages/runtime/isolates.md)

**Language language** (`bootstrap-languages/language-language/`, alias `lang`, `LanguageMeta`): The system language that stores language bundles and their signed language meta: name, address, author and template fields. Example: "Publishing a language stores its bundle in the language language." [Language language](languages/runtime/installing/language-language.md)

**Launcher** (`ui/src-tauri`): The desktop application that embeds the executor, holds the admin credential and shows the operator's UI. No release ships it. Example: "The launcher starts the executor with its admin credential." [Executor](agents/executor/README.md)

**Lease** (`Leases` in `directory/lease.rs`): The time a node agent may serve its tenants after a heartbeat to the tenant directory. The directory counts it from the heartbeat's arrival, the node from its sending. Example: "The node lost its lease, so the directory placed its tenants on the other node." [Tenant directory](agents/executor/directory.md)

**Link** (`Link` in `types/core.rs`): A triple of source, optional predicate and target. Example: "The link `alice://self ad4m://has_post post://1` has a source, a predicate and a target." [Links](perspectives/links/link-expressions.md)

**Link expression** (`LinkExpression`, `DecoratedLinkExpression`): A link that its author signed, with a timestamp, a proof and a link status. Example: "`perspective.get()` returns link expressions." [Links](perspectives/links/link-expressions.md)

**Link language** (`Language::commit`, `Language::sync`): A language that stores and syncs the shared links of one neighbourhood and carries its telepresence. Example: "p-diff-sync is a link language." [Link languages](languages/link-languages/README.md)

**Link language sync status** (`emitSyncStateChange`): The state that a link language reports about its own sync with its peers. The executor uses it to set the perspective state. Example: "p-diff-sync reports `LinkLanguageInstalledButNotSynced` when peer revisions differ." [Link languages](languages/link-languages/README.md)

**Link server** (`link-server/`): A self-hosted Node.js server that stores the links of link-server rooms for the server link language, as sealed batches. Example: "The link server stores the links of 12 link-server rooms." [Link server](languages/link-languages/link-server.md)

**Link verdict** (`LinkVerdict`, `proof.valid`, `ad4m://ontology/linkVerdict`): Whether a link counts: `valid`, `invalid`, `cantCheck` or `flagged`, as the executor derives it from the signature and the signer's key log. Example: "A vote counts only when its link verdict is `valid`." [Link verdicts](perspectives/links/verdicts.md)

**Link-server operator** (`link-server/src/operator.ts`): The person who runs a link server. Example: "The link-server operator lists the rooms in the dashboard." [Link server](languages/link-languages/link-server.md)

**Link-server room** (`/rooms/:roomId/*`, `acl` table in `link-server/src/db.ts`): The link store of one neighbourhood on a link server, named by the `UID` template value. Its first authenticated DID is its admin, and the server checks each request against the room's list of admitted DIDs. The bare word "room" is ambiguous: write "link-server room" or "SFU room". Example: "The first DID that authenticates to an unknown room id creates the link-server room." [Link server](languages/link-languages/link-server.md)

**Link status** (`LinkStatus`): The status of a link: `Shared` when it is committed to the neighbourhood, `Local` when it stays on this executor. Example: "A link with the link status `Local` never leaves this executor." [Local and shared links](perspectives/links/local-and-shared.md)

**Literal expression** (`Literal` in `ad4m-literal`, `literal_encode`, `literal_decode`): A value that its URL holds in full: `literal:string:`, `literal:number:`, `literal:boolean:` or `literal:json:`. Example: "The link's target is the literal expression `literal:string:hello`." [Literal expressions](languages/expressions/literals.md)

**Live query** (`SubscribedQuery`, `perspective.subscribe`, SDK `LiveQuery`): A SPARQL query or model query that the executor runs again after relevant writes. The executor sends each change of the result only to the RPC connection that opened the query. Identifiers and event names keep the word "subscription"; prose says "live query". Example: "The app opens a live query and gets each change of the result." [Live queries](perspectives/querying/live-queries.md)

**Local AI** (`ai_service/local/`, `ai.localInstall`): The AI service part that installs model servers and models on the device, supervises them as child processes and registers them as managed endpoints. It downloads only when the operator asks. Example: "Local AI installs llama-server and registers it as a managed endpoint." [AI service](agents/executor/services/ai.md)

**Local link language** (`bootstrap-languages/local/link-language.js`): A link language with no peers that keeps links in the executor's key-value store. Example: "The tests use the local link language, so no Holochain runs." [Local link language](languages/link-languages/local-link-language.md)

**Local model** (`ai_service/local/`): An AI model that a managed endpoint serves from the device. Example: "The executor sends the prompt to a local model, not to OpenAI." [AI service](agents/executor/services/ai.md)

**Local peers** (`Language::set_local_agents`, `peersSetLocal`): The agents on this executor that use a link language. Example: "The executor sets the local peers when a second local agent joins." [Link languages](languages/link-languages/README.md)

**Locked** (`AgentService::{lock, unlock}`, `AuthError::Locked`): The wallet state in which the keys are encrypted. The executor signs nothing and checks no token until the operator unlocks the wallet. Example: "A locked wallet refuses every token." [Wallet and keys](agents/identity/wallet-and-keys.md)

**Main agent** (`AgentContext::Main`, wallet key `main`): Agent #0 of an executor, which `agent.generate` creates and the operator owns. Example: "The operator acts as the main agent." [Operator and main agent](agents/access/operator-and-main-agent.md)

**Main key** (wallet key `main`, `KEY_NAME_MAIN`): The wallet key of the main agent, which the operator's passphrase unlocks. It is not the master key of an identity in `ad4m-identity-client`, which is a different key that never reaches an executor. Example: "`agent.generate` writes the main key to the wallet." [Wallet and keys](agents/identity/wallet-and-keys.md)

**Managed agent** (`AgentContext::Managed { did }`): An agent other than the main agent that the executor hosts for a user account in multi-user mode. Identifiers and RPC text keep "managed user". Example: "Each signed-up user gets a managed agent." [Managed agents](agents/executor/managed-agents.md) — not: hosted agent

**Master key** (`words::master_key`, `masterIndex`): The key that signs the key log of a person identity. The 12 words derive each master key by its index, and the log names the current one. Example: "A rotation makes the next master key current." [Master key](agents/identity/person-identity/master-key/README.md) — not: main key

**Method guard** (`Guard` in `api/guards.rs`): The rule that each RPC method registers for who may call it. Dispatch checks the method's capability, then this rule, before the handler runs. The word "guard" alone means this. Example: "The method guard `Owns` checks that the session's agent owns the perspective." [Access checks](agents/access/checks.md)

**Model class** (SDK `Ad4mModel`, `@Model` in `core/src/model/decorators.ts`): A TypeScript class whose decorators generate a subject class and whose methods run model queries. Example: "`Message` is a model class, so `Message.findAll()` runs a model query." [Model classes](agents/interfaces/typescript-sdk/model-classes.md)

**Model query** (`execute_model_query`, `ModelQueryInput`, `ModelShape`): A query for the instances of subject classes, which the executor builds from their SHACL shapes and runs. Example: "The model query returns all `Message` instances with `author` equal to Alice." [Model queries](perspectives/querying/model-queries.md)

**Monotonic predicate** (`MONOTONIC_PREDICATES`, `Ending` in `perspectives/monotonic.rs`): A predicate, such as any predicate under `ad4m://flow/` and `ad4m://acceptedBy`, under which no diff removes a `Shared` link. Such a link ends only by its author's tombstone (`is_retractable`), or never (`ad4m://retracted`, `ad4m://monotonic`, `ad4m://flow/role_grant_revoked`). Example: "A peer's diff cannot remove a `Shared` link under `ad4m://acceptedBy`." [Link write path](perspectives/links/write-path.md)

**Multi-user mode** (`enable_multi_user`, `Ad4mDb::get_multi_user_enabled`): The executor setting that lets callers join as tenants with a key from their own key log, each served by a managed agent. Example: "In multi-user mode, a caller joins with `host.join` and gets a managed agent." [Managed agents](agents/executor/managed-agents.md)

**Neighbourhood** (`Neighbourhood`, `rust-executor/src/neighbourhoods.rs`): A perspective that agents share through a link language, published at a `neighbourhood://` URL. Example: "Bob joins the neighbourhood with its `neighbourhood://` URL." [Neighbourhoods](perspectives/neighbourhoods/README.md)

**Neighbourhood creator** (author of the neighbourhood expression): The agent who signed a neighbourhood expression. The call policy trusts only the links of this agent. Example: "Only the neighbourhood creator can set the call policy." [SFU](agents/executor/services/sfu.md)

**Neighbourhood expression** (`NeighbourhoodExpression`, `DecoratedNeighbourhoodExpression`, `bootstrap-languages/neighbourhood-language/`): The signed `Neighbourhood { link_language, meta }` that the system language with the alias `neighbourhood` stores. Example: "Publishing stores the neighbourhood expression and gives its URL." [Neighbourhood and perspective languages](languages/other-kinds/neighbourhood-and-perspective-languages.md)

**Network**: What one language defines: the DHT, link server or store that the language's copies sync over. A network is not a deployment; for that, see Universe. Example: "p-diff-sync gives each neighbourhood its own network." [Link languages](languages/link-languages/README.md)

**Node agent** (`ad4m-executor node`, `rust-executor/src/node/`, `NodeRequest`): The process that supervises one executor process per hosted instance on one machine ("tenant" in its requests and code; a person in an instance is another thing): it limits, restarts and unlocks them, and proxies client connections to them. An instance never suspends. Example: "The node agent unlocked the instance with the passphrase it derives from its node secret." [Node agent](agents/executor/node-agent.md)

**Notification** (`notification_check_loop`, `runtime_service/notification_access.rs`): A SPARQL trigger that an app registers. The executor sends each new match to the owner's events and to an optional webhook. Example: "The app registers a notification for each new mention." [Live queries](perspectives/querying/live-queries.md)

**Operator** (`Principal::Operator`): The administrator role of the executor, which the caller who presents the admin credential holds, and so does a key login of the operator record's identity. On an executor with no admin credential, a caller with no token on a loopback listener holds it. The operator is not an agent and acts as the main agent. Example: "Only the operator can start multi-user mode." [Operator and main agent](agents/access/operator-and-main-agent.md)

**Operator record** (`record_operator_at_init`, `operator_record`, `first_link_check`): The `did:scid` that `ad4m-executor init --operator`, or the accepted first join of a desktop executor, records as the operator's identity. The main agent's first link to an identity must go to it, and a key login with it gets the operator role. Example: "The main agent can join only the identity the operator record names." [Person identity](agents/identity/person-identity/README.md)

**Owner** (`PerspectiveHandle.owners`, `is_owned_by`): An agent whose DID is in the `owners` list of a perspective, which lets the agent reach that perspective. Agents of one executor that join the same neighbourhood share one perspective as its owners. Example: "Alice and Bob are owners of the shared perspective on this executor." [Access checks](agents/access/checks.md)

**Oxigraph store** (`SparqlStore` in `perspectives/sparql_store.rs`, `make_reifier_iri`): The store that holds all links of one perspective, on RocksDB. For each link, a reifier holds the author, timestamp, proof, verdict and link status. Example: "The Oxigraph store keeps the link's proof on its reifier." [Oxigraph store](perspectives/links/oxigraph-store.md) — not: SPARQL store

**Person identity** (`did:scid:coasys:1`, `rust-executor/src/identity/`): A person's DID, defined by a key log that the person's master keys sign (a device key signs only its own `unlink`). Agents whose keys the log lists as devices speak for the person, except bots. Example: "The laptop's agent and the phone speak for one person identity." [Person identity](agents/identity/person-identity/README.md)

**Person profile** (`IdentityService::publish_person_profile` in `identity/person.rs`): The agent record published under a person's `did:scid`, signed by one of its device keys. A device agent's profile publish writes it too. Example: "The phone's new name shows on the person profile." [Person identity](agents/identity/person-identity/README.md)

**Perspective** (`PerspectiveInstance`, `PerspectiveHandle`): A graph of signed links that the executor stores for one or more owners. Example: "Alice's perspective holds her notes as links." [Perspectives](perspectives/README.md)

**Perspective diff** (`PerspectiveDiff`, `DecoratedPerspectiveDiff`): A set of link additions and link removals. Example: "A batch commit sends one perspective diff to the link language." [Links and store](perspectives/links/README.md)

**Perspective diff sync** (`bootstrap-languages/p-diff-sync/`): The Holochain link language that syncs perspective diffs as a revision graph. Only its scribe makes merge commits. Short form: p-diff-sync. Example: "p-diff-sync syncs the neighbourhood over Holochain." [Perspective diff sync](languages/link-languages/perspective-diff-sync.md)

**Perspective state** (`PerspectiveState`): The stage that a perspective has reached with its neighbourhood: `Private`, `NeighbourhoodCreationInitiated`, `NeighbourhoodJoinInitiated`, `LinkLanguageFailedToInstall`, `LinkLanguageInstalledButNotSynced` or `Synced`. It is not the link language sync status, which is one input to it. Example: "The perspective state is `Synced` after each good `sync()`." [Neighbourhood sync](perspectives/neighbourhoods/sync.md)

**Placer** (`directory/placer.rs`): The part of the tenant directory that picks the node for an instance: the node with the most free memory. Example: "The placer put the tenant on the node with 3 GiB free." [Tenant directory](agents/executor/directory.md)

**Prefix table** (`types/prefixes.rs`, `PREFIXES`): The fixed short forms that the executor expands to full IRIs. Example: "The prefix table expands `rdf:type` before the link is signed." [Links](perspectives/links/link-expressions.md)

**Principal** (`Principal` in `agent/session.rs`, `anonymous_capabilities`): The kind of caller behind a session: operator, agent, custody service or anonymous. An anonymous caller can only request a capability and, in multi-user mode, sign up or log in. Example: "The principal of this session is an agent." [Sessions](agents/access/sessions.md)

**Private record** (`PrivateRecord`, `SealedRecord`): The encrypted record in the identity store that describes the devices of a person identity, one per identity. Example: "The app reads the device names from the private record." [Private record](agents/identity/person-identity/store-data/private-record.md)

**Publishing (a language)** (`publish_language`, `apply_template`): Storing a bundle and its signed language meta in the language language. Example: "Publishing the language gives its address." [Installing languages](languages/runtime/installing/README.md)

**Publishing (a neighbourhood)** (`neighbourhood.publish`, `neighbourhood_publish_from_perspective_with_context`): Storing a neighbourhood expression for a perspective and recording its URL on that perspective. The perspective is then a neighbourhood. Example: "`neighbourhood.publish` turns Alice's perspective into a neighbourhood." [Publishing and joining](perspectives/neighbourhoods/publishing-and-joining.md)

**Record receipt** (`RecordReceipt`): The identity store's signed statement that it accepted one version of a private record at a seq of the key log (with the hash of the event there) and at a store time. Example: "The reader checks the record receipt before it opens the record." [Private record](agents/identity/person-identity/store-data/private-record.md)

**Recovery key** (`words::recovery_secret`, `RecoveryAttestation`): The X25519 key that derives from the 12 words and opens a private record that is sealed to it. It counts only with an attestation by the current master key. Example: "The restoring app opens the private record with the recovery key." [Private record](agents/identity/person-identity/store-data/private-record.md)

**Remote peers** (`Language::others`, `peersRemote`): The other agents that a link language reports. Example: "`peersRemote` returns `[]` in the local link language." [Link languages](languages/link-languages/README.md)

**Request box** (`DeviceRequestBody`): The place in the identity store where a device of a person identity leaves short requests for the holders of its keys. Example: "The phone leaves a `confirm-revoke` in the request box." [Request box](agents/identity/person-identity/store-data/request-box.md)

**Restore** (`RestoreFlow`): The flow that gets a person identity back on a computer from its 12 words. It rotates the master key, revokes the device keys that the person picks and links the computer. Example: "The person runs a restore after the loss of every device." [Restore](agents/identity/person-identity/master-key/restore.md)

**Revision** (`Language::current_revision`): The ID of the current state of a link language, such as a diff-entry hash in p-diff-sync or the XOR of the active link hashes on a link server. Example: "Two link-server rooms with the same links have the same revision." [Link languages](languages/link-languages/README.md)

**Rotation** (`rotate`, `Op::Rotate`): The key-log event, signed by the next master key, that replaces the current master key. It can also unlink device keys. Example: "The rotation unlinks the lost phone." [Rotation](agents/identity/person-identity/master-key/rotation.md)

**RPC API** (`rust-executor/src/api/ws_rpc.rs`, `HandlerMap`): The executor's WebSocket at `/api/v1/ws`, which carries method calls, events and live-query updates. Example: "The SDK calls `perspective.get` over the RPC API." [RPC API](agents/interfaces/rpc-api.md)

**Runtime service** (`RuntimeService`, `rust-executor/src/runtime_service/`, `runtime.*` RPC, `known_link_languages` table): The executor service that holds the bootstrap seed and the lists of trusted agents, known link languages and friends. Its `runtime.*` calls also cover notifications, export, import and quit. Example: "The runtime service lists the trusted agents." [Executor services](agents/executor/services/README.md)

**Scribe** (`bootstrap-languages/p-diff-sync/`): In p-diff-sync, the one agent that makes merge commits: the one with the lowest DID among the peers it sees and itself. Example: "Each agent computes the scribe from the peers it sees." [Perspective diff sync](languages/link-languages/perspective-diff-sync.md)

**Server link language** (`bootstrap-languages/server-link-language/`, `src/encryption.ts`): The link language that syncs through a link server and encrypts links end to end. Each link-server room has an AES-256-GCM room key, which the language seals to the DID of each member. Example: "The server link language seals the room key to each member's DID." [Server link language](languages/link-languages/server-link-language.md)

**Service kit** (`rust-executor/src/svc_kit/`): The small set of parts that the callers of the hosted-executor services share: a call with a deadline, the errors a caller sees, retry with backoff and caller tokens. Example: "The directory client sends its heartbeat through the service kit." [Tenant directory](agents/executor/directory.md)

**Session** (`Session` in `agent/session.rs`): The identity of a connection: a principal, its capabilities and its grant. The executor checks it again on each request and each event. The SDK's call object `Session` in `core/src/neighbourhood/Session.ts` is a call, and an MCP session holds one session. Example: "The executor opens a session from the token on each socket." [Sessions](agents/access/sessions.md)

**SFU room** (`SfuRoom`): One call on the executor's SFU, keyed by neighbourhood URL and room name. The bare word "room" is ambiguous: write "SFU room" or "link-server room". Example: "`sfu.callJoin` puts the caller in the SFU room." [SFU](agents/executor/services/sfu.md)

**Sign-in key** (`KeyLife::SignIn`, `kind: "sign-in"`, `coasys:signIn`): A key that the person's key log lists with the sign-in mark. It only proves that the person is here: it signs logins and store requests, and nothing else it signs counts as the person's. The executor admits it for a web login only. Example: "A linked browser holds a sign-in key." [Person identity](agents/identity/person-identity/README.md) — not: browser key

**Signal** (`PerspectiveInstance::send_signal`, `neighbourhood.sendSignal`): A signed payload that the link language sends to one agent of a neighbourhood and does not store. A Holochain signal is a different thing ([Holochain service](agents/executor/services/holochain.md)). Example: "Alice sends Bob a signal with an offer for the call." [Presence and signals](perspectives/neighbourhoods/presence-and-signals.md)

**Social DNA (SDNA)** (`register_shapes`, `shape_links`): The subject class and flow definitions that a perspective stores as shared links. Example: "`register_shapes` stores a subject class in the perspective." [Social DNA](perspectives/social-dna/README.md)

**Space shard** (`rust-executor/src/shard/`, `directory_shards`, `Mover`): One local perspective that a hosted fleet places and moves on its own: its store folder, its handle row and its owner rows. Example: "The directory records that the shard `p1` lives on `acme-b`." [Space shards](agents/executor/space-shards.md)

**Staged key** (`Vault::stage_master`): A master key that the vault holds for a rotation before the key log names it. It signs nothing from the vault until the vault promotes it. Example: "The flow stores the staged key before it publishes the rotation." [Master key](agents/identity/person-identity/master-key/README.md)

**Subject class** (`SHACLShape`, `parse_shacl_to_links`): A named SHACL shape with actions, which a perspective stores, keyed by its target class IRI. Use "model class" for the SDK side. Example: "The perspective stores the subject class `Message`." [Subject classes](perspectives/social-dna/subject-classes.md)

**System language** (`is_system_language`, `SystemLanguageAddresses`): A language that the bootstrap seed or the known link languages name. The executor loads it with extra file access. Example: "The language language is a system language." [Bootstrap languages](languages/runtime/bootstrap-languages.md) — not: core language

**Telepresence** (`has_telepresence_adapter`, `Language::set_online_status`, `send_signal`, `send_broadcast`): The part of a neighbourhood that no executor stores: online status, signals and broadcasts. The link language carries it. Example: "Telepresence carries the online status of each member." [Presence and signals](perspectives/neighbourhoods/presence-and-signals.md)

**Templated language** (`language_apply_template_on_source`, `//!@ad4m-template-variable`, `apply_template_data`): A language that the executor makes from a source language by replacing the constants that a template comment marks. Its language meta records `templateAppliedParams` and `templateSourceLanguageAddress`. Example: "The templated language has the `UID` of its neighbourhood." [Language trust and templates](languages/runtime/installing/trust-and-templates.md)

**Tenant** (`TenantState`, `host.join`): A person whose identity a multi-user executor serves as one of its devices, through a managed agent. The host's sign-up policy alone decides who may join. Example: "A tenant leaves with `keepData` and joins again onto the same data." [Tenants](agents/executor/tenants.md)

**Tenant directory** (`ad4m-executor directory`, `rust-executor/src/directory/`, `DirectoryRequest`): The process that says which node agent runs which hosted tenant. It holds a lease for each node and an epoch for each tenant. Example: "The gateway asks the tenant directory where `acme` runs." [Tenant directory](agents/executor/directory.md)

**Tenant move** (`directory/mover.rs`, `MoveTenant`): The directory's transition that takes a hosted tenant from one node agent to another: mark, drain, snapshot, restore, cut over, clean up. Example: "The move finished when the target answered a call, and only then did the source delete its copy." [Tenant move](agents/executor/tenant-move.md)

**Tombstone** (`ad4m://retracted`, `retraction_for`, `retraction_effects`): A signed link `<source> ad4m://retracted literal:string:<signature>` with which the author of a `Shared` link under a monotonic predicate ends that link. Each executor removes the named link from its store and stores no later copy of it. "Removal" is the local act of deleting a link; a tombstone is the signed link that other executors apply. Example: "The author's tombstone ends the accepted link on every executor." [Flows](perspectives/social-dna/flows/README.md)

**Tool bundle** (`tool_bundles/`, `BundleSandbox`, `tool_bundles::builtin`): The JavaScript of an app's agent tools, which the executor runs in a sandbox isolate with no access to the executor. The executor compiles in one tool bundle, WE's, behind `template_read` and `template_update`. Example: "The tool bundle runs `template_read` in a sandbox isolate." [MCP server](agents/interfaces/mcp-server.md)

**Transition guard** (`requires` on `FlowState`): A model query on a flow state. The executor proposes a transition into that state only when the query matches. Example: "The transition guard needs a `Deliverable` instance in the scope." [Flow spawn and transition guards](perspectives/social-dna/flows/spawn-and-guards.md)

**Transition proposal** (`FlowTransitionProposal`): A set of signed links that proposes to move a flow instance to a state and carries the votes on it. Example: "Two DIDs voted on the transition proposal." [Flow consensus](perspectives/social-dna/flows/consensus.md)

**Trusted agent** (`RuntimeService::get_trusted_agents`): A DID whose languages this executor installs with no template check. The list holds the seed's agents, the main agent and the agents in the database. Example: "The executor installs the language with no template check because its author is a trusted agent." [Language trust and templates](languages/runtime/installing/trust-and-templates.md)

**Trusted seq** (`KelCache::trusted`): The seq of the last key-log head that one of `identity.storeKeys` signed and the executor accepted. The executor checks device keys against the log up to this seq, not against a newer event it has not accepted. Example: "The new device key signs only after the trusted seq reaches its event." [Person identity](agents/identity/person-identity/README.md)

**Type index** (`type_index.rs`, `ad4m://derived/shared`, `ad4m://derived/all`): The derived `rdf:type` triples that the executor keeps for the instances of subject classes. Example: "The model query reads membership from the type index." [Type index](perspectives/querying/type-index.md)

**TypeScript SDK** (`@coasys/ad4m`, `core/`, `Ad4mClient`, `ApiClient`): The TypeScript client of the RPC API, with the shared types and the model class decorators. Example: "The app uses `Ad4mClient` from the TypeScript SDK." [TypeScript SDK](agents/interfaces/typescript-sdk/README.md)

**Universe** (`universes.json`, `seeds/<universe>.json`, `seeds/default-universe.txt`, `--universe`, `AD4M_UNIVERSE`, `Universe` in `ad4m-ldk`, `UniverseDescriptor`, `runtime.info.universe`, `bootstrap-languages/universe-build.ts`): One deployment's own set of bootstrap languages and public services (`development`, `staging`, `production`, `local`). A hashed bootstrap seed defines it. Each universe builds its languages with its own service URLs and name (the build banner and the DNA `network_seed`), so its language hashes are its own. It also has its own data folder, custody keys and stores. Universes share no language and see nothing of each other. Example: "The dev build runs in the development universe." [Universes](agents/executor/universes.md)

**User account** (`users` table, `user_management.rs`): The login record of a managed agent: its DID, and an email and password hash only for an account older than the key route. Example: "A tenant's user account has no email." [Managed agents](agents/executor/managed-agents.md)

**User cell** (`UserCells`, `user_app_id`, app id `<app id>@<did>`): A managed agent's own copy of a language's Holochain app, installed from the main app's payload under the agent's own key for that language on its first call. It has the main cell's DNA hash, so it joins the same network, and it writes and signs as the managed agent. System languages have no user cells. Example: "The user's zome call goes to its user cell, not to the main agent's cell." [Holochain service](agents/executor/services/holochain.md)

**User token** (`generate_user_jwt`): A JWT that the executor issues at a key login, with the DID of a managed agent as its `sub`. Its grant holds the default user capabilities. Example: "`user.loginWithKey` returns the user token." [Managed agents](agents/executor/managed-agents.md) — not: user JWT, login JWT

**Vault** (`Vault`): The place where a holder keeps its master keys, its retry list of master-key sends, the highest private record marks that it accepted from a read or a write, the seq and event hash of the highest log head at which it used a master key and a master-signed event that no log showed yet, with whether its publish was refused. For each person identity it keeps at most one kept key and one staged key, a vault id and custody notes. Example: "The device stores the master key in its vault." [Master key](agents/identity/person-identity/master-key/README.md)

**Vault id** (`VaultId`, `Vault::vault_id`): The random value that names one physical vault for one person identity. A private record entry that holds the master key names it, so copies are counted by vault. Example: "Two apps on one vault have the same vault id." [Copies](agents/identity/person-identity/master-key/copies.md)

**ViaStore** (`ad4m-identity-client/src/store.rs`): The part of the client library that answers the `identity.*` calls from the identity store, for a device without an executor. Example: "The phone runs the take flow through ViaStore." [ViaStore](agents/identity/person-identity/client-flows/via-store.md)

**Vouch note** (`VouchNote`, table `notes`, `vouched` on a log page): The statement that the identity services signed after they checked one email address for one identity. The identity store keeps at most one beside a log, and a reader checks it under the service key. Example: "The log page has a vouch note, so `vouched` is true." [Admission](agents/identity/person-identity/admission.md)

**Wallet** (`WalletBackend`, `LocalWallet`, `SharedWallet`): The executor's store of all its Ed25519 keys, by name, which the operator's passphrase locks. The keystore is its encrypted form in a file. Example: "The wallet holds the main key and the key of each managed agent." [Wallet and keys](agents/identity/wallet-and-keys.md)

**Web executor** (`lib_wasm.rs`, `web-executor/`, `target_arch = "wasm32"`): The wasm32 build of the executor crate, with in-process JS entry points. On that target `lib.rs` includes `lib_wasm.rs`. It compiles the agent, the perspectives, the database and the wallet from their native source, and stubs the modules that do not build for wasm32. The database, the link stores and the agent file stay in memory. `boot` opens an operator session with an empty token on a loopback listener. Example: "The web executor spawns tasks on the JS event loop." [Web executor](agents/executor/web/README.md)
