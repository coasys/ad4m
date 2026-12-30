// The relay-login service (`relay-login/`, the real Worker under `wrangler dev`) for a suite that
// needs a relay login: it answers a TURN login to a request with a membrane that the given identity
// store signed. Needs the wrangler of the package (`pnpm --filter relay-login install`) and the
// built `identity-wasm` package; `stack.mjs` of the local universe starts it and builds what is
// missing.
import path from "path";
import { REPO_ROOT, type IdentityStore } from "./identity";
import { getFreePorts, registerPorts, deregisterPorts } from "./ports.js";

const STACK = path.join(REPO_ROOT, "scripts", "local-universe", "stack.mjs");

/** The relay a relay-login service hands identities with a pass: its URLs and coturn's `static-auth-secret`. */
export interface TurnRelay {
    urls: string[];
    secret: string;
}

export class RelayLogin {
    private constructor(
        /** The base URL a seed names as its `relayLogin`. */
        readonly url: string,
        private readonly port: number,
        private readonly service: { stop(): Promise<void> },
    ) {}

    /** Starts the Worker with `relay` as its relay, for the pass of `store`. `dir` holds its state and logs. */
    static async start(dir: string, store: IdentityStore, relay: TurnRelay): Promise<RelayLogin> {
        const stack = await import(STACK);
        const [port] = await getFreePorts(1);
        registerPorts([port]);
        try {
            const ctx = stack.createContext({
                stateDir: dir,
                skip: ["hosting-index", "identity-services-worker", "identity-site", "captcha-page"],
                ports: { "relay-login": port },
                log: () => {},
            });
            ctx.running.store = { url: store.url, key: store.key };
            const service = await stack.startRelayLogin(ctx, { TURN_URLS: relay.urls.join(","), TURN_SECRET: relay.secret });
            return new RelayLogin(`http://127.0.0.1:${port}`, port, service);
        } catch (error) {
            deregisterPorts([port]);
            throw error;
        }
    }

    async stop(): Promise<void> {
        await this.service.stop().catch(() => {});
        deregisterPorts([this.port]);
    }
}
