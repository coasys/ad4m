// The Worker: the relay login (`relay-login.js`) with the membrane check and the TURN credential of
// `@coasys/identity-wasm`, the same Rust code the identity store and the executor use. Build the package
// before `wrangler deploy` or `wrangler dev`: `pnpm --filter @coasys/identity-wasm build`.
import { initSync, turnCredential, verifyMembrane } from '../../identity-wasm/pkg/identity.js';
import wasm from '../../identity-wasm/pkg/identity_bg.wasm';
import { createRelayLogin } from './relay-login.js';

initSync({ module: wasm });

export default createRelayLogin(verifyMembrane, turnCredential);
