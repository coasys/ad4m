// The Worker: the gateway (`gateway.js`) with the membrane check of `@coasys/identity-wasm`, the same
// Rust code the identity store and the link server use. Build the package before `wrangler deploy` or
// `wrangler dev`: `pnpm --filter @coasys/identity-wasm build`.
import { initSync, verifyMembrane } from '../../identity-wasm/pkg/identity.js';
import wasm from '../../identity-wasm/pkg/identity_bg.wasm';
import { createGateway } from './gateway.js';

initSync({ module: wasm });

export default createGateway(verifyMembrane);
