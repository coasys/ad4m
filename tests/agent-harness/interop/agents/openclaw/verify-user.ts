/**
 * A2 assertion helper: confirm the executor's agent answers an MCP session.
 *
 * A multi-user executor has no email and password sign-up, so the assistant acts as the
 * executor's operator: it holds the admin credential as its bearer token. Acting with that
 * credential, this checks get_my_did + auth_status. Exits 0 on a verified identity, 1
 * otherwise. Used by verify-a2-openclaw.sh after the OpenClaw assistant runs its onboarding
 * turn.
 *
 * Usage: tsx verify-user.ts <mcpBaseUrl> [expectedDid]
 *   The admin credential comes from A2_ADMIN (default windtunnel-admin). With expectedDid, the
 *   DID the executor reports must be that one.
 */
import { McpClient } from "../../../src/mcp-client.ts";

const [, , base, expectedDid] = process.argv;
if (!base) {
  console.error("usage: verify-user.ts <mcpBaseUrl> [expectedDid]");
  process.exit(2);
}

const admin = process.env.A2_ADMIN || process.env.A2H_ADMIN || "windtunnel-admin";
const operator = new McpClient(base, admin);
await operator.initialize("a2-verify-user");
const did = await operator.callToolJson("get_my_did", {});
const auth = await operator.callToolJson("auth_status", {});
const ok =
  typeof did === "string" &&
  did.startsWith("did:key:") &&
  (!expectedDid || did === expectedDid) &&
  auth?.authenticated === true;

console.log(`  identity: did=${did} authed=${auth?.authenticated} caps=${auth?.has_capabilities}`);
if (!ok) {
  console.error("  FAIL: identity not verified");
  process.exit(1);
}
console.log("  PASS: the assistant's ADAM agent verified on the executor");
process.exit(0);
