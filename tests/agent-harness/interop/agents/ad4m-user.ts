/**
 * Shared A2 helper — give a harness the executor's operator identity and verify what
 * it created, over the executor's MCP surface. Used by the Hermes and Sovereign A2
 * verify scripts and the A4/A5 Sovereign ones.
 *
 * A multi-user executor has no email and password sign-up: a person signs in with a
 * key from their key log, which a pod of containers does not have. The harness acts
 * as the executor's operator, whose credential is the bearer token and whose agent is
 * the executor's main agent.
 *
 *   provision <base>                  -> prints  JWT=<operator credential>  and  DID=<did>
 *   check     <base> <token> <name>   -> prints  PERSP=found|missing  and  DID=<did>
 *
 * `base` is the executor's MCP URL (e.g. http://127.0.0.1:14420). Admin credential
 * from A2_ADMIN / A2H_ADMIN (default windtunnel-admin). Uses the harness's real
 * MCP client.
 */
import { McpClient } from "../../src/mcp-client.ts";

const ADMIN = process.env.A2_ADMIN || process.env.A2H_ADMIN || "windtunnel-admin";

function pick(o: any, ...keys: string[]): string {
  if (typeof o === "string") return o;
  for (const k of keys) if (o && typeof o[k] === "string") return o[k];
  return "";
}

(async () => {
  const [, , action, base, ...rest] = process.argv;

  if (action === "provision") {
    const admin = new McpClient(base, ADMIN);
    await admin.initialize("a2");
    const did = pick(await admin.callToolJson("get_my_did", {}), "did", "result");
    if (!did.startsWith("did:key:")) {
      console.error("[a2] no DID from get_my_did:", did.slice(0, 200));
      process.exit(1);
    }
    console.log("JWT=" + ADMIN);
    console.log("DID=" + did);
  } else if (action === "check") {
    const [userJwt, name] = rest;
    const user = new McpClient(base, userJwt);
    await user.initialize("a2-c");
    const list = await user.callToolJson("list_perspectives", {});
    console.log("PERSP=" + (JSON.stringify(list).includes(name) ? "found" : "missing"));
    console.log("DID=" + pick(await user.callToolJson("get_my_did", {}), "did", "result"));
  } else {
    console.error("usage: ad4m-user.ts provision <base> | check <base> <token> <name>");
    process.exit(2);
  }
})().catch((e) => {
  console.error("[a2] FATAL", e?.stack || e);
  process.exit(2);
});
