import { Ad4mClient } from "@coasys/ad4m";
import { useState } from "react";

// The executor serves this page on its own loopback HTTP port, so its RPC is on the same host,
// over plain HTTP. Its port is 12000 (the old Connect's default) unless the page names another
// (`?port=12345`), for an executor started with another `--port`. The token stays in memory:
// reloading the page asks the person to approve again.
function executorUrl(): string {
  const port = new URLSearchParams(window.location.search).get("port");
  const valid =
    port !== null &&
    /^\d{1,5}$/.test(port) &&
    Number(port) > 0 &&
    Number(port) < 65536;
  return `http://${window.location.hostname}:${valid ? port : "12000"}`;
}
const EXECUTOR_URL = executorUrl();

const AUTH_INFO = {
  appName: "ADAM 🔗 Web3",
  appDesc: "This is a builtin app to connect ADAM Agents with Web3 wallets.",
  appDomain: "ad4m.dev",
  appIconPath: "https://icons.getbootstrap.com/assets/icons/wallet.svg",
  capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
};

export function useAdamConnect() {
  const [client, setClient] = useState<Ad4mClient | null>(null);
  const [requestId, setRequestId] = useState<string | null>(null);
  const [hasConnectionError, setConnectionError] = useState(false);
  const [isConnected, setIsConnected] = useState(false);

  // Asks the executor for a capability. The operator approves it and reads the
  // six-digit code, which the person types into `verifyCode`.
  async function connect() {
    try {
      setConnectionError(false);
      const anonymous = new Ad4mClient(EXECUTOR_URL);
      try {
        setRequestId(await anonymous.agent.requestCapability(AUTH_INFO));
      } finally {
        anonymous.close();
      }
    } catch (e: any) {
      setConnectionError(true);
    }
  }

  async function verifyCode(code: string) {
    if (!requestId) return;
    try {
      const anonymous = new Ad4mClient(EXECUTOR_URL);
      let token: string;
      try {
        token = await anonymous.agent.generateJwt(requestId, code);
      } finally {
        anonymous.close();
      }
      setClient(new Ad4mClient(EXECUTOR_URL, token));
      setRequestId(null);
      setIsConnected(true);
    } catch (e: any) {
      setConnectionError(true);
    }
  }

  return {
    connect,
    client,
    hasConnectionError,
    verificationRequired: requestId !== null,
    verifyCode,
    isConnected,
  };
}
