import React, { useCallback, useContext, useEffect, useRef, useState } from "react";
import { invoke } from "@tauri-apps/api/core";
import { open as dialogOpen } from "@tauri-apps/plugin-dialog";
import { Ad4minContext } from "../context/Ad4minContext";
import { cardStyle, listStyle } from "./styles";
import Wallet, { HotLogo } from "./Wallet";
import type { UserStatistics } from "@coasys/ad4m";

type JoinStatus = "none" | "joining" | "done" | "error";

// Uncontrolled price input that only commits value on blur/Enter
const PriceInput = ({ initialValue, placeholder, style, onCommit }: {
  initialValue: number;
  placeholder: string;
  style: React.CSSProperties;
  onCommit: (val: string) => void;
}) => {
  const [local, setLocal] = React.useState(initialValue != null ? String(initialValue) : "");
  const isEditing = React.useRef(false);
  // Update local when initialValue changes externally (but not while user is editing)
  React.useEffect(() => {
    if (!isEditing.current && initialValue != null) {
      setLocal(String(initialValue));
    }
  }, [initialValue]);
  return (
    <input
      type="text"
      inputMode="decimal"
      value={local}
      onFocus={() => { isEditing.current = true; }}
      onChange={(e) => setLocal(e.target.value)}
      onBlur={() => { isEditing.current = false; onCommit(local); }}
      onKeyDown={(e) => { if (e.key === "Enter") { (e.target as HTMLInputElement).blur(); } }}
      placeholder={placeholder}
      style={style}
    />
  );
};

// Extracted outside the component to avoid remounting on every parent re-render
const ExpandableSection = ({
  title,
  expanded,
  onToggle,
  children,
  badge,
}: {
  title: string;
  expanded: boolean;
  onToggle: () => void;
  children: React.ReactNode;
  badge?: React.ReactNode;
}) => (
  <div style={{ margin: "16px 0" }}>
    <div
      onClick={onToggle}
      style={{
        display: "flex",
        alignItems: "center",
        gap: "8px",
        cursor: "pointer",
        padding: "8px 0",
        userSelect: "none",
      }}
    >
      <j-icon
        name={expanded ? "chevron-down" : "chevron-right"}
        size="sm"
      ></j-icon>
      <span style={{ fontSize: "16px", fontWeight: 600, flex: 1 }}>
        {title}
      </span>
      {badge}
    </div>
    {expanded && (
      <div style={{ padding: "12px 0 0 24px" }}>{children}</div>
    )}
  </div>
);

const Hosting = () => {
  const {
    state: { client, multiUserEnabled, freeHostingEnabled },
    methods: { setMultiUserEnabled, setFreeHostingEnabled },
  } = useContext(Ad4minContext);

  // ---- Users state ----
  const [users, setUsers] = useState<UserStatistics[]>([]);
  const [usersLoading, setUsersLoading] = useState(true);
  const usersFirstLoadDone = useRef(false);
  const isFetchingUsers = useRef(false);
  const [creditAmounts, setCreditAmounts] = useState<Record<string, string>>(
    {},
  );
  const [actionLoading, setActionLoading] = useState<Record<string, boolean>>(
    {},
  );
  const [userLogOpen, setUserLogOpen] = useState<string | null>(null);
const [userLogs, setUserLogs] = useState<Record<string, { entries: any[]; loading: boolean; unavailable?: boolean; _token?: number }>>({});

  // ---- Unyt joining and rates state ----
  const [unytEmail, setUnytEmail] = useState("");
  const [rates, setRates] = useState(
    '[{"description": "link write", "priceInHOT": 0.25}]',
  );
  const [statusMessage, setStatusMessage] = useState<{
    type: "success" | "error" | "info";
    message: string;
  } | null>(null);
  const [savingRates, setSavingRates] = useState(false);

  // Auto-clear status messages after 5 seconds
  useEffect(() => {
    if (!statusMessage) return;
    const timer = setTimeout(() => setStatusMessage(null), 5000);
    return () => clearTimeout(timer);
  }, [statusMessage]);
  const [joinStatus, setJoinStatus] = useState<JoinStatus>("none");
  const [joinError, setJoinError] = useState<string | null>(null);
  const [unytDnaInstalled, setUnytDnaInstalled] = useState(false);
  const [unytInstallError, setUnytInstallError] = useState<string | null>(null);

  // ---- AI Models state ----
  const [aiModels, setAiModels] = useState<any[]>([]);

  // ---- TLS state ----
  const [tlsConfig, setTlsConfig] = useState<{
    enabled: boolean;
    cert_file_path: string;
    key_file_path: string;
    tls_port: number | null;
  } | null>(null);
  const [tlsChanged, setTlsChanged] = useState(false);
  const [certPathError, setCertPathError] = useState("");
  const [keyPathError, setKeyPathError] = useState("");
  const [tlsValidationErrors, setTlsValidationErrors] = useState<string[]>([]);

  // ---- UI state ----
  const [activeTab, setActiveTab] = useState<"users" | "settings">("settings");
  const [pricingExpanded, setPricingExpanded] = useState(true);
  const [tlsExpanded, setTlsExpanded] = useState(false);
  const [setupInfoExpanded, setSetupInfoExpanded] = useState(false);
  const prevMultiUserEnabled = useRef(multiUserEnabled);

  // Auto-expand setup info when multi-user is first enabled, then auto-collapse
  useEffect(() => {
    if (multiUserEnabled && !prevMultiUserEnabled.current) {
      setSetupInfoExpanded(true);
      const timer = setTimeout(() => setSetupInfoExpanded(false), 10000);
      return () => clearTimeout(timer);
    }
    prevMultiUserEnabled.current = multiUserEnabled;
  }, [multiUserEnabled]);

  // ---- Unyt joining and rates ----

  // The executor asks the universe's identity services for its Unyt provision with its main
  // agent's membrane, for the Coasys ID vouched with this email, then installs the Unyt DNA in
  // the background (polled below).
  const joinUnyt = async () => {
    if (!client) return;
    const email = unytEmail.trim();
    if (!email) {
      setJoinError("Enter the email your Coasys ID was vouched with.");
      setJoinStatus("error");
      return;
    }
    setJoinStatus("joining");
    setJoinError(null);
    setUnytInstallError(null);
    try {
      await client.runtime.unytJoin(email);
      setJoinStatus("done");
    } catch (e: any) {
      console.error("Failed to join the Unyt network:", e);
      setJoinError(e?.message || String(e));
      setJoinStatus("error");
    }
  };

  // Installs the Unyt DNA again from the stored provision; the poll below reports the outcome.
  const retryUnytInstall = async () => {
    if (!client) return;
    setUnytInstallError(null);
    try {
      await client.runtime.unytReinstallDna();
    } catch (e: any) {
      setUnytInstallError(`Unyt DNA installation failed: ${e?.message || e}`);
    }
  };

  // The executor bills users by these rates (credit deduction).
  const handleSaveRates = async () => {
    if (!client) return;
    setSavingRates(true);
    setStatusMessage(null);
    try {
      await client.runtime.setHostRates(JSON.parse(rates));
      setStatusMessage({ type: "success", message: "Rates saved." });
    } catch (e: any) {
      setStatusMessage({
        type: "error",
        message: `Failed to save rates: ${e?.message || e}`,
      });
    } finally {
      setSavingRates(false);
    }
  };

  // ---- TLS handlers ----

  const handleTlsConfigChange = async (newConfig: typeof tlsConfig) => {
    if (!newConfig) return;
    try {
      await invoke<void>("set_tls_config", { config: newConfig });
      setTlsConfig(newConfig);
      setTlsChanged(true);
      setCertPathError("");
      setKeyPathError("");
      // Re-validate after saving
      try {
        const errors = await invoke<string[]>("validate_tls_config");
        setTlsValidationErrors(errors);
      } catch (_) {
        // validation not available
      }
    } catch (error) {
      const errorMsg = String(error);
      if (errorMsg.includes("Certificate")) setCertPathError(errorMsg);
      else if (errorMsg.includes("Key")) setKeyPathError(errorMsg);
      else alert("Failed to save TLS config: " + errorMsg);
    }
  };

  const handleCertFilePicker = async () => {
    const filePath = await dialogOpen({
      title: "Select TLS Certificate File",
      filters: [{ name: "Certificate", extensions: ["pem", "crt", "cert"] }],
    });
    if (filePath && tlsConfig) {
      const newConfig = { ...tlsConfig, cert_file_path: filePath.toString() };
      setTlsConfig(newConfig);
      await handleTlsConfigChange(newConfig);
    }
  };

  const handleKeyFilePicker = async () => {
    const filePath = await dialogOpen({
      title: "Select TLS Private Key File",
      filters: [{ name: "Private Key", extensions: ["pem", "key"] }],
    });
    if (filePath && tlsConfig) {
      const newConfig = { ...tlsConfig, key_file_path: filePath.toString() };
      setTlsConfig(newConfig);
      await handleTlsConfigChange(newConfig);
    }
  };

  // ---- Users handlers ----

  const getUsers = useCallback(async () => {
    if (!client || isFetchingUsers.current) return;
    isFetchingUsers.current = true;
    try {
      if (!usersFirstLoadDone.current) {
        setUsersLoading(true);
      }
      const userList = await client.runtime.listUsers();
      setUsers(userList);
    } catch (error) {
      console.error("Failed to load users:", error);
    } finally {
      usersFirstLoadDone.current = true;
      setUsersLoading(false);
      isFetchingUsers.current = false;
    }
  }, [client]);

  const formatLastSeen = (lastSeen: string | null | undefined) => {
    if (!lastSeen) return "Never";
    const date = new Date(lastSeen);
    if (isNaN(date.getTime())) return "Invalid date";
    const diffMs = Date.now() - date.getTime();
    const diffMins = Math.floor(diffMs / 60000);
    const diffHours = Math.floor(diffMins / 60);
    const diffDays = Math.floor(diffHours / 24);
    if (diffMins < 1) return "Just now";
    if (diffMins < 60) return `${diffMins}m ago`;
    if (diffHours < 24) return `${diffHours}h ago`;
    if (diffDays < 7) return `${diffDays}d ago`;
    return date.toLocaleDateString();
  };

  const getStatusBadge = (lastSeen: string | null | undefined) => {
    if (!lastSeen) return <j-badge variant="gray">Inactive</j-badge>;
    const date = new Date(lastSeen);
    if (isNaN(date.getTime())) return <j-badge variant="gray">Invalid</j-badge>;
    const diffMins = Math.floor((Date.now() - date.getTime()) / 60000);
    if (diffMins < 5) return <j-badge variant="success">Online</j-badge>;
    if (diffMins < 30) return <j-badge variant="warning">Away</j-badge>;
    return <j-badge variant="gray">Offline</j-badge>;
  };

  const handleToggleFreeAccess = async (
    did: string,
    currentFreeAccess: boolean,
  ) => {
    const key = `free-${did}`;
    setActionLoading((prev) => ({ ...prev, [key]: true }));
    try {
      await client!.runtime.setUserFreeAccess(did, !currentFreeAccess);
      await getUsers();
    } catch (error) {
      console.error("Failed to toggle free access:", error);
    } finally {
      setActionLoading((prev) => ({ ...prev, [key]: false }));
    }
  };

  const handleSetCredits = async (did: string) => {
    const amount = parseFloat(creditAmounts[did] || "0");
    if (isNaN(amount) || amount < 0) return;
    const key = `credits-${did}`;
    setActionLoading((prev) => ({ ...prev, [key]: true }));
    try {
      await client!.runtime.setUserCredits(did, amount);
      setCreditAmounts((prev) => ({ ...prev, [did]: "" }));
      await getUsers();
    } catch (error) {
      console.error("Failed to set credits:", error);
    } finally {
      setActionLoading((prev) => ({ ...prev, [key]: false }));
    }
  };

  const handleViewUserLog = async (did: string) => {
    if (userLogOpen === did) {
      setUserLogOpen(null);
      return;
    }
    setUserLogOpen(did);
    const requestToken = Date.now();
    setUserLogs(prev => ({ ...prev, [did]: { entries: prev[did]?.entries ?? [], loading: true, _token: requestToken } }));
    try {
      const entries = await client!.agent.computeLog(undefined, 50, did);
      setUserLogs(prev => {
        // Discard stale responses if another fetch started for this account
        if ((prev[did]?._token ?? 0) > requestToken) return prev;
        return { ...prev, [did]: { entries, loading: false, _token: requestToken } };
      });
    } catch (error) {
      console.error("Failed to load compute log:", error);
      setUserLogs(prev => ({ ...prev, [did]: { entries: [], loading: false, unavailable: true } }));
    }
  };

  const formatTimeAgo = (timestamp: string): string => {
    const date = new Date(timestamp);
    if (isNaN(date.getTime())) return "";
    const diff = Date.now() - date.getTime();
    const seconds = Math.floor(diff / 1000);
    if (seconds < 60) return `${seconds}s ago`;
    const minutes = Math.floor(seconds / 60);
    if (minutes < 60) return `${minutes}m ago`;
    const hours = Math.floor(minutes / 60);
    if (hours < 24) return `${hours}h ago`;
    return `${Math.floor(hours / 24)}d ago`;
  };

  const formatOperation = (op: string): string => {
    switch (op) {
      case 'ai_prompt': return 'AI Prompt';
      case 'ai_embed': return 'AI Embed';
      case 'ai_transcription': return 'AI Transcription';
      case 'link_write': return 'Link Write';
      default: return op;
    }
  };

  // ---- Effects ----

  // Reset cached user state when the backing runtime changes so stale
  // lists / finished-first-load flags don't persist across switches.
  useEffect(() => {
    setUsers([]);
    setUsersLoading(true);
    usersFirstLoadDone.current = false;
  }, [client, multiUserEnabled]);

  // Fetch users immediately on tab switch and poll every 15s while viewing.
  // Uses self-scheduling setTimeout so each poll waits for the prior one.
  useEffect(() => {
    if (!multiUserEnabled || !client || activeTab !== "users") return;
    let cancelled = false;
    const poll = async () => {
      await getUsers();
      if (!cancelled) {
        timer = setTimeout(poll, 15000);
      }
    };
    let timer: ReturnType<typeof setTimeout>;
    poll();
    return () => {
      cancelled = true;
      clearTimeout(timer);
    };
  }, [multiUserEnabled, client, activeTab, getUsers]);

  // An executor that already joined shows its wallet.
  useEffect(() => {
    if (!client || freeHostingEnabled) return;
    let cancelled = false;
    client.runtime
      .unytVersionInfo()
      .then((info) => {
        if (cancelled || !info.installed) return;
        setUnytDnaInstalled(true);
        setJoinStatus("done");
      })
      .catch((e) => console.log("Failed to read the Unyt DNA status:", e));
    return () => {
      cancelled = true;
    };
  }, [client, freeHostingEnabled]);

  // The executor installs the Unyt DNA in the background after it joined;
  // poll for the outcome.
  useEffect(() => {
    if (!client || joinStatus !== "done" || unytDnaInstalled || unytInstallError) return;
    let cancelled = false;
    let attempts = 0;
    const MAX_ATTEMPTS = 60; // ~5 minutes at 5s intervals
    const stop = (error: string) => {
      cancelled = true;
      clearInterval(interval);
      setUnytInstallError(error);
    };
    const check = async () => {
      try {
        const info = await client.runtime.unytVersionInfo();
        if (cancelled) return;
        if (info.installed) setUnytDnaInstalled(true);
        else if (info.installError) stop(`Unyt DNA installation failed: ${info.installError}`);
      } catch {
        attempts++;
        if (attempts >= MAX_ATTEMPTS && !cancelled) stop("Unyt DNA installation timed out.");
      }
    };
    check();
    const interval = setInterval(check, 5000);
    return () => { cancelled = true; clearInterval(interval); };
  }, [client, joinStatus, unytDnaInstalled, unytInstallError]);

  useEffect(() => {
    if (!client) return;
    const fetchAiModels = async () => {
      try {
        const models = await client.ai.getModels();
        setAiModels(models);
      } catch (e) {
        console.error("Failed to fetch AI models:", e);
      }
    };
    fetchAiModels();

    // Load saved rates from executor DB
    const fetchHostRates = async () => {
      try {
        const rates = await client.runtime.hostRates();
        if (rates.length > 0) {
          setRates(JSON.stringify(rates));
        }
      } catch (e) {
        console.error("Failed to fetch host rates from DB:", e);
      }
    };
    fetchHostRates();
  }, [client]);

  useEffect(() => {
    const loadTlsConfig = async () => {
      try {
        const config = await invoke<typeof tlsConfig>("get_tls_config");
        setTlsConfig(
          config || {
            enabled: false,
            cert_file_path: "",
            key_file_path: "",
            tls_port: 12001,
          },
        );
        // Validate TLS files after loading config
        try {
          const errors = await invoke<string[]>("validate_tls_config");
          setTlsValidationErrors(errors);
        } catch (_) {
          // validation command not available
        }
      } catch (e) {
        console.error("Failed to load TLS config:", e);
      }
    };
    loadTlsConfig();
  }, []);

  // ==== RENDER ====

  // Status message as a render function (not a component) to avoid remounting
  const renderStatusMessage = () => {
    if (!statusMessage) return null;
    const bg =
      statusMessage.type === "success"
        ? "#e8f5e9"
        : statusMessage.type === "error"
          ? "#ffebee"
          : "#e7f3ff";
    const border =
      statusMessage.type === "success"
        ? "#4caf50"
        : statusMessage.type === "error"
          ? "#f44336"
          : "#2196f3";
    const icon =
      statusMessage.type === "success"
        ? "check-circle"
        : statusMessage.type === "error"
          ? "x-circle"
          : "info-circle";
    const color =
      statusMessage.type === "success"
        ? "success"
        : statusMessage.type === "error"
          ? "danger"
          : "primary";
    return (
      <div style={{ display: "flex", alignItems: "center", gap: "8px", margin: "12px 0" }}>
        <j-icon name={icon} color={color}></j-icon>
        <span style={{ fontSize: "14px", color: border }}>{statusMessage.message}</span>
      </div>
    );
  };

  // ExpandableSection moved outside component to prevent remounting

  return (
    <div>
      <style>{`
        .hosting-input::placeholder {
          color: var(--j-color-ui-300) !important;
          font-weight: 400 !important;
          opacity: 1;
        }
        textarea.hosting-input::placeholder {
          color: var(--j-color-ui-300) !important;
          font-weight: 400 !important;
          opacity: 1;
        }
      `}</style>
      {/* Multi-user toggle */}
      <j-box px="500" my="500">
        <j-toggle
          full=""
          checked={multiUserEnabled}
          onChange={async (e: any) => {
            try {
              await setMultiUserEnabled(e.target.checked);
            } catch (error) {
              console.error("Failed to toggle multi-user mode:", error);
              e.target.checked = !e.target.checked;
            }
          }}
        >
          <j-flex a="center" gap="300">
            <span>Enable multi-user hosting</span>
            {multiUserEnabled && (
              <button
                type="button"
                aria-expanded={setupInfoExpanded}
                aria-controls="setup-info-panel"
                style={{
                  display: "inline-flex",
                  alignItems: "center",
                  gap: "4px",
                  cursor: "pointer",
                  background: "none",
                  border: "none",
                  padding: 0,
                  font: "inherit",
                  color: "inherit",
                }}
                onClick={(e: React.MouseEvent) => {
                  e.preventDefault();
                  e.stopPropagation();
                  setSetupInfoExpanded(!setupInfoExpanded);
                }}
              >
                <j-icon
                  name={setupInfoExpanded ? "info-circle-fill" : "info-circle"}
                  color="ui-500"
                  size="sm"
                ></j-icon>
                <j-text size="300" color="ui-500" weight="500" nomargin>
                  Setup instructions
                </j-text>
                <j-icon
                  name={setupInfoExpanded ? "chevron-up" : "chevron-down"}
                  color="ui-500"
                  size="xs"
                ></j-icon>
              </button>
            )}
          </j-flex>
        </j-toggle>
      </j-box>

      {!multiUserEnabled && (
        <j-box px="500" my="300">
          <j-text size="500" color="ui-500">
            Enable this to host your AD4M node for other users.
          </j-text>
        </j-box>
      )}

      {multiUserEnabled && (
        <j-box px="500">
          <div
            id="setup-info-panel"
            style={{
              overflow: "hidden",
              maxHeight: setupInfoExpanded ? "600px" : "0",
              opacity: setupInfoExpanded ? 1 : 0,
              visibility: setupInfoExpanded ? "visible" as const : "hidden" as const,
              pointerEvents: setupInfoExpanded ? "auto" as const : "none" as const,
              transition: "max-height 0.4s ease, opacity 0.3s ease, visibility 0.3s ease",
              marginTop: setupInfoExpanded ? "8px" : "0",
            }}
          >
            <div
              style={{
                padding: "12px 16px",
                background: "var(--j-color-ui-50)",
                borderRadius: "8px",
                border: "1px solid var(--j-color-ui-200)",
              }}
            >
              <j-text size="400" color="ui-500">
                Allows remote users to sign in with a key from their key log.
              </j-text>
              <j-box mt="300">
                <j-text size="400" color="ui-500">
                  <strong>TLS certificate (required for security):</strong> You should obtain a TLS
                  certificate for your domain, e.g. from{" "}
                  <a
                    href="https://letsencrypt.org"
                    target="_blank"
                    rel="noopener noreferrer"
                    style={{ color: "var(--j-color-primary-500)" }}
                  >
                    Let's Encrypt
                  </a>
                  . Then point to your certificate and key files in the{" "}
                  <strong>TLS Configuration</strong> section in the Settings tab.
                  TLS runs on a separate port which you can configure there.
                </j-text>
              </j-box>
              <j-box mt="300">
                <j-text size="400" color="ui-500">
                  <strong>Network access:</strong> Make sure the AD4M executor's TLS port is
                  publicly accessible — you may need to configure port forwarding on your
                  router or firewall so that remote users can connect.
                </j-text>
              </j-box>
            </div>
          </div>
        </j-box>
      )}

      {multiUserEnabled && (
        <j-box px="500" my="300">
          <j-toggle
            full=""
            checked={!freeHostingEnabled}
            onChange={async (e: any) => {
              try {
                await setFreeHostingEnabled(!e.target.checked);
              } catch (error) {
                console.error("Failed to toggle hosting mode:", error);
                e.target.checked = !e.target.checked;
              }
            }}
          >
            <span style={{ display: "inline-flex", alignItems: "center", gap: "6px" }}>
              Paid hosting via <HotLogo size={20} /> wHOT
            </span>
          </j-toggle>
          <j-box mt="200">
            <j-text size="400" color="ui-500">
              {freeHostingEnabled
                ? "All users have free access. No payment or wallet setup required."
                : "Users pay with wHOT credits to use this node. To earn wHOT credits from users connecting to your node, join the Unyt network below."}
            </j-text>
          </j-box>
        </j-box>
      )}

      {multiUserEnabled && (
        <>
          {/* ===== WALLET (Simple Framed) - only shown for paid hosting ===== */}
          {!freeHostingEnabled && (
            <j-box px="500" my="100">
              {unytDnaInstalled ? (
                <div
                  style={{
                    border: "1px solid var(--j-color-ui-200)",
                    borderRadius: "12px",
                    padding: "10px",
                    background: "var(--j-color-ui-50)",
                  }}
                >
                  <Wallet key="wallet" />
                </div>
              ) : joinStatus === "done" ? (
                <div
                  style={{
                    border: "1px solid var(--j-color-ui-200)",
                    borderRadius: "12px",
                    padding: "24px",
                    background: "var(--j-color-ui-50)",
                    textAlign: "center",
                  }}
                >
                  <j-text size="500" weight="600" color="ui-600">
                    Earnings
                  </j-text>
                  <j-box mt="200">
                    {unytInstallError ? (
                      <j-flex direction="column" a="center" gap="300">
                        <j-text size="400" color="danger-500">
                          {unytInstallError}
                        </j-text>
                        <j-button size="sm" variant="subtle" onClick={retryUnytInstall}>
                          Retry
                        </j-button>
                      </j-flex>
                    ) : (
                      <j-flex a="center" j="center" gap="300">
                        <j-spinner size="sm"></j-spinner>
                        <j-text size="400" color="ui-500">
                          Installing Unyt DNA...
                        </j-text>
                      </j-flex>
                    )}
                  </j-box>
                </div>
              ) : (
                <div
                  style={{
                    border: "1px solid var(--j-color-ui-200)",
                    borderRadius: "12px",
                    padding: "24px",
                    background: "var(--j-color-ui-50)",
                    textAlign: "center",
                  }}
                >
                  <j-text size="500" weight="600" color="ui-600">
                    Earnings
                  </j-text>
                  <j-box mt="200" mb="300">
                    <j-text size="400" color="ui-500">
                      Join the Unyt network to earn wHOT and track your wallet. Enter the
                      email your Coasys ID was vouched with: this universe's identity
                      services check it and give this node its Unyt provision.
                    </j-text>
                  </j-box>
                  <j-flex direction="column" a="center" gap="300">
                    <j-input
                      value={unytEmail}
                      onInput={(e: any) => setUnytEmail(e.target.value)}
                      placeholder="you@example.com"
                    />
                    <j-button
                      variant="primary"
                      onClick={joinUnyt}
                      loading={joinStatus === "joining"}
                      disabled={joinStatus === "joining" || !client}
                    >
                      Join
                    </j-button>
                    {joinStatus === "error" && joinError && (
                      <j-text size="400" color="danger-500">
                        {joinError}
                      </j-text>
                    )}
                  </j-flex>
                </div>
              )}
            </j-box>
          )}

          {/* ===== TABS ===== */}
          <j-box px="500" mt="500">
            <j-tabs
              value={activeTab}
              onChange={(e: any) => setActiveTab(e.target.value)}
              variant="segment"
            >
              <j-tab-item value="settings">Settings</j-tab-item>
              <j-tab-item value="users">Users</j-tab-item>
            </j-tabs>
          </j-box>

          {/* ===== USERS TAB ===== */}
          {activeTab === "users" && (
            <div style={{ padding: "0 var(--j-space-500)", margin: "var(--j-space-400) 0" }}>
              {usersLoading ? (
                <j-flex gap="300" a="center">
                  <j-spinner size="sm"></j-spinner>
                  <j-text color="ui-500">Loading users...</j-text>
                </j-flex>
              ) : users.length === 0 ? (
                <j-text size="500" color="ui-400">
                  No users yet. Users will appear here when they connect.
                </j-text>
              ) : (
                <div style={{ ...listStyle, padding: "0 20px", marginTop: 0 }}>
                  <j-text
                    size="400"
                    color="ui-500"
                    style={{ marginBottom: "8px", display: "block" }}
                  >
                    {users.length} user{users.length !== 1 ? "s" : ""}{" "}
                    registered
                  </j-text>
                  {users.map((user, index) => (
                    <div
                      key={`user-${index}`}
                      style={{ ...cardStyle, width: "100%" }}
                    >
                      <j-flex gap="500" direction="column">
                        <j-flex gap="400" a="center">
                          <j-avatar size="lg" hash={user.did}></j-avatar>
                          <j-flex direction="column" gap="100">
                            <j-flex gap="300" a="center">
                              <j-text
                                nomargin
                                variant="heading-sm"
                                size="600"
                                weight="600"
                              >
                                {user.email ?? user.did}
                              </j-text>
                              {getStatusBadge(user.lastSeen)}
                              {(freeHostingEnabled || (user as any).freeAccess) && (
                                <j-badge variant="success">Free Access</j-badge>
                              )}
                            </j-flex>
                            <j-text
                              nomargin
                              size="300"
                              color="ui-500"
                              style={{
                                wordBreak: "break-all",
                                fontFamily: "monospace",
                              }}
                            >
                              {user.did || "DID not set"}
                            </j-text>
                          </j-flex>
                        </j-flex>

                        <j-flex gap="600">
                          <j-flex direction="column" gap="100">
                            <j-text
                              nomargin
                              size="300"
                              color="ui-500"
                              weight="500"
                            >
                              LAST SEEN
                            </j-text>
                            <j-text nomargin size="400">
                              {formatLastSeen(user.lastSeen)}
                            </j-text>
                          </j-flex>
                          <j-flex direction="column" gap="100">
                            <j-text
                              nomargin
                              size="300"
                              color="ui-500"
                              weight="500"
                            >
                              PERSPECTIVES
                            </j-text>
                            <j-text nomargin size="400">
                              {user.perspectiveCount}
                            </j-text>
                          </j-flex>
                          {!freeHostingEnabled && (
                            <j-flex direction="column" gap="100">
                              <j-text
                                nomargin
                                size="300"
                                color="ui-500"
                                weight="500"
                              >
                                CREDITS
                              </j-text>
                              <j-text nomargin size="400" weight="600">
                                {(user as any).remainingCredits === "unlimited"
                                  ? "Unlimited"
                                  : (user as any).remainingCredits || "0"}
                              </j-text>
                            </j-flex>
                          )}
                        </j-flex>

                        {!freeHostingEnabled && (
                        <j-box
                          style={{
                            borderTop: "1px solid var(--j-color-ui-200)",
                            paddingTop: "var(--j-space-400)",
                          }}
                        >
                          <j-flex gap="500" a="center" wrap="wrap">
                            <j-toggle
                              checked={(user as any).freeAccess}
                              disabled={actionLoading[`free-${user.did}`]}
                              onChange={() =>
                                handleToggleFreeAccess(
                                  user.did,
                                  (user as any).freeAccess,
                                )
                              }
                            >
                              Free access
                            </j-toggle>
                            {!(user as any).freeAccess && (
                              <j-flex gap="300" a="center">
                                <j-input
                                  size="sm"
                                  type="number"
                                  placeholder="Amount"
                                  value={creditAmounts[user.did] || ""}
                                  onInput={(e: any) =>
                                    setCreditAmounts((prev) => ({
                                      ...prev,
                                      [user.did]: e.target.value,
                                    }))
                                  }
                                ></j-input>
                                <j-button
                                  size="sm"
                                  variant="primary"
                                  disabled={
                                    actionLoading[`credits-${user.did}`] ||
                                    !creditAmounts[user.did] ||
                                    parseFloat(creditAmounts[user.did]) <= 0
                                  }
                                  onClick={() => handleSetCredits(user.did)}
                                >
                                  {actionLoading[`credits-${user.did}`]
                                    ? "Setting..."
                                    : "Set Credits"}
                                </j-button>
                              </j-flex>
                            )}
                          </j-flex>
                        </j-box>
                        )}

                        {/* Activity Log */}
                        <j-box
                          style={{
                            borderTop: "1px solid var(--j-color-ui-200)",
                            paddingTop: "var(--j-space-400)",
                          }}
                        >
                          <j-button
                            size="sm"
                            variant="subtle"
                            onClick={() => handleViewUserLog(user.did)}
                          >
                            <j-icon
                              name={userLogOpen === user.did ? "chevron-down" : "chevron-right"}
                              size="xs"
                              slot="start"
                            ></j-icon>
                            Activity Log
                          </j-button>
                          {userLogOpen === user.did && (
                            <div style={{ marginTop: "8px" }}>
                              {userLogs[user.did]?.loading ? (
                                <j-text size="300" color="ui-500">Loading...</j-text>
                              ) : userLogs[user.did]?.unavailable ? (
                                <j-text size="300" color="ui-500">Activity unavailable</j-text>
                              ) : (userLogs[user.did]?.entries ?? []).length === 0 ? (
                                <j-text size="300" color="ui-500">No activity yet</j-text>
                              ) : (
                                <div style={{ maxHeight: "200px", overflowY: "auto", display: "flex", flexDirection: "column", gap: "4px" }}>
                                  {(userLogs[user.did]?.entries ?? []).map((entry: any) => (
                                    <div
                                      key={entry.id}
                                      style={{
                                        display: "flex",
                                        alignItems: "center",
                                        justifyContent: "space-between",
                                        padding: "4px 8px",
                                        borderRadius: "4px",
                                        background: "var(--j-color-ui-50)",
                                        fontSize: "13px",
                                        gap: "8px",
                                      }}
                                    >
                                      <j-badge
                                        variant={entry.operation.startsWith("ai_") ? "primary" : "warning"}
                                        size="sm"
                                      >
                                        {formatOperation(entry.operation)}
                                      </j-badge>
                                      <span style={{ flex: 1, overflow: "hidden", textOverflow: "ellipsis", whiteSpace: "nowrap", color: "var(--j-color-ui-500)", fontSize: "12px" }}>
                                        {entry.summary || ""}
                                      </span>
                                      <span style={{ fontWeight: 600, whiteSpace: "nowrap" }}>
                                        {entry.cost.toFixed(2)}
                                      </span>
                                      <span style={{ fontSize: "11px", color: "var(--j-color-ui-400)", whiteSpace: "nowrap" }}>
                                        {formatTimeAgo(entry.timestamp)}
                                      </span>
                                    </div>
                                  ))}
                                </div>
                              )}
                            </div>
                          )}
                        </j-box>
                      </j-flex>
                    </div>
                  ))}
                </div>
              )}
            </div>
          )}

          {/* ===== SETTINGS TAB ===== */}
          {activeTab === "settings" && (
            <div style={{ padding: "0 var(--j-space-500)", margin: "var(--j-space-400) 0" }}>
              {/* TLS Settings */}
              <ExpandableSection
                title="TLS Configuration"
                expanded={tlsExpanded}
                onToggle={() => setTlsExpanded(!tlsExpanded)}
                badge={
                  tlsConfig?.enabled ? (
                    tlsValidationErrors.length > 0 ? (
                      <j-badge variant="danger">Error</j-badge>
                    ) : (
                      <j-badge variant="success">Enabled</j-badge>
                    )
                  ) : (
                    <j-badge variant="gray">Disabled</j-badge>
                  )
                }
              >
                {tlsConfig && (
                  <>
                    <j-toggle
                      checked={tlsConfig.enabled}
                      onChange={(e: any) => {
                        const newConfig = {
                          ...tlsConfig,
                          enabled: e.target.checked,
                        };
                        setTlsConfig(newConfig);
                        handleTlsConfigChange(newConfig);
                      }}
                    >
                      Enable TLS
                    </j-toggle>

                    {tlsConfig.enabled && (
                      <div style={{ marginTop: "16px" }}>
                        <div style={{ marginBottom: "12px" }}>
                          <j-text size="400" weight="500" mb="200">
                            Certificate File
                          </j-text>
                          <j-flex gap="200">
                            <j-input
                              value={tlsConfig.cert_file_path}
                              readonly
                            />
                            <j-button
                              variant="subtle"
                              onClick={handleCertFilePicker}
                            >
                              Browse
                            </j-button>
                          </j-flex>
                          {certPathError && (
                            <j-text size="300" color="danger">
                              {certPathError}
                            </j-text>
                          )}
                        </div>
                        <div style={{ marginBottom: "12px" }}>
                          <j-text size="400" weight="500" mb="200">
                            Private Key File
                          </j-text>
                          <j-flex gap="200">
                            <j-input value={tlsConfig.key_file_path} readonly />
                            <j-button
                              variant="subtle"
                              onClick={handleKeyFilePicker}
                            >
                              Browse
                            </j-button>
                          </j-flex>
                          {keyPathError && (
                            <j-text size="300" color="danger">
                              {keyPathError}
                            </j-text>
                          )}
                        </div>
                        <div style={{ marginBottom: "12px" }}>
                          <j-text size="400" weight="500" mb="200">
                            TLS Port
                          </j-text>
                          <j-input
                            type="number"
                            value={tlsConfig.tls_port?.toString() || "12001"}
                            onInput={(e: any) => {
                              const newConfig = {
                                ...tlsConfig,
                                tls_port: parseInt(e.target.value) || 12001,
                              };
                              setTlsConfig(newConfig);
                              handleTlsConfigChange(newConfig);
                            }}
                          />
                        </div>
                        {tlsValidationErrors.length > 0 && (
                          <div
                            style={{
                              marginTop: "12px",
                              padding: "12px",
                              backgroundColor: "var(--j-color-danger-50, #fef2f2)",
                              border: "1px solid var(--j-color-danger-200, #fecaca)",
                              borderRadius: "8px",
                            }}
                          >
                            <j-text size="400" weight="600" color="danger-500">
                              TLS Configuration Issues
                            </j-text>
                            {tlsValidationErrors.map((err, i) => (
                              <j-text key={i} size="300" color="danger-500" style={{ display: "block", marginTop: "4px" }}>
                                {err}
                              </j-text>
                            ))}
                          </div>
                        )}
                        {tlsValidationErrors.length === 0 && tlsConfig.cert_file_path && tlsConfig.key_file_path && (
                          <div
                            style={{
                              marginTop: "12px",
                              padding: "12px",
                              backgroundColor: "var(--j-color-success-50, #f0fdf4)",
                              border: "1px solid var(--j-color-success-200, #bbf7d0)",
                              borderRadius: "8px",
                            }}
                          >
                            <j-text size="400" color="success-500">
                              TLS files are valid and readable.
                            </j-text>
                          </div>
                        )}
                      </div>
                    )}
                  </>
                )}
              </ExpandableSection>

              {/* Pricing - only shown for paid hosting */}
              {!freeHostingEnabled && (
              <ExpandableSection
                title="Pricing"
                expanded={pricingExpanded}
                onToggle={() => setPricingExpanded(!pricingExpanded)}
              >
                  <div
                    style={{
                      display: "flex",
                      flexDirection: "column",
                      alignItems: "center",
                      gap: "16px",
                      padding: "24px",
                      background: "var(--j-color-ui-50)",
                      borderRadius: "12px",
                      border: "1px solid var(--j-color-ui-200)",
                    }}
                  >
                    {/* Pricing */}
                    <div style={{ width: "100%" }}>
                      <j-text
                        size="400"
                        weight="600"
                        color="ui-500"
                        style={{
                          textTransform: "uppercase",
                          letterSpacing: "0.5px",
                          display: "block",
                          marginBottom: "6px",
                        }}
                      >
                        Pricing
                      </j-text>
                      {(() => {
                        let parsed: { description: string; priceInHOT: number }[] = [];
                        try { parsed = JSON.parse(rates); } catch {}
                        if (!Array.isArray(parsed)) parsed = [];

                        // Defaults in wHOT (at ~$0.0004/wHOT)
                        const DEFAULT_LINK_PRICE = 0.25;    // ~$0.0001 per link
                        const DEFAULT_TOKEN_PRICE = 12.5;   // ~$0.005 per token, avg API pricing

                        // Sync rates with current model list: add missing, remove stale
                        const modelNames: string[] = aiModels.map((m: any) => m.name);
                        const validKeys = new Set(["link write", ...modelNames]);
                        const has = (desc: string) => parsed.some((r) => r.description === desc);

                        // Migrate legacy "ModelName (per token)" entries to plain model names
                        const legacyPattern = /^(.+)\s*\(per token\)$/;
                        for (let i = parsed.length - 1; i >= 0; i--) {
                          const m = legacyPattern.exec(parsed[i].description);
                          if (m) {
                            const plainName = m[1].trim();
                            if (validKeys.has(plainName) && !has(plainName)) {
                              parsed[i] = { description: plainName, priceInHOT: parsed[i].priceInHOT };
                            } else {
                              parsed.splice(i, 1);
                            }
                          }
                        }

                        // Remove entries for deleted models
                        const before = parsed.length;
                        parsed = parsed.filter((r) => validKeys.has(r.description));

                        // Add defaults for new models
                        let changed = parsed.length !== before;
                        if (!has("link write")) { parsed.push({ description: "link write", priceInHOT: DEFAULT_LINK_PRICE }); changed = true; }
                        for (const name of modelNames) {
                          if (!parsed.some((r) => r.description === name)) { parsed.push({ description: name, priceInHOT: DEFAULT_TOKEN_PRICE }); changed = true; }
                        }
                        if (changed) {
                          // Schedule state update for next tick to avoid updating during render
                          setTimeout(() => setRates(JSON.stringify(parsed)), 0);
                        }

                        const getPrice = (desc: string) =>
                          parsed.find((r) => r.description === desc)?.priceInHOT ?? 0;

                        const getDefault = (desc: string) =>
                          desc === "link write" ? DEFAULT_LINK_PRICE : DEFAULT_TOKEN_PRICE;

                        const commitPrice = (desc: string, val: string) => {
                          const num = parseFloat(val);
                          const updated = parsed.filter((r) => r.description !== desc);
                          if (!isNaN(num) && num > 0) {
                            updated.push({ description: desc, priceInHOT: num });
                          } else {
                            // Reset to default if invalid
                            updated.push({ description: desc, priceInHOT: getDefault(desc) });
                          }
                          setRates(JSON.stringify(updated));
                        };

                        const inputStyle: React.CSSProperties = {
                          fontSize: "15px",
                          width: "110px",
                          padding: "6px 10px",
                          background: "var(--j-color-ui-100)",
                          border: "1px solid var(--j-color-ui-200)",
                          borderRadius: "6px",
                          color: "var(--j-color-ui-700)",
                          outline: "none",
                          fontFamily: "inherit",
                          textAlign: "right",
                        };

                        const rowStyle: React.CSSProperties = {
                          display: "flex",
                          alignItems: "center",
                          justifyContent: "space-between",
                          padding: "8px 12px",
                          borderBottom: "1px solid var(--j-color-ui-100)",
                        };

                        const labelStyle: React.CSSProperties = {
                          fontSize: "15px",
                          color: "var(--j-color-ui-600)",
                        };

                        return (
                          <div
                            style={{
                              border: "1px solid var(--j-color-ui-200)",
                              borderRadius: "8px",
                              overflow: "hidden",
                            }}
                          >
                            {/* Header */}
                            <div
                              style={{
                                ...rowStyle,
                                background: "var(--j-color-ui-50)",
                                fontWeight: 600,
                                fontSize: "14px",
                                textTransform: "uppercase",
                                letterSpacing: "0.5px",
                                color: "var(--j-color-ui-500)",
                              }}
                            >
                              <span>Item</span>
                              <span>Price (wHOT)</span>
                            </div>

                            {/* Base link price */}
                            <div style={rowStyle}>
                              <span style={labelStyle}>Link (base rate per link write)</span>
                              <PriceInput
                                initialValue={getPrice("link write")}
                                placeholder={String(getDefault("link write"))}
                                style={inputStyle}
                                onCommit={(val) => commitPrice("link write", val)}
                              />
                            </div>

                            {/* Per-model prices with correct unit label */}
                            {modelNames.map((name) => {
                              // Find the model object for this name
                              const model = aiModels.find((m) => m.name === name);
                              // Transcription is billed per word, the rest per token.
                              const isTranscription = model?.modelType === 'TRANSCRIPTION';
                              return (
                                <div key={name} style={rowStyle}>
                                  <span style={labelStyle}>
                                    {name} <span style={{ color: "var(--j-color-ui-400)", fontSize: "14px" }}>
                                      ({isTranscription ? 'per word' : 'per token'})
                                    </span>
                                  </span>
                                  <PriceInput
                                    initialValue={getPrice(name)}
                                    placeholder={String(getDefault(name))}
                                    style={inputStyle}
                                    onCommit={(val) => commitPrice(name, val)}
                                  />
                                </div>
                              );
                            })}

                            {modelNames.length === 0 && (
                              <div style={{ ...rowStyle, borderBottom: "none" }}>
                                <span style={{ ...labelStyle, fontStyle: "italic", color: "var(--j-color-ui-400)" }}>
                                  Add AI models above to set per-token prices
                                </span>
                              </div>
                            )}
                          </div>
                        );
                      })()}
                    </div>

                    {renderStatusMessage()}

                    <j-flex gap="300" mt="200">
                      <j-button
                        variant="primary"
                        onClick={handleSaveRates}
                        loading={savingRates}
                        disabled={savingRates || !client}
                      >
                        Save Rates
                      </j-button>
                    </j-flex>
                  </div>
              </ExpandableSection>
              )}
            </div>
          )}
        </>
      )}
    </div>
  );
};

export default Hosting;
