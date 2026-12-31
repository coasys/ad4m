// When the hosting page polls the Unyt DNA install the executor runs in the background.

export type JoinStatus = "none" | "joining" | "done" | "error";

/** Polls while a join's install runs. Not while a reinstall runs: the executor keeps the old
 *  install error until the reinstall ends, so a poll would show it again and stop. */
export function pollsUnytInstall(state: {
  hasClient: boolean;
  joinStatus: JoinStatus;
  installed: boolean;
  installError: string | null;
  reinstalling: boolean;
}): boolean {
  return (
    state.hasClient &&
    state.joinStatus === "done" &&
    !state.installed &&
    !state.installError &&
    !state.reinstalling
  );
}

/** The page state for the executor's `runtime.unytStatus` when the page opens: a stored
 *  provision counts as joined, so an install that still runs is polled. */
export function unytViewFromStatus(status: {
  installed: string | null;
  installError: string | null;
  joined: boolean;
}): { joinStatus: JoinStatus; installed: boolean; installError: string | null } {
  const installed = status.installed !== null;
  return {
    joinStatus: installed || status.joined ? "done" : "none",
    installed,
    installError:
      !installed && status.installError ? `Unyt DNA installation failed: ${status.installError}` : null,
  };
}
