import type { UserInfo } from '../types';
import type { Ad4mClient, HostingUserInfo } from '@coasys/ad4m';

// --- Public API ---

/** The executor's `HostingUserInfo` (credits as text) as the `UserInfo` connect shows. */
export function toUserInfo(info: HostingUserInfo): UserInfo {
  return {
    did: info.did,
    email: info.email,
    remainingCredits: info.remainingCredits === "unlimited" ? Infinity : (parseFloat(info.remainingCredits) || 0),
    hotWalletAddress: info.hotWalletAddress || null,
    freeAccess: info.freeAccess,
  };
}

/** Trigger a payment request via the executor */
export async function requestPayment(
  ad4mClient: Ad4mClient,
  amountHOT: number
): Promise<{ success: boolean; amountHOT: string }> {
  return ad4mClient.agent.requestPayment(amountHOT.toString());
}
