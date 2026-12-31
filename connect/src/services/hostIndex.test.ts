import { describe, it, expect, vi } from 'vitest';
import { toUserInfo, requestPayment } from './hostIndex';

describe('toUserInfo', () => {
  it('parses numeric credits', () => {
    const info = toUserInfo({
      email: 'user@test.com',
      remainingCredits: '42.5',
      hotWalletAddress: '0xabc',
      freeAccess: false,
    });
    expect(info).toEqual({
      email: 'user@test.com',
      remainingCredits: 42.5,
      hotWalletAddress: '0xabc',
      freeAccess: false,
    });
  });

  it('treats "unlimited" as Infinity', () => {
    const info = toUserInfo({
      email: 'admin@test.com',
      remainingCredits: 'unlimited',
      hotWalletAddress: null,
      freeAccess: true,
    });
    expect(info.remainingCredits).toBe(Infinity);
    expect(info.freeAccess).toBe(true);
  });

  it('treats non-numeric strings as 0', () => {
    const info = toUserInfo({
      email: 'user@test.com',
      remainingCredits: 'invalid',
      hotWalletAddress: '',
      freeAccess: false,
    });
    expect(info.remainingCredits).toBe(0);
    expect(info.hotWalletAddress).toBeNull();
  });
});

describe('requestPayment', () => {
  it('calls agent.requestPayment with string amount', async () => {
    const mockClient = {
      agent: {
        requestPayment: vi.fn().mockResolvedValue({ success: true, amountHOT: '100' }),
      },
    } as any;

    const result = await requestPayment(mockClient, 100);
    expect(mockClient.agent.requestPayment).toHaveBeenCalledWith('100');
    expect(result).toEqual({ success: true, amountHOT: '100' });
  });
});
