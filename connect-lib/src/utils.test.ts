import { beforeEach, describe, expect, it } from 'vitest';
import { getLocal, setLocal } from './utils';

describe('utils', () => {
  beforeEach(() => localStorage.clear());

  it('keeps values under the package version', () => {
    setLocal('x', '1');
    expect(getLocal('x')).toBe('1');
    expect(Object.keys(localStorage).filter((k) => k.endsWith('/x'))).toHaveLength(1);
  });
});
