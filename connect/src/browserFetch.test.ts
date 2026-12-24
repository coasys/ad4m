import { describe, it, expect, vi, afterEach } from 'vitest';
import { makeBrowserFetch } from './browserFetch';

const FEED = 'http://proxy/api/v1/ai/transcription/feed';

describe('makeBrowserFetch', () => {
  afterEach(() => vi.unstubAllGlobals());

  it('sends the exact audio bytes and stream ids to ai.transcriptionFeed', async () => {
    const call = vi.fn().mockResolvedValue(true);
    const audio = new Float32Array([0.5, -1]).buffer;
    const res = await makeBrowserFetch(call)(FEED, {
      method: 'POST',
      headers: { 'X-Stream-Ids': 'a, b' },
      body: audio,
    });
    expect(res.status).toBe(200);
    expect(call).toHaveBeenCalledTimes(1);
    const [name, args] = call.mock.calls[0] as [string, { streamIds: string[]; audio: Uint8Array }];
    expect(name).toBe('ai.transcriptionFeed');
    expect(args.streamIds).toEqual(['a', 'b']);
    expect(Array.from(args.audio)).toEqual(Array.from(new Uint8Array(audio)));
  });

  it('answers a failed worker call with a 500 carrying its message', async () => {
    const call = vi.fn().mockRejectedValue(new Error('no such stream'));
    const res = await makeBrowserFetch(call)(FEED, { method: 'POST', body: new ArrayBuffer(4) });
    expect(res.status).toBe(500);
    expect(await res.json()).toEqual({ error: 'no such stream', code: 500 });
  });

  it('hands any other URL to the real fetch, untouched', async () => {
    const real = vi.fn().mockResolvedValue(new Response('ok'));
    vi.stubGlobal('fetch', real);
    const call = vi.fn();
    const init = { method: 'GET' };
    await makeBrowserFetch(call)('http://proxy/other', init);
    expect(real).toHaveBeenCalledWith('http://proxy/other', init);
    expect(call).not.toHaveBeenCalled();
  });
});
