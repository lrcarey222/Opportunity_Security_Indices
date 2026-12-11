// Where submissions go (review/sink.ts): local storage, a downloaded packet, or a POST to the configured
// endpoint (no credentials, a timeout, the local copy kept). The POST is a CORS "simple request" (text/plain, no
// preflight) by default and application/json with VITE_REVIEW_HTTP_FORMAT=json; any 2xx is success; a failed send
// stays pending and is re-sent with the same submission_id. No payload or endpoint URL is logged or shown.

import { afterEach, describe, expect, it, vi } from 'vitest';
import type { Submission } from './model.ts';
import {
  HTTP_TEXT,
  HttpSink,
  LocalSink,
  PACKET_SCHEMA,
  PacketSink,
  SIMPLE_CONTENT_TYPE,
  buildPacket,
  getSink,
  httpFormat,
  httpRequestInit,
  isSuccessStatus,
  packetFileName,
  pendingSubmissionIds,
  pendingSubmissions,
  sinkMode,
  type FetchLike,
} from './sink.ts';
import { createReviewStorage } from './storage.ts';

const sub = (id = 'SUB-1', reviewer = 'rev-1'): Submission =>
  ({
    submission_id: id,
    schema: 'aib-review-submission',
    schema_version: 1,
    campaign_id: 'c',
    kind: 'data_issue',
    reviewer: { reviewer_id: reviewer, name: 'Private Name', anonymous: false, profile_digest: 'x' },
    created_at: '2027-01-20T09:00:00.000Z',
    submitted_at: '2027-01-20T09:05:00.000Z',
    app_commit: 'unknown',
    data_release: null,
    page_context: null,
    payload: { metric: null, what_is_wrong: 'secret comment', severity: 'minor' },
  }) as Submission;

afterEach(() => vi.restoreAllMocks());

describe('packets', () => {
  it('holds one reviewer and is named by the pseudonymous code and time, never the name', () => {
    const p = buildPacket([sub('SUB-1'), sub('SUB-2')]);
    expect(p).toMatchObject({ schema: PACKET_SCHEMA, schema_version: 1, reviewer_id: 'rev-1' });
    expect(p.submissions).toHaveLength(2);
    const name = packetFileName(p);
    expect(name).toMatch(/^aib-review-R-[0-9A-F]{8}-20270120T090500\.json$/);
    expect(name).not.toMatch(/Private|rev-1/);
    expect(() => buildPacket([])).toThrow();
    expect(() => buildPacket([sub('A', 'r1'), sub('B', 'r2')])).toThrow();
  });
});

describe('LocalSink and PacketSink', () => {
  it('LocalSink stores the submission in the review store', async () => {
    const store = createReviewStorage(null);
    const r = await new LocalSink(store).submit(sub());
    expect(r).toMatchObject({ ok: true, id: 'SUB-1' });
    expect(store.listSubmissions().map((s) => s.submission_id)).toEqual(['SUB-1']);
  });
  it('PacketSink downloads a JSON packet and keeps a local copy', async () => {
    const store = createReviewStorage(null);
    const download = vi.fn();
    const r = await new PacketSink({ store, download }).submit(sub());
    expect(r.ok).toBe(true);
    expect(download).toHaveBeenCalledTimes(1);
    const [text, filename, type] = download.mock.calls[0];
    expect(JSON.parse(text)).toMatchObject({ schema: 'aib-review-packet', reviewer_id: 'rev-1', submissions: [{ submission_id: 'SUB-1' }] });
    expect(filename).toMatch(/\.json$/);
    expect(type).toBe('application/json');
    expect(store.listSubmissions()).toHaveLength(1);
  });
  it('PacketSink reports a failed download instead of throwing', async () => {
    const r = await new PacketSink({ store: null, download: () => { throw new Error('blocked'); } }).submit(sub());
    expect(r.ok).toBe(false);
    expect(r.message).toMatch(/blocked/);
  });
});

const ENDPOINT = 'https://flow.example.test/invoke?api-version=1&sig=not-a-real-signature-0123456789';
const okFetch = (status = 202) => vi.fn<FetchLike>(async () => ({ ok: status >= 200 && status < 300, status }));
const initOf = (f: ReturnType<typeof vi.fn<FetchLike>>, i = 0) => f.mock.calls[i][1];
const contentType = (init: RequestInit) => (init.headers as Record<string, string>)['Content-Type'];

describe('HttpSink', () => {
  it('by default POSTs a simple request: the JSON text as text/plain, no credentials, no referrer', async () => {
    const fetcher = okFetch(202);
    const r = await new HttpSink({ endpoint: 'https://example.org/review', fetcher }).submit(sub());
    expect(r).toMatchObject({ ok: true, id: 'SUB-1', message: HTTP_TEXT.sent });
    const [url, init] = fetcher.mock.calls[0];
    expect(url).toBe('https://example.org/review');
    expect(init.method).toBe('POST');
    expect(init.credentials).toBe('omit');
    expect(init.mode).toBe('cors');
    expect(init.cache).toBe('no-store');
    expect(init.referrerPolicy).toBe('no-referrer');
    expect(contentType(init)).toBe('text/plain;charset=UTF-8');
    expect(SIMPLE_CONTENT_TYPE).toBe('text/plain;charset=UTF-8');
    // a CORS-safelisted request: Content-Type is the only header, so the browser sends no preflight
    expect(Object.keys(init.headers as Record<string, string>)).toEqual(['Content-Type']);
    expect(init.body).toBe(JSON.stringify(sub()));
  });
  it('with format json POSTs application/json (the earlier behaviour, for a backend that answers preflights)', async () => {
    const fetcher = okFetch(201);
    const r = await new HttpSink({ endpoint: 'https://example.org/review', fetcher, format: 'json' }).submit(sub());
    expect(r.ok).toBe(true);
    const init = initOf(fetcher);
    expect(contentType(init)).toBe('application/json');
    expect(init.credentials).toBe('omit');
    expect(JSON.parse(init.body as string).submission_id).toBe('SUB-1');
  });
  it('both formats send the same body', () => {
    expect(httpRequestInit(sub(), 'simple').body).toBe(httpRequestInit(sub(), 'json').body);
  });
  it('counts any 2xx as success and anything else as a refusal', async () => {
    for (const status of [200, 201, 202, 204, 299]) expect((await new HttpSink({ endpoint: ENDPOINT, fetcher: okFetch(status) }).submit(sub())).ok).toBe(true);
    for (const status of [0, 199, 301, 400, 413, 429, 500]) {
      const r = await new HttpSink({ endpoint: ENDPOINT, fetcher: async () => ({ ok: false, status }) }).submit(sub());
      expect(r.ok).toBe(false);
      expect(r.message).toContain(`HTTP ${status}`);
      expect(r.message).toMatch(/kept in this browser/);
    }
    expect(isSuccessStatus(Number.NaN)).toBe(false);
  });
  it('refuses without an http(s) endpoint, reports HTTP errors and timeouts, and logs nothing', async () => {
    const log = vi.spyOn(console, 'log');
    const err = vi.spyOn(console, 'error');
    const warn = vi.spyOn(console, 'warn');
    expect((await new HttpSink({ endpoint: null }).submit(sub())).ok).toBe(false);
    expect((await new HttpSink({ endpoint: 'javascript:alert(1)' }).submit(sub())).ok).toBe(false);
    const bad = await new HttpSink({ endpoint: 'https://x.test', fetcher: async () => ({ ok: false, status: 429 }) }).submit(sub());
    expect(bad).toMatchObject({ ok: false });
    expect(bad.message).toMatch(/429/);
    const slow = new HttpSink({
      endpoint: 'https://x.test',
      timeoutMs: 10,
      fetcher: (_u, init) =>
        new Promise((_res, rej) => {
          init.signal?.addEventListener('abort', () => rej(Object.assign(new Error('aborted'), { name: 'AbortError' })));
        }),
    });
    const t = await slow.submit(sub());
    expect(t.ok).toBe(false);
    expect(t.message).toMatch(/in time/);
    for (const spy of [log, err, warn]) for (const call of spy.mock.calls) expect(JSON.stringify(call)).not.toMatch(/secret comment|Private Name/);
  });
  it('reports a network or CORS failure honestly, without throwing, and never shows the endpoint URL', async () => {
    const log = vi.spyOn(console, 'log');
    const err = vi.spyOn(console, 'error');
    const r = await new HttpSink({ endpoint: ENDPOINT, fetcher: async () => { throw new TypeError('Failed to fetch'); } }).submit(sub());
    expect(r).toMatchObject({ ok: false, id: 'SUB-1', message: HTTP_TEXT.failed });
    expect(r.message).toMatch(/could not be confirmed/);
    expect(r.message).toMatch(/kept in this browser/);
    const all = [r.message, ...Object.values(HTTP_TEXT).map((v) => (typeof v === 'function' ? v(500) : v))];
    for (const m of all) {
      expect(m).not.toMatch(/https?:|sig=|flow\.example|logic|azure|power ?automate|microsoft|sharepoint|firebase|google/i);
    }
    for (const spy of [log, err]) expect(spy).not.toHaveBeenCalled();
  });
});

describe('getSink', () => {
  it('chooses by VITE_REVIEW_SINK, defaulting to local', () => {
    expect(sinkMode({})).toBe('local');
    expect(sinkMode({ VITE_REVIEW_SINK: 'packet' })).toBe('packet');
    expect(sinkMode({ VITE_REVIEW_SINK: 'ftp' })).toBe('local');
    const store = createReviewStorage(null);
    expect(getSink({}, store).mode).toBe('local');
    expect(getSink({ VITE_REVIEW_SINK: 'packet' }, store).mode).toBe('packet');
    expect(getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: 'https://x.test' }, store).mode).toBe('http');
  });
  it('VITE_REVIEW_HTTP_FORMAT: simple by default and for anything unknown, json only when asked', async () => {
    expect(httpFormat({})).toBe('simple');
    expect(httpFormat({ VITE_REVIEW_HTTP_FORMAT: 'simple' })).toBe('simple');
    expect(httpFormat({ VITE_REVIEW_HTTP_FORMAT: 'JSON' })).toBe('simple');
    expect(httpFormat({ VITE_REVIEW_HTTP_FORMAT: 'json' })).toBe('json');
    const plain = okFetch();
    await getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: ENDPOINT }, createReviewStorage(null), plain).submit(sub());
    expect(contentType(initOf(plain))).toBe('text/plain;charset=UTF-8');
    const json = okFetch();
    await getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: ENDPOINT, VITE_REVIEW_HTTP_FORMAT: 'json' }, createReviewStorage(null), json).submit(sub());
    expect(contentType(initOf(json))).toBe('application/json');
  });
  it('the http sink keeps a local copy even when the POST fails', async () => {
    const store = createReviewStorage(null);
    vi.stubGlobal('fetch', vi.fn(async () => { throw new Error('offline'); }));
    const r = await getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: 'https://x.test' }, store).submit(sub());
    vi.unstubAllGlobals();
    expect(r.ok).toBe(false);
    expect(store.listSubmissions()).toHaveLength(1);
  });
  it('a confirmed send leaves nothing pending', async () => {
    const store = createReviewStorage(null);
    const sink = getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: ENDPOINT }, store, okFetch(202));
    expect((await sink.submit(sub('SUB-A'))).ok).toBe(true);
    expect(store.listSubmissions().map((s) => s.submission_id)).toEqual(['SUB-A']);
    expect(pendingSubmissionIds(store)).toEqual([]);
  });
  it('a failed send stays pending and a retry re-sends the SAME submission_id and body, then clears it', async () => {
    const store = createReviewStorage(null);
    let online = false;
    const fetcher = vi.fn<FetchLike>(async () => {
      if (!online) throw new TypeError('Failed to fetch');
      return { ok: true, status: 202 };
    });
    const sink = getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: ENDPOINT }, store, fetcher);
    const first = await sink.submit(sub('SUB-A'));
    expect(first.ok).toBe(false);
    expect((await sink.submit(sub('SUB-B'))).ok).toBe(false);
    expect(pendingSubmissionIds(store)).toEqual(['SUB-A', 'SUB-B']);
    expect(pendingSubmissions(store).map((s) => s.submission_id)).toEqual(['SUB-A', 'SUB-B']);

    // still offline: nothing changes, and the reviewer is told so
    const again = await sink.resendPending!();
    expect(again).toMatchObject({ tried: 2, sent: 0 });
    expect(again.message).toMatch(/0 of 2 sent/);
    expect(pendingSubmissionIds(store)).toEqual(['SUB-A', 'SUB-B']);

    online = true;
    const done = await sink.resendPending!();
    expect(done).toMatchObject({ tried: 2, sent: 2 });
    expect(pendingSubmissionIds(store)).toEqual([]);
    const bodies = fetcher.mock.calls.map(([, init]) => JSON.parse(init.body as string).submission_id);
    // SUB-A was posted on submit, on the first retry and on the second: always the same id, never a new one
    expect(bodies.filter((id) => id === 'SUB-A')).toHaveLength(3);
    expect(new Set(bodies)).toEqual(new Set(['SUB-A', 'SUB-B']));
    const aBodies = fetcher.mock.calls.filter(([, init]) => JSON.parse(init.body as string).submission_id === 'SUB-A').map(([, init]) => init.body);
    expect(new Set(aBodies).size).toBe(1);
    expect(store.listSubmissions()).toHaveLength(2);
    expect((await sink.resendPending!()).tried).toBe(0);
  });
  it('a refusal (HTTP 400) also stays pending; a pending id whose stored copy is gone is dropped', async () => {
    const store = createReviewStorage(null);
    const sink = getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: ENDPOINT }, store, async () => ({ ok: false, status: 400 }));
    expect((await sink.submit(sub('SUB-A'))).message).toMatch(/HTTP 400/);
    expect((await sink.submit(sub('SUB-B'))).ok).toBe(false);
    store.deleteSubmission('SUB-A');
    expect(pendingSubmissions(store).map((s) => s.submission_id)).toEqual(['SUB-B']);
    expect(await sink.resendPending!()).toMatchObject({ tried: 1, sent: 0 });
    expect(pendingSubmissionIds(store)).toEqual(['SUB-B']);
  });
  it('VITE_REVIEW_HTTP_FORMAT=firebase PUTs {body, received_at} to the record path under the database URL', async () => {
    const DB = 'https://neis-review-default-rtdb.firebaseio.com';
    expect(httpFormat({ VITE_REVIEW_HTTP_FORMAT: 'firebase' })).toBe('firebase');
    const fetcher = okFetch(204);
    const s = sub('SUB-A');
    const r = await getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: `${DB}/`, VITE_REVIEW_HTTP_FORMAT: 'firebase' }, createReviewStorage(null), fetcher).submit(s);
    expect(r).toMatchObject({ ok: true, message: HTTP_TEXT.sent });
    const [url, init] = fetcher.mock.calls[0];
    expect(url).toBe(`${DB}/review/c/data_issue/SUB-A.json?print=silent`);
    expect(init).toMatchObject({ method: 'PUT', credentials: 'omit', mode: 'cors', cache: 'no-store', referrerPolicy: 'no-referrer' });
    expect(contentType(init)).toBe('application/json');
    expect(JSON.parse(init.body as string)).toEqual({ body: JSON.stringify(s), received_at: { '.sv': 'timestamp' } });
    expect(httpRequestInit(s, 'firebase').body).toBe(init.body);
  });
  it('firebase needs a bare database URL; a refusal (HTTP 401) stays pending and the re-send is byte-identical', async () => {
    for (const bad of ['https://x.firebaseio.com/review', 'http://x.firebaseio.com', 'https://x.firebaseio.com?auth=1']) {
      const h = new HttpSink({ endpoint: bad, format: 'firebase', fetcher: okFetch() });
      expect(h.configured(), bad).toBe(false);
      expect((await h.submit(sub())).message).toBe(HTTP_TEXT.noEndpoint);
    }
    const store = createReviewStorage(null);
    let status = 401;
    const fetcher = vi.fn<FetchLike>(async () => ({ ok: status < 300, status }));
    const sink = getSink({ VITE_REVIEW_SINK: 'http', VITE_REVIEW_ENDPOINT: 'https://x.firebaseio.com', VITE_REVIEW_HTTP_FORMAT: 'firebase' }, store, fetcher);
    expect((await sink.submit(sub('SUB-A'))).message).toMatch(/HTTP 401/);
    expect(pendingSubmissionIds(store)).toEqual(['SUB-A']);
    status = 204;
    expect(await sink.resendPending!()).toMatchObject({ tried: 1, sent: 1 });
    const [[u1, i1], [u2, i2]] = fetcher.mock.calls;
    expect(u2).toBe(u1);
    expect(i2.body).toBe(i1.body);
  });
  it('local and packet sinks have no pending list', () => {
    const store = createReviewStorage(null);
    expect(getSink({}, store).resendPending).toBeUndefined();
    expect(getSink({ VITE_REVIEW_SINK: 'packet' }, store).resendPending).toBeUndefined();
  });
});
