// The intake test sender (scripts/review/send-test-submission.mjs): argument parsing, the sig= masking (the full
// trigger URL is never printed), a synthetic submission the app's validator accepts, the request shaped like the
// browser's (review/sink.ts), and the report of status, body and Access-Control-Allow-Origin.

import { describe, expect, it } from 'vitest';
import { validateSubmission } from './manifest.ts';
import { httpRequestInit, httpRequestUrl } from './sink.ts';
import {
  buildTestSubmission,
  maskEndpoint,
  maskSecrets,
  parseArgs,
  requestInit,
  ruleProbes,
  run,
  targetUrl,
  TEST_ID_PREFIX,
  // @ts-expect-error: a plain ES module CLI without type declarations
} from '../../scripts/review/send-test-submission.mjs';

// a made-up signed URL (assembled from parts so no committed line looks like a real trigger URL)
const SIG = 'AbCdEf0123456789_-AbCdEf0123456789xyz';
const HOST = ['prod-00', 'westeurope', 'example', 'test'].join('.');
const URL_SIGNED = `https://${HOST}:443/workflows/abc/triggers/manual/paths/invoke?api-version=2016-06-01&sp=%2Ftriggers%2Fmanual%2Frun&sv=1.0&${'sig'}=${SIG}`;

const lines = () => {
  const out: string[] = [];
  const push = (...a: unknown[]) => out.push(a.map(String).join(' '));
  return { out, log: { log: push, warn: push, error: push } };
};

describe('maskEndpoint / maskSecrets', () => {
  it('masks the sig= value and keeps the rest readable', () => {
    const m = maskEndpoint(URL_SIGNED);
    expect(m).not.toContain(SIG);
    expect(m).toContain('sig=***');
    expect(m).toContain(HOST);
    expect(m).toContain('api-version=2016-06-01');
    expect(maskSecrets(`a ${URL_SIGNED} b`)).not.toContain(SIG);
    expect(maskSecrets('https://x.test/a?SIG=abc&b=1')).toBe('https://x.test/a?SIG=***&b=1');
    expect(maskSecrets('https://x.test/a?code=abc')).toBe('https://x.test/a?code=***');
    expect(maskSecrets('no url here')).toBe('no url here');
  });
});

describe('parseArgs', () => {
  it('reads the options, with simple as the default format', () => {
    expect(parseArgs(['--endpoint', URL_SIGNED])).toMatchObject({ endpoint: URL_SIGNED, format: 'simple', campaign: null, origin: 'https://lrcarey222.github.io', dryRun: false });
    expect(parseArgs(['--endpoint', URL_SIGNED, '--format', 'json', '--campaign', 'c1', '--origin', 'https://neiscenter.org', '--dry-run'])).toMatchObject({
      format: 'json',
      campaign: 'c1',
      origin: 'https://neiscenter.org',
      dryRun: true,
    });
  });
  it('falls back to VITE_REVIEW_ENDPOINT, so the URL can stay out of the shell history', () => {
    expect(parseArgs([], { VITE_REVIEW_ENDPOINT: URL_SIGNED }).endpoint).toBe(URL_SIGNED);
    expect(parseArgs(['--endpoint', 'https://a.test/x'], { VITE_REVIEW_ENDPOINT: URL_SIGNED }).endpoint).toBe('https://a.test/x');
  });
  it('refuses a malformed command line, and its errors never carry the signature', () => {
    expect(() => parseArgs([])).toThrow(/no endpoint/);
    expect(() => parseArgs(['--endpoint'])).toThrow(/needs a value/);
    expect(() => parseArgs(['--endpoint', URL_SIGNED, '--format', 'xml'])).toThrow(/simple, json or firebase/);
    expect(() => parseArgs(['--endpoint', URL_SIGNED, '--kind', 'case_review'])).toThrow(/data_issue or break_model/);
    expect(() => parseArgs(['--endpoint', URL_SIGNED, '--bogus'])).toThrow(/unknown argument/);
    for (const bad of [URL_SIGNED.replace('https:', 'http:'), `ftp://${HOST}/?sig=${SIG}`]) {
      let msg = '';
      try {
        parseArgs(['--endpoint', bad]);
      } catch (e) {
        msg = (e as Error).message;
      }
      expect(msg).toMatch(/https:\/\//);
      expect(msg).not.toContain(SIG);
    }
  });
});

describe('the test submission and request', () => {
  it('is synthetic, recognisable and valid', () => {
    const s = buildTestSubmission({ campaign: 'c1', now: '2027-01-01T00:00:00.000Z', uuid: () => '01234567-89ab-cdef-0123-456789abcdef' });
    expect(s.submission_id).toBe(`${TEST_ID_PREFIX}01234567-89ab-cdef-0123-456789abcdef`);
    expect(s).toMatchObject({ synthetic: true, campaign_id: 'c1', kind: 'data_issue', reviewer: { reviewer_id: 'R-TEST', name: null, anonymous: true } });
    expect(s.payload.what_is_wrong).toMatch(/^\[synthetic\]/);
    expect(validateSubmission(s).errors).toEqual([]);
    expect(validateSubmission(buildTestSubmission({ campaign: 'c1', kind: 'break_model' })).ok).toBe(true);
  });
  it('is shaped like the browser sink for both formats (plus the Origin a browser adds)', () => {
    const s = buildTestSubmission({ campaign: 'c1' });
    for (const f of ['simple', 'json'] as const) {
      const mine = requestInit(s, f, 'https://lrcarey222.github.io');
      const app = httpRequestInit(s, f);
      expect(mine.method).toBe(app.method);
      expect(mine.body).toBe(app.body);
      expect(mine.headers['Content-Type']).toBe((app.headers as Record<string, string>)['Content-Type']);
      expect(mine.headers.Origin).toBe('https://lrcarey222.github.io');
    }
  });
});

describe('run', () => {
  const reply = (status: number, body: string, acao: string | null) => async () => ({
    status,
    text: async () => body,
    headers: { get: (k: string) => (k.toLowerCase() === 'access-control-allow-origin' ? acao : null) },
  });
  it('prints status, body and the Access-Control-Allow-Origin check, never the full URL', async () => {
    const { out, log } = lines();
    const calls: [string, RequestInit][] = [];
    const ok = reply(202, '{"received":true}', 'https://lrcarey222.github.io');
    const code = await run(['--endpoint', URL_SIGNED, '--campaign', 'c1'], {
      env: {},
      log,
      fetcher: async (u: string, i: RequestInit) => {
        calls.push([u, i]);
        return ok();
      },
    });
    expect(code).toBe(0);
    expect(calls[0][0]).toBe(URL_SIGNED);
    expect((calls[0][1].headers as Record<string, string>)['Content-Type']).toBe('text/plain;charset=UTF-8');
    const text = out.join('\n');
    expect(text).toContain('status:   202');
    expect(text).toContain('{"received":true}');
    expect(text).toMatch(/Access-Control-Allow-Origin: https:\/\/lrcarey222\.github\.io \(matches/);
    expect(text).not.toContain(SIG);
    expect(text).toContain('sig=***');
  });
  it('a missing Access-Control-Allow-Origin or a non-2xx fails; a network error is reported without the signature', async () => {
    let r = lines();
    expect(await run(['--endpoint', URL_SIGNED, '--campaign', 'c1'], { env: {}, log: r.log, fetcher: reply(202, '', null) })).toBe(1);
    expect(r.out.join('\n')).toMatch(/MISSING/);
    r = lines();
    expect(await run(['--endpoint', URL_SIGNED, '--campaign', 'c1'], { env: {}, log: r.log, fetcher: reply(400, '{"received":false}', 'https://lrcarey222.github.io') })).toBe(1);
    expect(r.out.join('\n')).toContain('status:   400');
    r = lines();
    const boom = async () => {
      throw new TypeError(`fetch failed for ${URL_SIGNED}`);
    };
    expect(await run(['--endpoint', URL_SIGNED, '--campaign', 'c1'], { env: {}, log: r.log, fetcher: boom })).toBe(1);
    expect(r.out.join('\n')).not.toContain(SIG);
  });
  it('--twice sends the same submission (same id, same body) twice', async () => {
    const r = lines();
    const bodies: string[] = [];
    const ok = reply(202, '{"received":true}', 'https://lrcarey222.github.io');
    const code = await run(['--endpoint', URL_SIGNED, '--campaign', 'c1', '--twice'], {
      env: {},
      log: r.log,
      fetcher: async (_u: string, i: RequestInit) => {
        bodies.push(i.body as string);
        return ok();
      },
    });
    expect(code).toBe(0);
    expect(bodies).toHaveLength(2);
    expect(bodies[0]).toBe(bodies[1]);
    expect(JSON.parse(bodies[0]).submission_id).toMatch(/^SUB-TEST-/);
    expect(parseArgs(['--endpoint', URL_SIGNED, '--twice']).twice).toBe(true);
  });
  it('--dry-run sends nothing; a bad command line exits 2', async () => {
    const r = lines();
    let called = false;
    expect(
      await run(['--endpoint', URL_SIGNED, '--campaign', 'c1', '--dry-run'], {
        env: {},
        log: r.log,
        fetcher: async () => {
          called = true;
          throw new Error('no');
        },
      }),
    ).toBe(0);
    expect(called).toBe(false);
    expect(r.out.join('\n')).not.toContain(SIG);
    expect(await run(['--format', 'xml'], { env: {}, log: lines().log })).toBe(2);
  });
});

describe('--format firebase', () => {
  const DB = 'https://neis-review-default-rtdb.firebaseio.com';
  const fixed = () => buildTestSubmission({ campaign: 'c1', now: '2027-01-01T00:00:00.000Z', uuid: () => '01234567-89ab-cdef-0123-456789abcdef' });
  const reply = (status: number) => async () => ({ status, text: async () => '', headers: { get: (k: string) => (k.toLowerCase() === 'access-control-allow-origin' ? '*' : null) } });

  it('takes the bare database URL, and the format from VITE_REVIEW_HTTP_FORMAT', () => {
    expect(parseArgs(['--endpoint', DB, '--format', 'firebase'])).toMatchObject({ format: 'firebase', checkRules: false });
    expect(parseArgs([], { VITE_REVIEW_ENDPOINT: DB, VITE_REVIEW_HTTP_FORMAT: 'firebase' }).format).toBe('firebase');
    expect(parseArgs(['--format', 'json'], { VITE_REVIEW_ENDPOINT: DB, VITE_REVIEW_HTTP_FORMAT: 'firebase' }).format).toBe('json');
    expect(() => parseArgs(['--endpoint', `${DB}/review`, '--format', 'firebase'])).toThrow(/bare database URL/);
    expect(() => parseArgs(['--endpoint', DB, '--check-rules'])).toThrow(/firebase only/);
  });
  it('writes under review_test, never the live node, shaped like the browser sink', () => {
    const s = fixed();
    const o = parseArgs(['--endpoint', DB, '--format', 'firebase']);
    expect(targetUrl(o, s)).toBe(`${DB}/review_test/c1/data_issue/${s.submission_id}.json?print=silent`);
    expect(httpRequestUrl(DB, s, 'firebase')).toBe(`${DB}/review/c1/data_issue/${s.submission_id}.json?print=silent`);
    const mine = requestInit(s, 'firebase', 'https://lrcarey222.github.io');
    const app = httpRequestInit(s, 'firebase');
    expect(mine.method).toBe('PUT');
    expect(mine.body).toBe(app.body);
    expect(JSON.parse(mine.body)).toEqual({ body: JSON.stringify(s), received_at: { '.sv': 'timestamp' } });
  });
  it('--check-rules expects five refusals: a changed body, the live node, an unknown campaign and two reads', () => {
    const s = fixed();
    const probes = ruleProbes(parseArgs(['--endpoint', DB, '--format', 'firebase', '--check-rules']), s);
    expect(probes).toHaveLength(5);
    expect(JSON.parse(JSON.parse(probes[0].init.body).body).payload.what_is_wrong).toMatch(/\(changed\)$/);
    expect(probes[0].url).toBe(targetUrl({ endpoint: DB, format: 'firebase' }, s));
    expect(probes[1].url).toContain('/review/c1/');
    expect(probes[2].url).toContain('/review_test/zz_not_a_campaign/');
    expect(probes.slice(3).map((p: { init: RequestInit }) => p.init.method)).toEqual(['GET', 'GET']);
  });
  it('passes when the send succeeds and every probe is refused; fails when any probe gets through', async () => {
    const statuses = (probe: number) => {
      const seen: [string, string][] = [];
      return {
        seen,
        fetcher: async (u: string, i: RequestInit) => {
          seen.push([String(i.method), u]);
          return (seen.length <= 2 ? reply(204) : reply(probe))();
        },
      };
    };
    let f = statuses(401);
    let r = lines();
    expect(await run(['--endpoint', DB, '--format', 'firebase', '--campaign', 'c1', '--twice', '--check-rules'], { env: {}, log: r.log, fetcher: f.fetcher })).toBe(0);
    expect(f.seen.map(([m]) => m)).toEqual(['PUT', 'PUT', 'PUT', 'PUT', 'PUT', 'GET', 'GET']);
    expect(r.out.join('\n')).toMatch(/delete the test record review_test\/c1\/data_issue\/SUB-TEST-/);
    f = statuses(200);
    r = lines();
    expect(await run(['--endpoint', DB, '--format', 'firebase', '--campaign', 'c1', '--twice', '--check-rules'], { env: {}, log: r.log, fetcher: f.fetcher })).toBe(1);
    expect(r.out.join('\n')).toMatch(/FAIL {2}reading the whole database is refused \(HTTP 200\)/);
  });
});
