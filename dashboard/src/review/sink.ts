// Where a finished submission goes (docs/QC_SYSTEM_DESIGN.md 5 step 1, 7). Three sinks, chosen at build
// time by VITE_REVIEW_SINK (default 'local'):
// - local:  stays in this browser (storage.ts); the reviewer can download a packet later.
// - packet: also downloads a JSON packet the reviewer sends to NEIS by hand.
// - http:   POSTs the JSON to VITE_REVIEW_ENDPOINT (a public, write-only URL; no credentials, no cookies,
//           a 15 s timeout). The receiving service validates, rate-limits and stores; the CSP must allow it.
//           VITE_REVIEW_HTTP_FORMAT picks the request shape: 'simple' (default) sends the JSON text as
//           text/plain, a CORS "simple request" with no preflight (what a Power Automate HTTP trigger can take,
//           docs/QC_POWER_AUTOMATE.md); 'json' sends application/json, for a backend that answers preflights;
//           'firebase' PUTs the submission to a Firebase Realtime Database (VITE_REVIEW_ENDPOINT is then the
//           database URL, which is public by design: its security rules allow adding, never reading; see
//           firebaseIntake.ts and docs/QC_FIREBASE.md). Any 2xx is success. Every submission is kept locally first and listed as pending until a 2xx comes
//           back, so a failed send can be repeated with the SAME submission_id (resendPending; the receiver
//           writes idempotently by that id).
// No secrets, no third-party SDK, and payloads and the endpoint URL are never logged or shown.

import { firebaseRecord, firebaseRecordUrl, isDatabaseUrl } from './firebaseIntake.ts';
import type { Submission } from './model.ts';
import { downloadText } from '../lib/download.ts';
import { pseudonymReviewerCode } from './privacy.ts';
import { reviewStorage, type ReviewStorage } from './storage.ts';

export type SinkMode = 'local' | 'packet' | 'http';

export interface SinkResult {
  ok: boolean;
  id: string;
  message: string;
}

export interface ResendResult {
  /** How many pending submissions were tried, and how many of them the endpoint accepted. */
  tried: number;
  sent: number;
  message: string;
}

export interface SubmissionSink {
  mode: SinkMode;
  submit(sub: Submission): Promise<SinkResult>;
  /** http mode only: send again every submission stored here whose send was never confirmed (same ids). */
  resendPending?(): Promise<ResendResult>;
}

export const PACKET_SCHEMA = 'aib-review-packet';

export interface ReviewPacket {
  schema: typeof PACKET_SCHEMA;
  schema_version: 1;
  reviewer_id: string;
  submissions: Submission[];
}

/** A packet of one reviewer's submissions (the reviewer id of the first; mixed reviewers are refused). */
export function buildPacket(subs: readonly Submission[]): ReviewPacket {
  if (subs.length === 0) throw new Error('a packet needs at least one submission');
  const rid = subs[0].reviewer.reviewer_id;
  if (subs.some((s) => s.reviewer.reviewer_id !== rid)) throw new Error('a packet holds one reviewer’s submissions');
  return { schema: PACKET_SCHEMA, schema_version: 1, reviewer_id: rid, submissions: [...subs] };
}

/** The packet's file name: pseudonymous code and the submission time (no name, no email). */
export function packetFileName(p: ReviewPacket): string {
  const last = p.submissions.map((s) => s.submitted_at ?? s.created_at).sort().at(-1) ?? 'undated';
  return `aib-review-${pseudonymReviewerCode(p.reviewer_id)}-${last.slice(0, 19).replace(/[^0-9T]/g, '')}.json`;
}

const stamp = (sub: Submission): Submission => ({ ...sub });

export class LocalSink implements SubmissionSink {
  readonly mode = 'local' as const;
  private readonly store: ReviewStorage;
  constructor(store: ReviewStorage = reviewStorage()) {
    this.store = store;
  }
  async submit(sub: Submission): Promise<SinkResult> {
    const saved = this.store.saveSubmission(stamp(sub));
    return saved
      ? { ok: true, id: sub.submission_id, message: 'Saved in this browser. Nothing has been sent.' }
      : { ok: true, id: sub.submission_id, message: 'Kept for this visit only (browser storage is unavailable): download a packet before you leave.' };
  }
}

export class PacketSink implements SubmissionSink {
  readonly mode = 'packet' as const;
  private readonly store: ReviewStorage | null;
  private readonly download: (text: string, filename: string, type?: string) => void;
  constructor(opts: { store?: ReviewStorage | null; download?: (text: string, filename: string, type?: string) => void } = {}) {
    this.store = opts.store === undefined ? reviewStorage() : opts.store;
    this.download = opts.download ?? downloadText;
  }
  async submit(sub: Submission): Promise<SinkResult> {
    try {
      this.store?.saveSubmission(stamp(sub));
      const packet = buildPacket([sub]);
      this.download(JSON.stringify(packet, null, 2), packetFileName(packet), 'application/json');
      return { ok: true, id: sub.submission_id, message: 'A packet file was downloaded: send it to NEIS.' };
    } catch (e) {
      return { ok: false, id: sub.submission_id, message: `The packet could not be built (${e instanceof Error ? e.message : 'unknown error'}).` };
    }
  }
}

export type FetchLike = (url: string, init: RequestInit) => Promise<{ ok: boolean; status: number }>;

/**
 * How the POST is shaped (VITE_REVIEW_HTTP_FORMAT). 'simple': the same JSON text with Content-Type
 * text/plain;charset=UTF-8, a CORS "simple request" that needs no preflight. 'json': Content-Type
 * application/json, which makes the browser send an OPTIONS preflight the backend must answer. 'firebase': a PUT of
 * {body: <the JSON text>, received_at: <server time>} to the record's own path in a Firebase Realtime Database
 * (firebaseIntake.ts); the database answers the preflight itself.
 */
export type HttpFormat = 'simple' | 'json' | 'firebase';
export const SIMPLE_CONTENT_TYPE = 'text/plain;charset=UTF-8';
export const JSON_CONTENT_TYPE = 'application/json';

/** The build's request format: 'json' or 'firebase' only when VITE_REVIEW_HTTP_FORMAT says so; anything else is 'simple'. */
export function httpFormat(env: Record<string, unknown> | undefined = import.meta.env): HttpFormat {
  const f = env?.VITE_REVIEW_HTTP_FORMAT;
  return f === 'json' || f === 'firebase' ? f : 'simple';
}

const asFormat = (f: unknown): HttpFormat => (f === 'json' || f === 'firebase' ? f : 'simple');

/** The fetch options for one submission: no credentials, no cookies, no referrer, no cache. */
export function httpRequestInit(sub: Submission, format: HttpFormat, signal?: AbortSignal): RequestInit {
  return {
    method: format === 'firebase' ? 'PUT' : 'POST',
    headers: { 'Content-Type': format === 'simple' ? SIMPLE_CONTENT_TYPE : JSON_CONTENT_TYPE },
    body: format === 'firebase' ? JSON.stringify(firebaseRecord(sub)) : JSON.stringify(sub),
    credentials: 'omit',
    mode: 'cors',
    cache: 'no-store',
    referrerPolicy: 'no-referrer',
    ...(signal ? { signal } : {}),
  };
}

/** The URL one submission goes to: the endpoint itself, or for 'firebase' the record's path under the database URL. */
export function httpRequestUrl(endpoint: string, sub: Submission, format: HttpFormat): string {
  return format === 'firebase' ? firebaseRecordUrl(endpoint, sub) : endpoint;
}

/** Whether a status is success: any 2xx (a flow answers 202, a function 201, Firebase 204 with print=silent). */
export const isSuccessStatus = (status: number): boolean => Number.isInteger(status) && status >= 200 && status < 300;

const KEPT = 'it is kept in this browser and can be sent again from the review overview';
/** Reviewer-facing messages. None names the endpoint, its host or the service behind it. */
export const HTTP_TEXT = {
  sent: 'Sent to NEIS.',
  noEndpoint: `No review endpoint is configured for this build; your answer is kept in this browser. Download your answers from the review overview and send the file to NEIS.`,
  refused: (status: number) => `NEIS’s review service refused the submission (HTTP ${status}); ${KEPT}.`,
  timeout: `NEIS’s review service did not answer in time; ${KEPT} (sending twice is harmless).`,
  failed: `Sending could not be confirmed; ${KEPT} (sending twice is harmless).`,
} as const;

export class HttpSink implements SubmissionSink {
  readonly mode = 'http' as const;
  private readonly endpoint: string | null;
  private readonly fetcher: FetchLike;
  private readonly timeoutMs: number;
  readonly format: HttpFormat;
  constructor(opts: { endpoint?: string | null; fetcher?: FetchLike; timeoutMs?: number; format?: HttpFormat } = {}) {
    this.endpoint = opts.endpoint ?? null;
    this.fetcher = opts.fetcher ?? ((u, i) => fetch(u, i));
    this.timeoutMs = opts.timeoutMs ?? 15_000;
    this.format = asFormat(opts.format);
  }
  /** Whether an http(s) endpoint is configured, for 'firebase' a bare database URL (the URL itself is never exposed). */
  configured(): boolean {
    if (!this.endpoint) return false;
    return this.format === 'firebase' ? isDatabaseUrl(this.endpoint) : /^https?:\/\//.test(this.endpoint);
  }
  /**
   * Send one submission. The body is JSON.stringify(sub) unchanged (for 'firebase', wrapped as the record's body), so
   * sending the same stored submission again re-sends the same submission_id and the same text. A network or CORS failure (fetch rejects) and a timeout are reported, never thrown.
   */
  async submit(sub: Submission): Promise<SinkResult> {
    if (!this.endpoint || !this.configured()) return { ok: false, id: sub.submission_id, message: HTTP_TEXT.noEndpoint };
    const ctl = typeof AbortController === 'function' ? new AbortController() : null;
    const timer = ctl ? setTimeout(() => ctl.abort(), this.timeoutMs) : null;
    try {
      const res = await this.fetcher(httpRequestUrl(this.endpoint, sub, this.format), httpRequestInit(sub, this.format, ctl?.signal));
      return isSuccessStatus(res.status)
        ? { ok: true, id: sub.submission_id, message: HTTP_TEXT.sent }
        : { ok: false, id: sub.submission_id, message: HTTP_TEXT.refused(res.status) };
    } catch (e) {
      const aborted = (e as { name?: string })?.name === 'AbortError';
      return { ok: false, id: sub.submission_id, message: aborted ? HTTP_TEXT.timeout : HTTP_TEXT.failed };
    } finally {
      if (timer) clearTimeout(timer);
    }
  }
}

// ---- the pending list: submissions stored here whose send has not been confirmed (http mode) -------------------

/** A draft slot of the review store that holds the pending submission ids (never a campaign or kind of its own). */
const PENDING_SLOT: [string, string, string] = ['_sink', 'http_pending', 'ids'];

/** The ids of submissions whose send was never confirmed by a 2xx, in the order they were first tried. */
export function pendingSubmissionIds(store: ReviewStorage): string[] {
  const v = store.loadDraft<unknown>(...PENDING_SLOT);
  return Array.isArray(v) ? v.filter((x): x is string => typeof x === 'string' && x.length > 0) : [];
}

function setPending(store: ReviewStorage, ids: readonly string[]): void {
  if (ids.length) store.saveDraft(...PENDING_SLOT, [...new Set(ids)]);
  else store.deleteDraft(...PENDING_SLOT);
}

function markPending(store: ReviewStorage, id: string): void {
  const ids = pendingSubmissionIds(store);
  if (!ids.includes(id)) setPending(store, [...ids, id]);
}

function clearPending(store: ReviewStorage, id: string): void {
  const ids = pendingSubmissionIds(store);
  if (ids.includes(id)) setPending(store, ids.filter((x) => x !== id));
}

/** The stored submissions still pending (read only; an id whose stored copy is gone is skipped). */
export function pendingSubmissions(store: ReviewStorage): Submission[] {
  const ids = pendingSubmissionIds(store);
  if (!ids.length) return [];
  const byId = new Map(store.listSubmissions().map((s) => [s.submission_id, s]));
  return ids.filter((id) => byId.has(id)).map((id) => byId.get(id) as Submission);
}

/**
 * The http-mode sink: store locally, list as pending, POST, and clear the pending mark only on a 2xx. A failed
 * send stays pending; resendPending() sends each pending submission again exactly as stored (same submission_id).
 */
export function httpDeliverySink(http: HttpSink, store: ReviewStorage): SubmissionSink & { resendPending(): Promise<ResendResult> } {
  const local = new LocalSink(store);
  const send = async (sub: Submission): Promise<SinkResult> => {
    const r = await http.submit(sub);
    if (r.ok) clearPending(store, sub.submission_id);
    return r;
  };
  return {
    mode: 'http',
    async submit(sub) {
      await local.submit(sub);
      markPending(store, sub.submission_id);
      return send(sub);
    },
    async resendPending() {
      const subs = pendingSubmissions(store);
      // drop ids whose stored copy is gone (nothing left to send)
      setPending(store, subs.map((s) => s.submission_id));
      let sent = 0;
      let last: SinkResult | null = null;
      for (const s of subs) {
        const r = await send(s);
        if (r.ok) sent++;
        else last = r;
      }
      const tried = subs.length;
      const message =
        tried === 0
          ? 'Nothing is waiting to be sent.'
          : sent === tried
            ? `${tried === 1 ? 'The answer was' : `All ${tried} answers were`} sent to NEIS.`
            : `${sent} of ${tried} sent. ${last?.message ?? ''}`.trim();
      return { tried, sent, message };
    },
  };
}

/** The build's sink mode (VITE_REVIEW_SINK; anything unknown is 'local'). */
export function sinkMode(env: Record<string, unknown> | undefined = import.meta.env): SinkMode {
  const m = env?.VITE_REVIEW_SINK;
  return m === 'packet' || m === 'http' ? m : 'local';
}

/**
 * The sink of this build. An http sink keeps a local copy first and lists the submission as pending until the
 * endpoint answers 2xx, so nothing is lost when the POST fails and resendPending() can send it again.
 */
export function getSink(env: Record<string, unknown> | undefined = import.meta.env, store?: ReviewStorage, fetcher?: FetchLike): SubmissionSink {
  const mode = sinkMode(env);
  if (mode === 'packet') return new PacketSink({ store: store ?? reviewStorage() });
  if (mode === 'http') {
    const http = new HttpSink({ endpoint: typeof env?.VITE_REVIEW_ENDPOINT === 'string' ? env.VITE_REVIEW_ENDPOINT : null, format: httpFormat(env), fetcher });
    return httpDeliverySink(http, store ?? reviewStorage());
  }
  return new LocalSink(store ?? reviewStorage());
}
