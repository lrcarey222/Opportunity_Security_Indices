// The rapid-fire round (/review/rapid; docs/QC_REVIEWER_GUIDE.md "Rapid fire"): about 30 short statements drawn
// from the Explorer's results (public/data/review/rapid_fire.json, model.ts RapidFireFile), one at a time, each
// rated on a five-point scale or skipped. This file is the round's logic, kept apart from the page so it can be
// tested without a browser:
// - the order: shuffled deterministically per reviewer (seed = reviewer_id + set_sha256), so order effects spread
//   across reviewers and a reload shows the same order;
// - the reducer: answer (auto-advances), skip, back, end early, resume, reveal, comments on the review screen. Ending
//   early only pauses the round: the Explorer's basis stays hidden and Resume continues. Reveal (or answering the
//   last statement) shows the basis; from then on the round is closed: the answers given are final and Resume is
//   gone, so no answer is ever given after seeing the Explorer's reasons for another;
// - the draft: what is saved in the browser after every change and restored on return (a draft for a different
//   statement set is discarded, never mixed);
// - the payload builder (one rapid_fire submission per round, also when ended early) and its validation (the
//   export CLI and the admin dashboard run it through manifest.ts validateSubmission).
// The Explorer's basis for a statement is never part of the state: the page shows it only on the review screen.
// Pure: no IO, no clock, no Math.random (callers pass times in milliseconds).

import { hashString, seededRandom } from './assign.ts';
import { RAPID_FIRE_RATINGS, RAPID_FIRE_SKIP, type RapidFireAnswer, type RapidFireEntry, type RapidFirePayload, type RapidFireRating, type RapidFireStatement } from './model.ts';

/** The answers a round accepts: the five ratings and a skip. */
export const RAPID_FIRE_ANSWERS: readonly RapidFireAnswer[] = [...RAPID_FIRE_RATINGS, RAPID_FIRE_SKIP];
/** Keyboard: 1-5 rate (1 = strongly disagree), S skips. */
export const RAPID_FIRE_KEYS: Readonly<Record<string, RapidFireAnswer>> = {
  '1': 'strongly_disagree',
  '2': 'disagree',
  '3': 'neutral',
  '4': 'agree',
  '5': 'strongly_agree',
  s: RAPID_FIRE_SKIP,
  S: RAPID_FIRE_SKIP,
};
/** The number key of each rating (shown on its button). */
export const RAPID_FIRE_KEY_OF: Readonly<Record<RapidFireRating, string>> = { strongly_disagree: '1', disagree: '2', neutral: '3', agree: '4', strongly_agree: '5' };
/** Longest comment kept per statement. */
export const RAPID_FIRE_COMMENT_MAX = 2000;
const SHA_RE = /^[0-9a-f]{64}$/;

export const isRapidFireAnswer = (x: unknown): x is RapidFireAnswer => typeof x === 'string' && (RAPID_FIRE_ANSWERS as readonly string[]).includes(x);
export const isRapidFireRating = (x: unknown): x is RapidFireRating => typeof x === 'string' && (RAPID_FIRE_RATINGS as readonly string[]).includes(x);

// ---- order -------------------------------------------------------------------------------------------------------

/** The seed of a reviewer's order for a statement set. */
export const rapidFireSeed = (reviewerId: string, setSha256: string): string => `${reviewerId}|${setSha256}`;

/**
 * The statement ids in the order this reviewer sees them: a Fisher-Yates shuffle of the ids sorted first (so the
 * order depends only on the set and the seed, not on the file's order), driven by a seeded generator.
 */
export function shuffleStatementIds(ids: readonly string[], seed: string): string[] {
  const out = [...new Set(ids)].sort();
  const rand = seededRandom(hashString(seed));
  for (let i = out.length - 1; i > 0; i--) {
    const j = Math.floor(rand() * (i + 1));
    [out[i], out[j]] = [out[j], out[i]];
  }
  return out;
}

// ---- state -------------------------------------------------------------------------------------------------------

export type RapidFirePhase = 'answering' | 'review' | 'submitted';

export interface RapidFireState {
  version: 1;
  set_sha256: string;
  /** Statement ids in the order shown. */
  order: string[];
  /** 0-based position of the statement on screen (order.length once past the last). */
  index: number;
  phase: RapidFirePhase;
  answers: Record<string, RapidFireAnswer>;
  /** Milliseconds from showing to answering; null when unknown (the statement was on screen when the page was reloaded). */
  response_ms: Record<string, number | null>;
  comments: Record<string, string>;
  /** Assigned review cases still open when the round started. */
  open_cases_at_start: number;
  /** When the current statement was shown (the caller's clock, ms); not meaningful across a reload. */
  shown_at: number | null;
  /** The position that was on screen when the draft was restored: its answer time is unknown. */
  restored_index: number | null;
  /**
   * Positions before this one are final: the review screen has shown the Explorer's basis for them, so Back and
   * Resume never return to them (an answer given after seeing the basis would not be an instinctive one).
   */
  locked: number;
  /** The review screen has shown the Explorer's basis: the round is closed (no more answers, no Resume). */
  revealed: boolean;
}

/** A new round for a reviewer over a statement set. */
export function initialRapidFireState(statementIds: readonly string[], opts: { reviewer_id: string; set_sha256: string; open_cases_at_start: number }): RapidFireState {
  return {
    version: 1,
    set_sha256: opts.set_sha256,
    order: shuffleStatementIds(statementIds, rapidFireSeed(opts.reviewer_id, opts.set_sha256)),
    index: 0,
    phase: 'answering',
    answers: {},
    response_ms: {},
    comments: {},
    open_cases_at_start: Math.max(0, Math.floor(opts.open_cases_at_start || 0)),
    shown_at: null,
    restored_index: null,
    locked: 0,
    revealed: false,
  };
}

export type RapidFireAction =
  | { type: 'shown'; at: number }
  | { type: 'answer'; answer: RapidFireAnswer; at?: number | null }
  | { type: 'back' }
  | { type: 'goto'; index: number }
  | { type: 'end' }
  | { type: 'resume' }
  | { type: 'reveal' }
  | { type: 'comment'; id: string; text: string }
  | { type: 'submitted' };

/** The first position without an answer (order.length when every statement has one). */
export const firstUnanswered = (s: Pick<RapidFireState, 'order' | 'answers'>): number => {
  const i = s.order.findIndex((id) => !s.answers[id]);
  return i < 0 ? s.order.length : i;
};

/** Statements answered or skipped. */
export const nAnswered = (s: Pick<RapidFireState, 'order' | 'answers'>): number => s.order.filter((id) => !!s.answers[id]).length;
/** Statements given a rating (skips not counted). */
export const nRated = (s: Pick<RapidFireState, 'order' | 'answers'>): number => s.order.filter((id) => isRapidFireRating(s.answers[id])).length;
/** Every statement answered or skipped. */
export const isComplete = (s: Pick<RapidFireState, 'order' | 'answers'>): boolean => s.order.length > 0 && nAnswered(s) === s.order.length;

/**
 * The next state. An answer records the statement on screen and moves to the next one (to the review screen
 * after the last); Back goes to the previous statement to revise it; End goes to the review screen at once;
 * Resume returns from the review screen to the first statement without an answer. Nothing changes once submitted
 * except a comment, which is ignored too (the submission is final).
 */
export function rapidFireReducer(s: RapidFireState, a: RapidFireAction): RapidFireState {
  if (s.phase === 'submitted') return s;
  switch (a.type) {
    case 'shown':
      return s.phase === 'answering' ? { ...s, shown_at: a.at } : s;
    case 'answer': {
      if (s.phase !== 'answering' || s.revealed || s.index >= s.order.length || s.index < s.locked || !isRapidFireAnswer(a.answer)) return s;
      const id = s.order[s.index];
      const unknown = s.restored_index === s.index || s.shown_at === null || a.at === null || a.at === undefined;
      const ms = unknown ? null : Math.max(0, Math.round((a.at as number) - (s.shown_at as number)));
      const index = s.index + 1;
      const next = { ...s, answers: { ...s.answers, [id]: a.answer }, response_ms: { ...s.response_ms, [id]: ms } };
      const done = index >= s.order.length;
      return {
        ...next,
        index,
        phase: done ? 'review' : 'answering',
        shown_at: null,
        restored_index: s.restored_index === s.index ? null : s.restored_index,
        locked: done ? Math.max(s.locked, firstUnanswered(next)) : s.locked,
        // the last statement answered: the review screen shows the reasons at once
        revealed: done,
      };
    }
    case 'back': {
      // only during the round: from the review screen the way on is Resume
      if (s.phase !== 'answering' || s.index <= s.locked) return s;
      return { ...s, index: Math.min(s.index, s.order.length) - 1, shown_at: null };
    }
    case 'goto': {
      if (s.revealed || !Number.isInteger(a.index) || a.index < s.locked || a.index >= s.order.length) return s;
      return { ...s, index: a.index, phase: 'answering', shown_at: null };
    }
    case 'end':
      // a pause: the review screen offers Resume or Reveal; a round with every statement answered is revealed at once
      return isComplete(s) ? { ...s, phase: 'review', shown_at: null, revealed: true, locked: Math.max(s.locked, firstUnanswered(s)) } : { ...s, phase: 'review', shown_at: null };
    case 'resume': {
      const index = firstUnanswered(s);
      return s.revealed || index >= s.order.length ? s : { ...s, index, phase: 'answering', shown_at: null };
    }
    case 'reveal':
      return s.phase !== 'review' || s.revealed ? s : { ...s, revealed: true, locked: Math.max(s.locked, firstUnanswered(s)) };
    case 'comment': {
      if (!s.order.includes(a.id)) return s;
      const text = String(a.text ?? '').slice(0, RAPID_FIRE_COMMENT_MAX);
      const comments = { ...s.comments };
      if (text) comments[a.id] = text;
      else delete comments[a.id];
      return { ...s, comments };
    }
    case 'submitted':
      return { ...s, phase: 'submitted', shown_at: null };
  }
}

// ---- draft -------------------------------------------------------------------------------------------------------

const isObj = (x: unknown): x is Record<string, unknown> => typeof x === 'object' && x !== null && !Array.isArray(x);

/** What is saved in the browser (the state without the clock reading). */
export function draftOf(s: RapidFireState): RapidFireState {
  return { ...s, shown_at: null };
}

/**
 * The round to continue from a stored draft: null when there is none, it is unreadable, or it was made for a
 * different statement set or order (the statements changed: the round starts again rather than mixing sets).
 * A submitted draft is not restored either (a new round starts). Answers to unknown statements are dropped.
 */
export function restoreRapidFireState(raw: unknown, expected: { set_sha256: string; order: readonly string[] }): RapidFireState | null {
  if (!isObj(raw) || raw.version !== 1 || raw.set_sha256 !== expected.set_sha256) return null;
  const order = Array.isArray(raw.order) ? raw.order.filter((x): x is string => typeof x === 'string') : [];
  if (order.length !== expected.order.length || order.some((id, i) => id !== expected.order[i])) return null;
  if (raw.phase === 'submitted') return null;
  const answers: Record<string, RapidFireAnswer> = {};
  const response_ms: Record<string, number | null> = {};
  const comments: Record<string, string> = {};
  const ra = isObj(raw.answers) ? raw.answers : {};
  const rm = isObj(raw.response_ms) ? raw.response_ms : {};
  const rc = isObj(raw.comments) ? raw.comments : {};
  for (const id of order) {
    if (isRapidFireAnswer(ra[id])) {
      answers[id] = ra[id] as RapidFireAnswer;
      const ms = rm[id];
      response_ms[id] = typeof ms === 'number' && Number.isFinite(ms) && ms >= 0 ? ms : null;
    }
    if (typeof rc[id] === 'string' && rc[id]) comments[id] = (rc[id] as string).slice(0, RAPID_FIRE_COMMENT_MAX);
  }
  const rawIndex = typeof raw.index === 'number' && Number.isInteger(raw.index) ? raw.index : 0;
  const index = Math.max(0, Math.min(order.length, rawIndex));
  const phase: RapidFirePhase = raw.phase === 'review' || index >= order.length ? 'review' : 'answering';
  const open = typeof raw.open_cases_at_start === 'number' && Number.isFinite(raw.open_cases_at_start) ? Math.max(0, Math.floor(raw.open_cases_at_start)) : 0;
  const first = firstUnanswered({ order, answers });
  const rawLocked = typeof raw.locked === 'number' && Number.isInteger(raw.locked) ? raw.locked : 0;
  // a revealed round stays closed after a reload (and a round with every statement answered is revealed)
  const revealed = phase === 'review' && (raw.revealed === true || first >= order.length);
  const locked = revealed ? first : Math.max(0, Math.min(rawLocked, first));
  return {
    version: 1,
    set_sha256: expected.set_sha256,
    order,
    index: Math.max(index, locked),
    phase,
    answers,
    response_ms,
    comments,
    open_cases_at_start: open,
    shown_at: null,
    restored_index: phase === 'answering' ? Math.max(index, locked) : null,
    locked,
    revealed,
  };
}

// ---- payload -----------------------------------------------------------------------------------------------------

/**
 * The submission payload of a round: one entry per statement answered or skipped, in the order shown, with the
 * statement's sha256 as built (so a later rebuild cannot silently re-point an answer). Statements not reached
 * when a round is ended early have no entry; `completed` says whether every statement has one.
 */
export function toRapidFirePayload(s: RapidFireState, statements: readonly Pick<RapidFireStatement, 'id' | 'statement_sha256'>[]): RapidFirePayload {
  const sha = new Map(statements.map((x) => [x.id, x.statement_sha256]));
  const entries: RapidFireEntry[] = [];
  s.order.forEach((id, i) => {
    const answer = s.answers[id];
    if (!answer || !sha.has(id)) return;
    const comment = (s.comments[id] ?? '').trim();
    entries.push({ statement_id: id, statement_sha256: sha.get(id) as string, answer, position: i + 1, response_ms: s.response_ms[id] ?? null, comment: comment || null });
  });
  return { set_sha256: s.set_sha256, order: [...s.order], entries, completed: entries.length === s.order.length && s.order.length > 0, open_cases_at_start: s.open_cases_at_start };
}

/** Why a round cannot be submitted yet (empty when it can): at least one statement answered or skipped, and the
 *  round finished (the review screen has shown the reasons). */
export function rapidFireSubmitErrors(s: Pick<RapidFireState, 'order' | 'answers' | 'revealed'>): string[] {
  if (nAnswered(s) === 0) return ['Answer or skip at least one statement before you send the round.'];
  return s.revealed ? [] : ['Finish the round before you send it.'];
}

/**
 * Problems with a rapid_fire payload (empty when valid): manifest.ts validateSubmission calls this for the kind.
 * `at` prefixes each message ("submission SUB-...").
 */
export function rapidFirePayloadErrors(p: unknown, at = 'payload'): string[] {
  const e: string[] = [];
  if (!isObj(p)) return [`${at}: not an object`];
  if (typeof p.set_sha256 !== 'string' || !SHA_RE.test(p.set_sha256)) e.push(`${at}.set_sha256: a sha256 is required`);
  const order = Array.isArray(p.order) && p.order.every((x) => typeof x === 'string' && x.length > 0) ? (p.order as string[]) : null;
  if (!order || order.length === 0) e.push(`${at}.order: a non-empty list of statement ids is required`);
  else if (new Set(order).size !== order.length) e.push(`${at}.order: a statement id is listed twice`);
  if (!Array.isArray(p.entries)) e.push(`${at}.entries: a list is required`);
  if (typeof p.completed !== 'boolean') e.push(`${at}.completed: true or false is required`);
  if (typeof p.open_cases_at_start !== 'number' || !Number.isInteger(p.open_cases_at_start) || p.open_cases_at_start < 0) e.push(`${at}.open_cases_at_start: a whole number of 0 or more is required`);
  if (!Array.isArray(p.entries)) return e;
  const seen = new Set<string>();
  p.entries.forEach((x, i) => {
    const w = `${at}.entries[${i}]`;
    if (!isObj(x)) {
      e.push(`${w}: not an object`);
      return;
    }
    const id = typeof x.statement_id === 'string' && x.statement_id ? x.statement_id : null;
    if (!id) e.push(`${w}.statement_id: required`);
    else {
      if (seen.has(id)) e.push(`${w}: statement ${id} is answered twice`);
      seen.add(id);
      if (order && !order.includes(id)) e.push(`${w}: statement ${id} is not in the order shown`);
    }
    if (typeof x.statement_sha256 !== 'string' || !SHA_RE.test(x.statement_sha256)) e.push(`${w}.statement_sha256: a sha256 is required`);
    if (!isRapidFireAnswer(x.answer)) e.push(`${w}.answer: one of ${RAPID_FIRE_ANSWERS.join(', ')}`);
    if (typeof x.position !== 'number' || !Number.isInteger(x.position) || x.position < 1 || (order !== null && x.position > order.length)) e.push(`${w}.position: a position in the order shown is required`);
    else if (order && id && order[x.position - 1] !== id) e.push(`${w}.position: statement ${id} was not shown at position ${x.position}`);
    if (x.response_ms !== null && x.response_ms !== undefined && (typeof x.response_ms !== 'number' || !Number.isFinite(x.response_ms) || x.response_ms < 0)) e.push(`${w}.response_ms: null or a time of 0 or more`);
    if (x.comment !== null && x.comment !== undefined && typeof x.comment !== 'string') e.push(`${w}.comment: text or null`);
  });
  if (p.completed === true && order && Array.isArray(p.entries) && p.entries.length !== order.length) e.push(`${at}.completed: a completed round has an entry for every statement`);
  return e;
}
