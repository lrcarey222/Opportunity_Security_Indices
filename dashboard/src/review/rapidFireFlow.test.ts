// The rapid-fire round's logic (review/rapidFireFlow.ts): a deterministic order per reviewer, the reducer (answer
// and auto-advance, skip, back, end early, resume, the lock once the basis is shown), the draft round trip, the
// payload and its validation through manifest.ts validateSubmission; reviewer-facing messages in plain words.

import { describe, expect, it } from 'vitest';
import { AVOID_RE } from '../content/vocabulary.ts';
import { bareAcronymsInText } from '../components/testing/acronyms.ts';
import { newSubmission } from './context.ts';
import { validateSubmission } from './manifest.ts';
import type { ReviewerProfile } from './model.ts';
import {
  draftOf,
  firstUnanswered,
  initialRapidFireState,
  isComplete,
  nAnswered,
  nRated,
  rapidFirePayloadErrors,
  rapidFireReducer,
  rapidFireSeed,
  rapidFireSubmitErrors,
  restoreRapidFireState,
  shuffleStatementIds,
  toRapidFirePayload,
  RAPID_FIRE_KEYS,
  type RapidFireAction,
  type RapidFireState,
} from './rapidFireFlow.ts';
import { rapidFireFile, RF_STATEMENTS } from './views/__fixtures__/rapidFireFixture.ts';

const FILE = rapidFireFile();
const IDS = RF_STATEMENTS.map((s) => s.id);
const start = (open = 2) => initialRapidFireState(IDS, { reviewer_id: 'rv-1', set_sha256: FILE.set_sha256, open_cases_at_start: open });
const run = (s: RapidFireState, ...as: RapidFireAction[]) => as.reduce(rapidFireReducer, s);
const profile: ReviewerProfile = { reviewer_id: 'rv-1', name: 'Ada', anonymous: false, countries: ['JPN'], sectors: ['electric-grid'], stages: [], methods: [], confidence: { 'country:JPN': 4, 'sector:electric-grid': 4 }, familiarity_neis: 0, familiarity_explorer: 0, advised_on: [], created_at: '2026-11-20T00:00:00Z' };

describe('shuffleStatementIds', () => {
  it('is a permutation, the same for a seed whatever the input order, and differs across reviewers', () => {
    const a = shuffleStatementIds(IDS, rapidFireSeed('rv-1', FILE.set_sha256));
    expect([...a].sort()).toEqual([...IDS].sort());
    expect(shuffleStatementIds([...IDS].reverse(), rapidFireSeed('rv-1', FILE.set_sha256))).toEqual(a);
    const many = Array.from({ length: 8 }, (_, i) => shuffleStatementIds(IDS, rapidFireSeed(`rv-${i}`, FILE.set_sha256)).join());
    expect(new Set(many).size).toBeGreaterThan(1);
    expect(shuffleStatementIds([], 'x')).toEqual([]);
  });
});

describe('rapidFireReducer', () => {
  it('records an answer with its time and moves on; the last answer opens the review screen', () => {
    let s = run(start(), { type: 'shown', at: 1000 }, { type: 'answer', answer: 'agree', at: 3500 });
    expect(s.index).toBe(1);
    expect(s.answers[s.order[0]]).toBe('agree');
    expect(s.response_ms[s.order[0]]).toBe(2500);
    expect(s.phase).toBe('answering');
    s = run(s, { type: 'answer', answer: 'skip', at: 4000 });
    expect(s.response_ms[s.order[1]]).toBeNull(); // no 'shown' for it: time unknown
    for (let i = 2; i < IDS.length; i++) s = run(s, { type: 'shown', at: 0 }, { type: 'answer', answer: 'neutral', at: 10 });
    expect(s.phase).toBe('review');
    expect(isComplete(s)).toBe(true);
    expect(nAnswered(s)).toBe(IDS.length);
    expect(nRated(s)).toBe(IDS.length - 1);
    expect(s.locked).toBe(IDS.length);
  });

  it('Back revises the previous answer; it cannot go before the first statement', () => {
    let s = run(start(), { type: 'back' });
    expect(s.index).toBe(0);
    s = run(s, { type: 'answer', answer: 'agree' }, { type: 'answer', answer: 'disagree' }, { type: 'back' });
    expect(s.index).toBe(1);
    s = run(s, { type: 'answer', answer: 'strongly_disagree' });
    expect(s.answers[s.order[1]]).toBe('strongly_disagree');
    expect(s.index).toBe(2);
    expect(run(s, { type: 'answer', answer: 'bogus' as never })).toBe(s);
  });

  it('End early pauses with the reasons hidden: Resume continues and Back still revises; Reveal closes the round', () => {
    let s = run(start(), { type: 'answer', answer: 'agree' }, { type: 'answer', answer: 'agree' }, { type: 'end' });
    expect(s.phase).toBe('review');
    expect(s.revealed).toBe(false);
    expect(s.locked).toBe(0);
    expect(rapidFireSubmitErrors(s)).toEqual(['Finish the round before you send it.']);
    expect(run(s, { type: 'back' })).toBe(s); // the way on from the review screen is Resume
    s = run(s, { type: 'resume' });
    expect(s.phase).toBe('answering');
    expect(s.index).toBe(2);
    expect(run(s, { type: 'back' }).index).toBe(1); // nothing was revealed, so earlier answers can still change
    s = run(s, { type: 'answer', answer: 'neutral' }, { type: 'end' }, { type: 'reveal' });
    expect(s.revealed).toBe(true);
    expect(s.locked).toBe(3);
    expect(rapidFireSubmitErrors(s)).toEqual([]);
    // once the reasons are shown, no more answers: Resume, Goto and Answer do nothing
    expect(run(s, { type: 'resume' })).toBe(s);
    expect(run(s, { type: 'goto', index: 4 })).toBe(s);
    expect(run(s, { type: 'reveal' })).toBe(s);
    expect(firstUnanswered(s)).toBe(3);
    // a revealed round reloads closed; a paused one reloads paused
    const back = restoreRapidFireState(draftOf(s), { set_sha256: s.set_sha256, order: s.order });
    expect(back).toMatchObject({ phase: 'review', revealed: true, locked: 3 });
    const paused = run(start(), { type: 'answer', answer: 'agree' }, { type: 'end' });
    expect(restoreRapidFireState(draftOf(paused), { set_sha256: paused.set_sha256, order: paused.order })).toMatchObject({ phase: 'review', revealed: false, locked: 0 });
  });

  it('comments are kept per statement (cleared when emptied); nothing changes once submitted', () => {
    let s = run(start(), { type: 'answer', answer: 'agree' }, { type: 'end' }, { type: 'comment', id: IDS[0], text: 'a note' }, { type: 'comment', id: 'nope', text: 'x' });
    expect(s.comments).toEqual({ [IDS[0]]: 'a note' });
    expect(run(s, { type: 'comment', id: IDS[0], text: '' }).comments).toEqual({});
    s = run(s, { type: 'submitted' });
    expect(s.phase).toBe('submitted');
    expect(run(s, { type: 'resume' }, { type: 'comment', id: IDS[0], text: 'later' })).toBe(s);
  });
});

describe('the draft', () => {
  it('round-trips; the statement on screen at the reload gets no answer time', () => {
    const s = run(start(3), { type: 'shown', at: 0 }, { type: 'answer', answer: 'agree', at: 900 }, { type: 'shown', at: 1000 });
    const back = restoreRapidFireState(JSON.parse(JSON.stringify(draftOf(s))), { set_sha256: FILE.set_sha256, order: s.order }) as RapidFireState;
    expect(back.answers).toEqual(s.answers);
    expect(back.response_ms[s.order[0]]).toBe(900);
    expect(back.index).toBe(1);
    expect(back.open_cases_at_start).toBe(3);
    expect(back.shown_at).toBeNull();
    const after = run(back, { type: 'shown', at: 5000 }, { type: 'answer', answer: 'neutral', at: 6000 });
    expect(after.response_ms[s.order[1]]).toBeNull();
    // the next statement is timed again
    expect(run(after, { type: 'shown', at: 0 }, { type: 'answer', answer: 'agree', at: 40 }).response_ms[s.order[2]]).toBe(40);
  });

  it('a draft for another statement set or order, a sent one or junk is not restored', () => {
    const s = run(start(), { type: 'answer', answer: 'agree' });
    expect(restoreRapidFireState(draftOf(s), { set_sha256: 'f'.repeat(64), order: s.order })).toBeNull();
    expect(restoreRapidFireState(draftOf(s), { set_sha256: FILE.set_sha256, order: [...s.order].reverse() })).toBeNull();
    expect(restoreRapidFireState({ ...draftOf(s), phase: 'submitted' }, { set_sha256: FILE.set_sha256, order: s.order })).toBeNull();
    expect(restoreRapidFireState('junk', { set_sha256: FILE.set_sha256, order: s.order })).toBeNull();
    const odd = restoreRapidFireState({ ...draftOf(s), answers: { [s.order[0]]: 'maybe', nope: 'agree' }, index: 99 }, { set_sha256: FILE.set_sha256, order: s.order }) as RapidFireState;
    expect(odd.answers).toEqual({});
    expect(odd.phase).toBe('review');
  });
});

describe('the payload', () => {
  it('lists the answers in the order shown with positions and statement hashes; ended early is not completed', () => {
    const s = run(start(1), { type: 'shown', at: 0 }, { type: 'answer', answer: 'agree', at: 1200 }, { type: 'answer', answer: 'skip' }, { type: 'end' }, { type: 'reveal' }, { type: 'comment', id: start().order[0], text: '  =SUM(A1)  ' });
    const p = toRapidFirePayload(s, RF_STATEMENTS);
    expect(p.set_sha256).toBe(FILE.set_sha256);
    expect(p.order).toEqual(s.order);
    expect(p.entries.map((e) => [e.statement_id, e.answer, e.position])).toEqual([
      [s.order[0], 'agree', 1],
      [s.order[1], 'skip', 2],
    ]);
    expect(p.entries[0].statement_sha256).toBe(RF_STATEMENTS.find((x) => x.id === s.order[0])?.statement_sha256);
    expect(p.entries[0].response_ms).toBe(1200);
    expect(p.entries[0].comment).toBe('=SUM(A1)');
    expect(p.completed).toBe(false);
    expect(p.open_cases_at_start).toBe(1);
    expect(rapidFirePayloadErrors(p)).toEqual([]);
    expect(rapidFireSubmitErrors(start())).toHaveLength(1);
    expect(rapidFireSubmitErrors(s)).toEqual([]);
  });

  it('validateSubmission accepts a rapid_fire submission and names what is wrong with a bad one', () => {
    let s = start(0);
    for (const _ of IDS) s = run(s, { type: 'answer', answer: 'agree' });
    const p = toRapidFirePayload(s, RF_STATEMENTS);
    expect(p.completed).toBe(true);
    const sub = newSubmission('rapid_fire', p, { profile, campaign_id: 'c1', release: { data_release: FILE.data_release, app_commit: 'test' }, now: '2026-11-21T00:00:00Z', uuid: () => 'u-1' });
    expect(validateSubmission(sub).errors).toEqual([]);
    const bad = (patch: Record<string, unknown>) => validateSubmission({ ...sub, payload: { ...p, ...patch } }).errors.join(' | ');
    expect(bad({ set_sha256: 'x' })).toMatch(/set_sha256/);
    expect(bad({ order: [] })).toMatch(/order/);
    expect(bad({ completed: 'yes' })).toMatch(/completed/);
    expect(bad({ open_cases_at_start: -1 })).toMatch(/open_cases_at_start/);
    expect(bad({ entries: [{ ...p.entries[0], answer: 'maybe' }] })).toMatch(/answer/);
    expect(bad({ entries: [{ ...p.entries[0], position: 2 }] })).toMatch(/was not shown at position 2/);
    expect(bad({ entries: [p.entries[0], p.entries[0]] })).toMatch(/answered twice/);
    expect(bad({ entries: [{ ...p.entries[0], statement_id: 'RF_999' }] })).toMatch(/not in the order shown/);
    expect(bad({ entries: p.entries.slice(1) })).toMatch(/completed round has an entry for every statement/);
    expect(bad({ entries: [{ ...p.entries[0], response_ms: -5 }] })).toMatch(/response_ms/);
  });
});

describe('keys and messages', () => {
  it('1-5 rate in order and S skips', () => {
    expect(['1', '2', '3', '4', '5', 's', 'S'].map((k) => RAPID_FIRE_KEYS[k])).toEqual(['strongly_disagree', 'disagree', 'neutral', 'agree', 'strongly_agree', 'skip', 'skip']);
  });
  it('reviewer-facing messages use no banned words and no bare acronyms', () => {
    for (const m of rapidFireSubmitErrors(start())) {
      expect(AVOID_RE.test(m), m).toBe(false);
      expect(bareAcronymsInText(m), m).toEqual([]);
    }
  });
});
