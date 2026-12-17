// The rapid-fire page (/review/rapid, review/views/RapidFireView.tsx): it needs a profile; one statement at a time
// with "N of M" progress, five answer buttons and a separate Skip, keys 1-5 and S, Back to revise; the Explorer's
// reasons are absent from the page during the round and shown on the review screen with the Explorer link, a comment
// box and "Report a problem"; one rapid_fire submission per round (also when ended early, completed false) with the
// open cases at the start; the draft resumes after a reload; a sent round offers to do it again; a build without
// statements says so. Owner decision 2026-12-07 (rapid fire comes first): the round is step 2 of the main nav, it
// offers a quiet skip to the cases, and once sent its main button is "Continue to your cases" (through the
// calibration when unread, to the summary when every assigned case is in). One h1, no bare acronyms or banned words.

import { afterAll, afterEach, beforeAll, describe, expect, it } from 'vitest';
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { createMemoryRouter, RouterProvider } from 'react-router';
import { routes } from '../../routes.tsx';
import { bareAcronyms } from '../../components/testing/acronyms.ts';
import { AVOID_RE } from '../../content/vocabulary.ts';
import { resetLastLocations } from '../../shell/lastLocation.ts';
import { validateSubmission } from '../manifest.ts';
import type { RapidFirePayload, Submission } from '../model.ts';
import { assignCases } from '../assign.ts';
import { campaignOf } from '../data/store.ts';
import { BACK_TO_CASES_LABEL, CONTINUE_LABEL, SKIP_LABEL } from '../ReviewLayout.tsx';
import { rapidFireDraftSlot } from '../storage.ts';
import { RAPID_TEXT } from './RapidFireView.tsx';
import { CAMPAIGN_ID, CASES, casesFile, installDomStubs, koreaBatteriesProfile, manifest, resetReviewFixture, useReviewFixture } from './__fixtures__/reviewFixture.ts';
import { rapidFireFile, RF_STATEMENTS } from './__fixtures__/rapidFireFixture.ts';

let restore: () => void = () => undefined;
beforeAll(() => {
  restore = installDomStubs();
});
afterAll(() => restore());
afterEach(() => {
  cleanup();
  resetReviewFixture();
  resetLastLocations();
});

const T = { timeout: 20_000 };
const FILE = rapidFireFile();
const N = RF_STATEMENTS.length;
const files = (extra: Record<string, unknown> = { 'rapid_fire.json': FILE }) => ({ 'manifest.json': manifest(), [`cases.${CAMPAIGN_ID}.json`]: casesFile(), ...extra });
const renderAt = (path: string) => {
  const router = createMemoryRouter(routes, { initialEntries: [path] });
  render(<RouterProvider router={router} />);
  return router;
};
const main = () => document.querySelector('main') as HTMLElement;
const progress = () => screen.getByTestId('rapid-progress').textContent ?? '';
const shownId = () => screen.getByTestId('rapid-statement').getAttribute('data-statement');
const textOf = (id: string | null) => RF_STATEMENTS.find((s) => s.id === id)?.text;
const press = (key: string) => fireEvent.keyDown(window, { key });
/** The round on screen with its effects run (the key listener and the statement clock are attached in effects). */
async function ready() {
  await screen.findByTestId('rapid-progress', {}, T);
  await act(async () => {});
}
const button = (answer: string) => within(main()).getAllByRole('button').find((b) => b.getAttribute('data-answer') === answer) as HTMLButtonElement;

function setUp() {
  const fx = useReviewFixture(files());
  const p = koreaBatteriesProfile();
  fx.storage.saveProfile(p);
  return { ...fx, p };
}

describe('/review/rapid', () => {
  it('needs a profile first', async () => {
    useReviewFixture(files());
    renderAt('/review/rapid');
    await screen.findByRole('heading', { level: 2, name: 'Rapid fire' }, T);
    expect(main().textContent).toContain(RAPID_TEXT.noProfile);
    expect(screen.getByRole('link', { name: 'Fill in your profile first' }).getAttribute('href')).toBe('/review/profile');
    expect(screen.queryByTestId('rapid-round')).toBeNull();
  });

  it('one statement at a time, keys 1-5 and S, Back to revise; the Explorer’s reasons stay hidden during the round', async () => {
    setUp();
    renderAt('/review/rapid');
    await ready();
    expect(screen.getAllByRole('heading', { level: 1 }).map((h) => h.textContent)).toEqual(['Expert review']);
    expect(screen.getByTestId('rapid-lede').textContent).toBe(`${N} short statements drawn from the Explorer’s results. Answer on instinct: about 1 minute.`);
    expect(RAPID_TEXT.lede(30)).toBe('30 short statements drawn from the Explorer’s results. Answer on instinct: about 5 minutes.');
    expect(screen.getByTestId('rapid-scale').textContent).toContain('1 (strongly disagree) to 5 (strongly agree)');
    expect(progress()).toMatch(new RegExp(`^1 of ${N}`));
    expect(screen.getByTestId('rapid-progress').getAttribute('aria-live')).toBe('polite');
    expect(screen.getByTestId('rapid-statement').textContent).toBe(textOf(shownId()));
    // five ratings in the scale's order, each with its number key, and a separate skip
    expect(within(screen.getByTestId('rapid-answers')).getAllByRole('button').map((b) => [b.getAttribute('data-answer'), b.getAttribute('aria-keyshortcuts')])).toEqual([
      ['strongly_disagree', '1'],
      ['disagree', '2'],
      ['neutral', '3'],
      ['agree', '4'],
      ['strongly_agree', '5'],
    ]);
    expect(button('skip').getAttribute('aria-keyshortcuts')).toBe('S');
    expect(document.body.textContent).not.toContain('zqx-basis');
    const first = shownId();
    fireEvent.click(button('agree'));
    expect(progress()).toMatch(new RegExp(`^2 of ${N}`));
    press('2');
    expect(progress()).toMatch(new RegExp(`^3 of ${N}`));
    press('s');
    expect(progress()).toMatch(new RegExp(`^4 of ${N}`));
    // a key typed with a modifier or into a text field does nothing
    fireEvent.keyDown(window, { key: '1', ctrlKey: true });
    expect(progress()).toMatch(new RegExp(`^4 of ${N}`));
    fireEvent.click(screen.getByRole('button', { name: /Back/ }));
    expect(progress()).toMatch(new RegExp(`^3 of ${N}`));
    expect(button('skip').getAttribute('aria-pressed')).toBe('true');
    press('5');
    expect(progress()).toMatch(new RegExp(`^4 of ${N}`));
    expect(shownId()).not.toBe(first);
    expect(document.body.textContent).not.toContain('zqx-basis');
    expect(bareAcronyms(main())).toEqual([]);
    expect(document.body.textContent).not.toMatch(AVOID_RE);
  });

  it('ended early: the review screen shows the reasons, the Explorer link and a report; one submission, not completed', async () => {
    const { storage, p } = setUp();
    renderAt('/review/rapid');
    await ready();
    const firstId = shownId() as string;
    press('1');
    press('4');
    fireEvent.click(screen.getByTestId('rapid-end'));
    // ending early is a pause: the reasons stay hidden, the round can go on, and focus lands on the new heading
    const paused = await screen.findByTestId('rapid-paused');
    expect(document.body.textContent).not.toContain('zqx-basis');
    expect(screen.getByTestId('rapid-count').textContent).toContain(`You answered 2 of ${N} statements.`);
    expect(document.activeElement?.tagName).toBe('H3');
    expect(screen.queryByTestId('rapid-send')).toBeNull();
    fireEvent.click(within(paused).getByRole('button', { name: RAPID_TEXT.resume }));
    expect(progress()).toMatch(new RegExp(`^3 of ${N}`));
    fireEvent.click(screen.getByTestId('rapid-end'));
    fireEvent.click(await screen.findByTestId('rapid-reveal'));
    const review = await screen.findByTestId('rapid-review');
    expect(document.activeElement?.tagName).toBe('H3');
    expect(screen.getByTestId('rapid-count').textContent).toContain(`You answered 2 of ${N} statements.`);
    const items = within(screen.getByTestId('rapid-list')).getAllByRole('listitem');
    expect(items).toHaveLength(2);
    const item = items[0];
    expect(item.getAttribute('data-statement')).toBe(firstId);
    expect(item.textContent).toContain('Strongly disagree');
    expect(within(item).getByText(RAPID_TEXT.why)).toBeTruthy();
    expect(item.textContent).toContain(`zqx-basis ${firstId}`);
    const st = RF_STATEMENTS.find((s) => s.id === firstId);
    expect(within(item).getByRole('link', { name: RAPID_TEXT.open }).getAttribute('href')).toBe(st?.explorer_path);
    fireEvent.change(within(item).getByRole('textbox'), { target: { value: 'The share looks high.' } });
    // report a problem: the dialog on the statement's Explorer page, prefilled
    fireEvent.click(within(item).getByRole('button', { name: RAPID_TEXT.report }));
    const dialog = await screen.findByRole('dialog');
    expect((within(dialog).getAllByRole('textbox')[0] as HTMLTextAreaElement).value).toContain(`Rapid-fire statement ${firstId}`);
    fireEvent.keyDown(dialog, { key: 'Escape' });
    expect(screen.queryByRole('dialog')).toBeNull();
    // once the reasons are shown the round is closed: no going back to revise, no continuing
    expect(within(review).queryByRole('button', { name: /Back/ })).toBeNull();
    expect(screen.queryByRole('button', { name: RAPID_TEXT.resume })).toBeNull();
    press('4');
    expect(screen.queryByTestId('rapid-round')).toBeNull();
    expect(bareAcronyms(main())).toEqual([]);
    expect(document.body.textContent).not.toMatch(AVOID_RE);
    // send the round
    fireEvent.click(screen.getByTestId('rapid-send'));
    await screen.findByTestId('rapid-thanks');
    expect(screen.getByTestId('rapid-thanks').textContent).toContain(RAPID_TEXT.nothingMore);
    // the main way on is the cases: through the calibration (unread here) to the first case, above and below the list
    for (const id of ['rapid-continue', 'rapid-continue-bottom']) {
      const go = screen.getByTestId(id);
      expect(go.textContent).toBe(CONTINUE_LABEL);
      expect(go.getAttribute('href')).toBe(`/review/start?next=${encodeURIComponent('/review/case/CASE_001')}`);
    }
    expect(within(screen.getByTestId('rapid-thanks')).getAllByRole('link').map((a) => a.textContent)).toEqual([CONTINUE_LABEL, 'Back to the overview']);
    // a sent round needs no skip
    expect(screen.queryByTestId('rapid-skip')).toBeNull();
    const subs = storage.listSubmissions(CAMPAIGN_ID).filter((s) => s.kind === 'rapid_fire') as Submission<'rapid_fire'>[];
    expect(subs).toHaveLength(1);
    expect(validateSubmission(subs[0]).errors).toEqual([]);
    const pl: RapidFirePayload = subs[0].payload;
    expect(pl.completed).toBe(false);
    expect(pl.set_sha256).toBe(FILE.set_sha256);
    expect(pl.entries.map((e) => [e.position, e.answer])).toEqual([
      [1, 'strongly_disagree'],
      [2, 'agree'],
    ]);
    expect(pl.entries[0].comment).toBe('The share looks high.');
    const { campaign } = campaignOf(manifest().campaigns[0], casesFile());
    const required = assignCases(p, campaign, CASES).filter((a) => !a.optional).length;
    expect(pl.open_cases_at_start).toBe(required);
    expect(required).toBeGreaterThan(0);
    // an effect drops the draft after the sent screen renders: wait for it (it raced under load)
    await waitFor(() => expect(storage.loadDraft(...rapidFireDraftSlot(CAMPAIGN_ID, p.reviewer_id))).toBeNull(), T);
    // the comment box is gone; the reasons stay
    expect(within(screen.getByTestId('rapid-list')).queryAllByRole('textbox')).toHaveLength(0);
    expect(screen.getByTestId('rapid-list').textContent).toContain('zqx-basis');
  });

  it('a full round moves to the review screen by itself; the draft resumes after a reload; a sent round offers to do it again', async () => {
    const { storage, p } = setUp();
    renderAt('/review/rapid');
    await ready();
    press('4');
    press('3');
    expect(storage.loadDraft(...rapidFireDraftSlot(CAMPAIGN_ID, p.reviewer_id))).not.toBeNull();
    cleanup();
    renderAt('/review/rapid');
    await ready();
    expect(progress()).toMatch(new RegExp(`^3 of ${N}`));
    for (let i = 2; i < N; i++) press('4');
    await screen.findByTestId('rapid-review');
    expect(screen.queryByRole('button', { name: RAPID_TEXT.resume })).toBeNull();
    expect((screen.getByTestId('rapid-send') as HTMLButtonElement).textContent).toBe(RAPID_TEXT.send);
    fireEvent.click(screen.getByTestId('rapid-send'));
    await screen.findByTestId('rapid-thanks');
    const sub = storage.listSubmissions(CAMPAIGN_ID).find((s) => s.kind === 'rapid_fire') as Submission<'rapid_fire'>;
    expect(sub.payload.completed).toBe(true);
    expect(sub.payload.entries).toHaveLength(N);
    // the answers restored from the draft keep their times; the one on screen at the reload has none
    expect(sub.payload.entries[2].response_ms).toBeNull();
    cleanup();
    renderAt('/review/rapid');
    await screen.findByTestId('rapid-previous', {}, T);
    fireEvent.click(screen.getByRole('button', { name: RAPID_TEXT.again }));
    expect(progress()).toMatch(new RegExp(`^1 of ${N}`));
  });

  it('a build without statements says so, and offers the way on to the cases', async () => {
    const { storage } = useReviewFixture(files({}));
    storage.saveProfile(koreaBatteriesProfile());
    renderAt('/review/rapid');
    await screen.findByText(new RegExp(RAPID_TEXT.noData), {}, T);
    expect(screen.getAllByRole('link', { name: CONTINUE_LABEL })[0].getAttribute('href')).toBe(`/review/start?next=${encodeURIComponent('/review/case/CASE_001')}`);
  });

  it('is step 4 of the main journey (after the cases, owner decision 2026-12-16): last in the main nav, with a quiet way back to the open cases', async () => {
    setUp();
    renderAt('/review/rapid');
    await ready();
    expect(main().textContent).toContain(RAPID_TEXT.eyebrow);
    const skip = screen.getByTestId('rapid-skip');
    // cases still open: the quiet link goes back to them (SKIP_LABEL, to the summary, is for when every case is in)
    expect(skip.textContent).toBe(BACK_TO_CASES_LABEL);
    expect(skip.textContent).not.toBe(SKIP_LABEL);
    expect(skip.getAttribute('href')).toBe(`/review/start?next=${encodeURIComponent('/review/case/CASE_001')}`);
    const nav = screen.getByRole('navigation', { name: 'Expert review pages' });
    expect(within(nav).getAllByRole('link').map((a) => a.textContent)).toEqual(['Overview', 'Your profile', 'Your cases', 'Rapid fire']);
    const optional = screen.getByRole('navigation', { name: 'Optional review pages' });
    expect(within(optional).queryByRole('link', { name: 'Rapid fire' })).toBeNull();
    expect(bareAcronyms(main())).toEqual([]);
    expect(document.body.textContent).not.toMatch(AVOID_RE);
  });

  it('a sent round, opened again, leads on to the cases first; with every case in, the way on is the summary', async () => {
    const { storage, p } = setUp();
    storage.markCalibrationSeen('2026-11-20T00:00:00Z', CAMPAIGN_ID);
    renderAt('/review/rapid');
    await ready();
    for (let i = 0; i < N; i++) press('4');
    fireEvent.click(await screen.findByTestId('rapid-send'));
    await screen.findByTestId('rapid-thanks');
    // the calibration was read: straight to the first case
    expect(screen.getByTestId('rapid-continue').getAttribute('href')).toBe('/review/case/CASE_001');
    cleanup();
    renderAt('/review/rapid');
    const prev = await screen.findByTestId('rapid-previous', {}, T);
    expect(within(prev).getAllByRole('link')[0].textContent).toBe(CONTINUE_LABEL);
    expect(within(prev).getByTestId('rapid-continue').getAttribute('href')).toBe('/review/case/CASE_001');
    cleanup();
    // every assigned case in: the way on is the summary
    const sent = storage.listSubmissions(CAMPAIGN_ID)[0] as Submission;
    const { campaign } = campaignOf(manifest().campaigns[0], casesFile());
    for (const a of assignCases(p, campaign, CASES).filter((x) => !x.optional))
      storage.saveSubmission({ ...sent, submission_id: `SUB-${a.case_id}`, kind: 'case_review', payload: { case_id: a.case_id } } as unknown as Submission);
    renderAt('/review/rapid');
    await screen.findByTestId('rapid-previous', {}, T);
    expect(screen.getByTestId('rapid-continue').getAttribute('href')).toBe('/review/summary');
  });
});
