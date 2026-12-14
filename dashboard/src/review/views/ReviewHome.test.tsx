// The review start page and layout (/review, review/views/ReviewHome.tsx, review/ReviewLayout.tsx): the page head
// "Expert review" with the reviewer's own links first (Overview, Your profile, Rapid fire, Your cases) and the
// optional deeper work demoted (no admin link), the journey indicator (profile, rapid fire, calibration, cases),
// "Help us break the AIB Explorer" with its three paragraphs, the reviewer's cases with no time estimate (owner
// decision 2026-12-07: unlimited time per case), ONE primary action whose target follows the journey (profile ->
// rapid fire, resumed when under way, with a quiet "Skip to your cases" (owner decision 2026-12-07: rapid fire
// comes first) -> calibration -> the next open case, an unfinished one first -> the summary once every assigned
// case is in), "Want to go deeper?" only after the assigned cases, the storage mode said plainly, the screens for a
// build without review data and for a failed load, no top-level tab for /review, the document title, one h1, and no
// bare acronyms or banned words. Plus the layout's pure journey helpers.

import { afterAll, afterEach, beforeAll, describe, expect, it, vi } from 'vitest';
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { createMemoryRouter, RouterProvider } from 'react-router';
import { routes } from '../../routes.tsx';
import { bareAcronyms } from '../../components/testing/acronyms.ts';
import { AVOID_RE } from '../../content/vocabulary.ts';
import { resetLastLocations } from '../../shell/lastLocation.ts';
import { placeOf, tabOf } from '../../shell/modules.ts';
import { pageTitle } from '../../shell/title.ts';
import { newSubmission } from '../context.ts';
import { ReviewStore, setReviewStoreForTests } from '../data/store.ts';
import type { CaseReviewPayload, RapidFirePayload, ReviewerProfile } from '../model.ts';
import { casesAction, draftStatus, primaryAction, rapidFireStatus, REVIEW_DEEPER_LINKS, REVIEW_LINKS, safeReturnPath, SKIP_LABEL, withQuery } from '../ReviewLayout.tsx';
import { getSink, HTTP_TEXT, pendingSubmissionIds } from '../sink.ts';
import { rapidFireDraftSlot, type ReviewStorage } from '../storage.ts';
import { casesLine, downloadableSubmissions, HOME_LEAD, HOME_PLAN, PENDING_TEXT, SINK_MODE_TEXT } from './ReviewHome.tsx';
import { CAMPAIGN_ID, CASES, installDomStubs, koreaBatteriesProfile, manifest, RELEASE, resetReviewFixture, SHA, useReviewFixture } from './__fixtures__/reviewFixture.ts';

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
const renderAt = (path: string) => {
  const router = createMemoryRouter(routes, { initialEntries: [path] });
  render(<RouterProvider router={router} />);
  return router;
};
const main = () => document.querySelector('main') as HTMLElement;
const primary = () => screen.getByTestId('home-primary');
const lead = () => screen.findByRole('heading', { level: 2, name: HOME_LEAD.title }, T);

let n = 0;
/** A v2 case review of `caseId` by `p`, stored in this browser. */
function submitReview(storage: ReviewStorage, p: ReviewerProfile, caseId: string, choice = 'watch') {
  const payload: CaseReviewPayload = {
    case_id: caseId,
    case_snapshot_sha256: 'x'.repeat(64),
    assignment_reason: 'assigned',
    expertise_match: 'in',
    blind: { choice, confidence: 3, factors: ['domestic_capability'], answered_at: '2026-11-20T00:00:00Z', ux_version: 2, confidence_level: 'medium', driver: 'domestic_capability' },
    reveal: { revealed_at: '2026-11-20T00:01:00Z', verdict: 1, verdict_code: 'same_same', validity: 'supported', persuasion: 'unchanged' },
    outside_expertise: false,
    time_spent_s: 300,
  };
  storage.saveSubmission(newSubmission('case_review', payload, { profile: p, campaign_id: CAMPAIGN_ID, release: { data_release: RELEASE, app_commit: 'test' }, now: '2026-11-20T00:02:00Z', uuid: () => `home-${++n}` }));
}

/** A sent rapid-fire round by `p`, stored in this browser. */
function submitRapid(storage: ReviewStorage, p: ReviewerProfile) {
  const payload: RapidFirePayload = {
    set_sha256: SHA(7),
    order: ['RF_001'],
    entries: [{ statement_id: 'RF_001', statement_sha256: SHA(8), answer: 'agree', position: 1, response_ms: 900, comment: null }],
    completed: true,
    open_cases_at_start: 3,
  };
  storage.saveSubmission(newSubmission('rapid_fire', payload, { profile: p, campaign_id: CAMPAIGN_ID, release: { data_release: RELEASE, app_commit: 'test' }, now: '2026-11-20T00:00:30Z', uuid: () => `rapid-${++n}` }));
}

/** No time per case anywhere (owner decision 2026-12-07); the rapid-fire round may say "about 5 minutes". */
const noCaseMinutes = (text: string) => expect(text).not.toMatch(/minutes? (per case|left)|~\d+ minutes|\d+ minutes ·/);

describe('/review', () => {
  it('without a profile: leads with "Help us break the AIB Explorer", one primary action to the profile, no deeper work yet', async () => {
    useReviewFixture();
    renderAt('/review');
    await lead();
    expect(screen.getAllByRole('heading', { level: 1 }).map((h) => h.textContent)).toEqual(['Expert review']);
    const paragraphs = screen.getByTestId('home-lead').textContent ?? '';
    for (const t of [HOME_LEAD.testing, HOME_LEAD.wantToKnow, HOME_LEAD.toSelect]) expect(paragraphs).toContain(t);
    // the reviewer's own pages lead; the deeper work is a quieter second row; no admin link
    const nav = screen.getByRole('navigation', { name: 'Expert review pages' });
    expect(within(nav).getAllByRole('link').map((a) => a.textContent)).toEqual(REVIEW_LINKS.map((l) => l.label));
    // rapid fire sits in the main journey, right after the profile (owner decision 2026-12-07)
    expect(within(nav).getAllByRole('link').map((a) => [a.textContent, a.getAttribute('href')])).toEqual([
      ['Overview', '/review'],
      ['Your profile', '/review/profile'],
      ['Rapid fire', '/review/rapid'],
      ['Your cases', '/review/cases'],
    ]);
    const optional = screen.getByRole('navigation', { name: 'Optional review pages' });
    expect(within(optional).getAllByRole('link').map((a) => a.getAttribute('href'))).toEqual(['/review/methods', '/review/break', '/review/framework']);
    expect(screen.queryByRole('link', { name: /admin/i })).toBeNull();
    // one primary action
    expect(primary().textContent).toBe('Start the review');
    expect(primary().getAttribute('href')).toBe('/review/profile');
    expect(primary().getAttribute('data-state')).toBe('no_profile');
    expect(main().querySelectorAll('.btn-primary')).toHaveLength(1);
    expect(screen.queryByTestId('home-skip-rapid')).toBeNull();
    expect(screen.getByTestId('home-cases-line').textContent).toBe(HOME_PLAN);
    noCaseMinutes(main().textContent ?? '');
    expect(screen.getByTestId('review-progress').textContent).toContain('2. Rapid fire: about 5 minutes');
    expect(screen.queryByRole('heading', { name: 'Want to go deeper?' })).toBeNull();
    // lower down: the storage mode, the campaign, the release
    expect(screen.getByText(SINK_MODE_TEXT.local.title)).toBeTruthy();
    expect(screen.getByRole('heading', { level: 3, name: 'Test campaign' })).toBeTruthy();
    expect(main().textContent).toContain('Nothing you write is published');
    expect(main().textContent).toContain('draft: answers given now are for testing');
    expect(main().textContent).toContain(RELEASE);
    expect(main().textContent).toMatch(/does not carry the campaign.s assignment and target reviews per anchor/);
    await waitFor(() => expect(document.title).toBe(pageTitle('Overview', 'review')));
    expect(document.title.startsWith('Overview | Expert review |')).toBe(true);
    // a place, no top-level tab
    expect(placeOf('/review/case/CASE_001')).toBe('review');
    expect(tabOf('/review')).toBeNull();
    expect(screen.getByRole('navigation', { name: 'Modules' }).querySelector('[aria-current]')).toBeNull();
    expect(bareAcronyms(main())).toEqual([]);
    expect(document.body.textContent).not.toMatch(AVOID_RE);
  });

  it('with a profile: rapid fire comes first, with a quiet skip to the cases; the cases carry no time estimate', async () => {
    const { storage } = useReviewFixture();
    storage.saveProfile(koreaBatteriesProfile());
    renderAt('/review');
    await lead();
    expect(screen.getByTestId('home-lead').textContent).toContain(HOME_LEAD.selected);
    expect(primary().getAttribute('data-state')).toBe('rapid');
    expect(primary().textContent).toBe('Start with rapid fire');
    expect(primary().getAttribute('href')).toBe('/review/rapid');
    expect(screen.getByTestId('home-resume').textContent).toContain('Then your 3 cases.');
    // never a gate: the skip goes the way the cases would (through the calibration to the first case)
    const skip = screen.getByTestId('home-skip-rapid');
    expect(skip.textContent).toBe(SKIP_LABEL);
    expect(skip.getAttribute('href')).toBe(`/review/start?next=${encodeURIComponent('/review/case/CASE_001')}`);
    expect(main().querySelectorAll('.btn-primary')).toHaveLength(1);
    expect(screen.getByTestId('home-cases-line').textContent).toBe('3 cases. Take as long as you need.');
    noCaseMinutes(main().textContent ?? '');
    const progress = screen.getByTestId('review-progress').textContent ?? '';
    expect(progress).toContain('2. Rapid fire: about 5 minutes');
    expect(progress).toContain('3. Before you start: one minute');
    expect(progress).toContain('4. Your cases: 0 of 3 submitted');
    expect(screen.queryByRole('heading', { name: 'Want to go deeper?' })).toBeNull();
    expect(bareAcronyms(main())).toEqual([]);
    expect(document.body.textContent).not.toMatch(AVOID_RE);
  });

  it('a rapid-fire round under way is resumed; once sent, the action goes through the calibration to the first case', async () => {
    const { storage } = useReviewFixture();
    const p = koreaBatteriesProfile();
    storage.saveProfile(p);
    storage.saveDraft(...rapidFireDraftSlot(CAMPAIGN_ID, p.reviewer_id), { version: 1, set_sha256: SHA(7), order: ['RF_001', 'RF_002'], index: 1, phase: 'answering', answers: { RF_001: 'agree' } });
    renderAt('/review');
    await lead();
    expect(primary().getAttribute('data-state')).toBe('rapid_resume');
    expect(primary().textContent).toBe('Resume rapid fire');
    expect(primary().getAttribute('href')).toBe('/review/rapid');
    expect(screen.getByTestId('home-resume').textContent).toContain('unfinished rapid-fire round');
    expect(screen.getByTestId('review-progress').textContent).toContain('2. Rapid fire: in progress');
    expect(screen.getByTestId('home-skip-rapid')).toBeTruthy();
    cleanup();
    storage.deleteDraft(...rapidFireDraftSlot(CAMPAIGN_ID, p.reviewer_id));
    submitRapid(storage, p);
    renderAt('/review');
    await lead();
    expect(primary().getAttribute('data-state')).toBe('calibration');
    expect(primary().textContent).toBe('Review your assigned cases');
    expect(primary().getAttribute('href')).toBe(`/review/start?next=${encodeURIComponent('/review/case/CASE_001')}`);
    expect(screen.queryByTestId('home-skip-rapid')).toBeNull();
    expect(screen.getByTestId('review-progress').textContent).toContain('2. Rapid fire: sent');
  });

  it('in progress: resumes the unfinished case (a v2 draft), says so, and a v1 draft still counts as started; a reviewer already on the cases is not sent back to rapid fire', async () => {
    const { storage } = useReviewFixture();
    storage.saveProfile(koreaBatteriesProfile());
    storage.markCalibrationSeen('2026-11-20T00:00:00Z', CAMPAIGN_ID);
    storage.saveCaseDraftV2(CAMPAIGN_ID, 'CASE_002', { version: 2, case_id: 'CASE_002', kind: 'posture_cell', step: 'blind', reached: 'blind', blind: { choice: 'partner', choices: [] }, notes: [] });
    storage.saveDraft(CAMPAIGN_ID, 'case', 'CASE_003', { version: 1, case_id: 'CASE_003', step: 'blind', blind: { choice: 'secure', factors: ['home_share'] }, reveal: {} });
    renderAt('/review');
    await lead();
    expect(primary().getAttribute('data-state')).toBe('resume');
    expect(primary().getAttribute('href')).toBe('/review/case/CASE_002');
    expect(screen.getByTestId('home-resume').textContent).toContain('You have an unfinished case: KOR: Batteries refining');
    expect(screen.getByTestId('review-progress').textContent).toContain('0 of 3 submitted');
    expect(screen.getByTestId('review-progress').textContent).toContain('3. Before you start: read');
    expect(screen.queryByTestId('home-skip-rapid')).toBeNull();
    expect((screen.getByRole('button', { name: /Download your answers \(0\)/ }) as HTMLButtonElement).disabled).toBe(true);
    // the cases page shows both drafts as started
    cleanup();
    renderAt('/review/cases');
    await screen.findByRole('list', { name: 'Your assigned cases' }, T);
    for (const id of ['CASE_002', 'CASE_003']) expect(within(screen.getByTestId(`assignment-${id}`)).getByTestId('case-status').textContent).toBe('In progress');
    // the head offers to resume off the home page
    expect(screen.getByRole('link', { name: /resume KOR: Batteries refining/ }).getAttribute('href')).toBe('/review/case/CASE_002');
    expect(bareAcronyms(main())).toEqual([]);
  });

  it('some submitted: the next open case, and how many are in (no time left)', async () => {
    const { storage } = useReviewFixture();
    const p = koreaBatteriesProfile();
    storage.saveProfile(p);
    storage.markCalibrationSeen('2026-11-20T00:00:00Z', CAMPAIGN_ID);
    submitReview(storage, p, 'CASE_001');
    renderAt('/review');
    await lead();
    expect(primary().getAttribute('data-state')).toBe('next');
    expect(primary().getAttribute('href')).toBe('/review/case/CASE_002');
    expect(screen.getByTestId('home-cases-line').textContent).toBe('1 of 3 cases submitted. Take as long as you need.');
    noCaseMinutes(main().textContent ?? '');
    expect(screen.getByRole('link', { name: 'Your summary so far' }).getAttribute('href')).toBe('/review/summary');
  });

  it('all assigned cases in: the action is the summary and only now "Want to go deeper?" appears', async () => {
    const { storage } = useReviewFixture();
    const p = koreaBatteriesProfile();
    storage.saveProfile(p);
    for (const id of ['CASE_001', 'CASE_002', 'CASE_003']) submitReview(storage, p, id);
    renderAt('/review');
    await lead();
    expect(primary().getAttribute('data-state')).toBe('all_done');
    expect(primary().textContent).toBe('See your summary');
    expect(primary().getAttribute('href')).toBe('/review/summary');
    expect(screen.getByTestId('home-cases-line').textContent).toBe('3 of 3 cases submitted.');
    const deeper = screen.getByTestId('home-deeper');
    expect(within(deeper).getByRole('heading', { level: 2, name: 'Want to go deeper?' })).toBeTruthy();
    expect(within(deeper).getAllByRole('link').map((a) => [a.textContent, a.getAttribute('href')])).toEqual([
      ['Challenge the methodology', '/review/methods'],
      ['Find a case we got wrong', '/review/break'],
      ['Review the framework', '/review/framework'],
    ]);
    expect((screen.getByRole('button', { name: /Download your answers \(3\)/ }) as HTMLButtonElement).disabled).toBe(false);
    expect(main().querySelectorAll('.btn-primary')).toHaveLength(1);
    expect(bareAcronyms(main())).toEqual([]);
    expect(document.body.textContent).not.toMatch(AVOID_RE);
  });

  it('keeps ?campaign= on its links, the calibration return path included', async () => {
    const { storage } = useReviewFixture();
    renderAt(`/review?campaign=${CAMPAIGN_ID}`);
    await lead();
    expect(primary().getAttribute('href')).toBe(`/review/profile?campaign=${CAMPAIGN_ID}`);
    cleanup();
    storage.saveProfile(koreaBatteriesProfile());
    renderAt(`/review?campaign=${CAMPAIGN_ID}`);
    await lead();
    expect(primary().getAttribute('href')).toBe(`/review/rapid?campaign=${CAMPAIGN_ID}`);
    expect(screen.getByTestId('home-skip-rapid').getAttribute('href')).toBe(`/review/start?campaign=${CAMPAIGN_ID}&next=${encodeURIComponent(`/review/case/CASE_001?campaign=${CAMPAIGN_ID}`)}`);
  });

  it('a build without review data says so with the command that builds it; a failed load offers Retry', async () => {
    useReviewFixture({});
    renderAt('/review');
    expect(await screen.findByText('No review data in this build', {}, T)).toBeTruthy();
    expect(main().textContent).toContain('build-review-data.mjs');
    cleanup();

    let k = 0;
    setReviewStoreForTests(
      new ReviewStore({
        json: async (file) => {
          if (file === 'manifest.json' && ++k === 1) throw new Error('offline');
          if (file === 'manifest.json') return manifest();
          throw new Error('offline');
        },
      }),
    );
    renderAt('/review');
    expect(await screen.findByText('The review data could not be loaded', {}, T)).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Retry' }));
    // the manifest loads on retry; the cases file still fails
    expect(await screen.findByText(/The review cases could not be loaded/, {}, T)).toBeTruthy();
  });

  it('live mode: says where answers go without naming the endpoint, lists unconfirmed sends and re-sends them with the same ids', async () => {
    const endpoint = 'https://flow.example.test/invoke?api-version=1&sig=not-a-real-signature-0123456789';
    vi.stubEnv('VITE_REVIEW_SINK', 'http');
    vi.stubEnv('VITE_REVIEW_ENDPOINT', endpoint);
    let online = false;
    const fetcher = vi.fn(async (_u: string, _i: RequestInit) => {
      if (!online) throw new TypeError('Failed to fetch');
      return { ok: true, status: 202 };
    });
    vi.stubGlobal('fetch', fetcher);
    try {
      const { storage } = useReviewFixture();
      const p = koreaBatteriesProfile();
      storage.saveProfile(p);
      submitReview(storage, p, 'CASE_001');
      const [sub] = storage.listSubmissions();
      const r = await getSink(import.meta.env, storage).submit(sub);
      expect(r).toMatchObject({ ok: false, message: HTTP_TEXT.failed });
      expect(pendingSubmissionIds(storage)).toEqual([sub.submission_id]);

      renderAt('/review');
      await lead();
      expect(screen.getByText(SINK_MODE_TEXT.http.title)).toBeTruthy();
      expect(main().textContent).toContain('private RMI storage that only the NEIS team can open');
      const notice = screen.getByTestId('home-pending');
      expect(notice.textContent).toContain(PENDING_TEXT.title(1));
      // never the endpoint, its host or the service behind it
      expect(document.body.textContent).not.toMatch(/https?:\/\/|sig=|flow\.example|logic\.azure|powerplatform|power automate|sharepoint/i);

      online = true;
      fireEvent.click(screen.getByTestId('home-resend'));
      expect((await screen.findByTestId('home-resend-result', {}, T)).textContent).toBe('The answer was sent to NEIS.');
      await waitFor(() => expect(screen.queryByTestId('home-resend')).toBeNull(), T);
      expect(pendingSubmissionIds(storage)).toEqual([]);
      const ids = fetcher.mock.calls.map(([, init]) => JSON.parse(init.body as string).submission_id);
      expect(ids).toEqual([sub.submission_id, sub.submission_id]);
      expect(storage.listSubmissions()).toHaveLength(1);
    } finally {
      vi.unstubAllGlobals();
      vi.unstubAllEnvs();
    }
  });

  it('live mode: a refused issue report from an Explorer page (no campaign) stays pending and is in the download', async () => {
    vi.stubEnv('VITE_REVIEW_SINK', 'http');
    vi.stubEnv('VITE_REVIEW_ENDPOINT', 'https://flow.example.test/invoke');
    vi.stubGlobal('fetch', vi.fn(async () => ({ ok: false, status: 400 })));
    try {
      const { storage } = useReviewFixture();
      const p = koreaBatteriesProfile();
      storage.saveProfile(p);
      submitReview(storage, p, 'CASE_001');
      const issue = newSubmission('data_issue', { metric: null, what_is_wrong: 'x', corrected_value: null, citation: null, severity: 'minor' }, { profile: p, campaign_id: null, release: { data_release: RELEASE, app_commit: 'test' } });
      expect((await getSink(import.meta.env, storage).submit(issue)).message).toBe(HTTP_TEXT.refused(400));
      expect(pendingSubmissionIds(storage)).toEqual([issue.submission_id]);

      renderAt('/review');
      await lead();
      expect(screen.getByTestId('home-pending').textContent).toContain(PENDING_TEXT.title(1));
      // the campaign's case review and the campaign-less issue: both go in the file the notice tells them to send
      expect(screen.getByTestId('home-download').textContent).toBe('Download your answers (2)');
    } finally {
      vi.unstubAllGlobals();
      vi.unstubAllEnvs();
    }
  });

  it('downloadableSubmissions adds the reviewer’s own pending sends once, never another reviewer’s', () => {
    const p = koreaBatteriesProfile();
    const other = koreaBatteriesProfile({ reviewer_id: 'rv-other' });
    const mk = (profile: ReviewerProfile, campaign_id: string | null) =>
      newSubmission('data_issue', { metric: null, what_is_wrong: 'x', corrected_value: null, citation: null, severity: 'minor' }, { profile, campaign_id, release: { data_release: RELEASE, app_commit: 'test' } });
    const inCampaign = mk(p, CAMPAIGN_ID);
    const noCampaign = mk(p, null);
    const theirs = mk(other, null);
    expect(downloadableSubmissions([inCampaign], [inCampaign, noCampaign, theirs, noCampaign], p.reviewer_id).map((s) => s.submission_id)).toEqual([
      inCampaign.submission_id,
      noCampaign.submission_id,
    ]);
    expect(downloadableSubmissions([inCampaign], [noCampaign], null)).toEqual([inCampaign]);
  });

  it('demo mode shows no pending notice', async () => {
    const { storage } = useReviewFixture();
    storage.saveProfile(koreaBatteriesProfile());
    renderAt('/review');
    await lead();
    expect(screen.getByText(SINK_MODE_TEXT.local.title)).toBeTruthy();
    expect(screen.queryByTestId('home-pending')).toBeNull();
  });

  it('an unknown review path goes to /review', async () => {
    useReviewFixture();
    const router = renderAt('/review/nothing-here');
    await lead();
    expect(router.state.location.pathname).toBe('/review');
  });
});

describe('journey helpers (ReviewLayout.tsx)', () => {
  const ctx = (o: Partial<Parameters<typeof primaryAction>[0]> = {}) => ({
    profile: koreaBatteriesProfile(),
    statusOf: () => 'not_started' as const,
    nextCase: CASES[0],
    allAssignedDone: false,
    calibrationSeen: true,
    carry: '',
    ...o,
  });

  it('primaryAction follows the journey once rapid fire is sent (or the reviewer has gone on to the cases)', () => {
    const sent = { rapidFire: 'submitted' as const };
    expect(primaryAction(ctx({ profile: null }))).toMatchObject({ state: 'no_profile', to: '/review/profile', label: 'Start the review' });
    expect(primaryAction(ctx({ ...sent, nextCase: null }))).toMatchObject({ state: 'no_cases', to: '/review/cases' });
    expect(primaryAction(ctx({ ...sent, calibrationSeen: false }))).toMatchObject({ state: 'calibration', to: '/review/start?next=%2Freview%2Fcase%2FCASE_001', caseId: 'CASE_001' });
    expect(primaryAction(ctx(sent))).toMatchObject({ state: 'next', to: '/review/case/CASE_001' });
    expect(primaryAction(ctx({ ...sent, statusOf: () => 'in_progress' }))).toMatchObject({ state: 'resume', to: '/review/case/CASE_001' });
    expect(primaryAction(ctx({ ...sent, allAssignedDone: true, nextCase: null }))).toMatchObject({ state: 'all_done', to: '/review/summary', label: 'See your summary' });
    // a reviewer who skipped rapid fire and started a case is not sent back to it
    expect(primaryAction(ctx({ rapidFire: 'not_started', anyCaseStarted: true, statusOf: () => 'in_progress' }))).toMatchObject({ state: 'resume', to: '/review/case/CASE_001' });
    expect(primaryAction(ctx({ rapidFire: 'in_progress', anyCaseStarted: true }))).toMatchObject({ state: 'next' });
    // every assigned case in without a round: the summary (it offers the round)
    expect(primaryAction(ctx({ rapidFire: 'not_started', allAssignedDone: true, nextCase: null }))).toMatchObject({ state: 'all_done' });
  });

  it('primaryAction puts rapid fire first after the profile (owner decision 2026-12-07)', () => {
    expect(primaryAction(ctx())).toMatchObject({ state: 'rapid', to: '/review/rapid', label: 'Start with rapid fire', caseId: null });
    expect(primaryAction(ctx({ rapidFire: 'not_started', calibrationSeen: false }))).toMatchObject({ state: 'rapid' });
    expect(primaryAction(ctx({ rapidFire: 'not_started', nextCase: null }))).toMatchObject({ state: 'rapid' });
    expect(primaryAction(ctx({ rapidFire: 'in_progress' }))).toMatchObject({ state: 'rapid_resume', to: '/review/rapid', label: 'Resume rapid fire' });
    expect(primaryAction(ctx({ rapidFire: 'not_started', carry: '?campaign=c' }))).toMatchObject({ to: '/review/rapid?campaign=c' });
    // the skip (and rapid fire's way on) is casesAction: the cases whatever the round
    expect(casesAction(ctx({ calibrationSeen: false }))).toMatchObject({ state: 'calibration', to: '/review/start?next=%2Freview%2Fcase%2FCASE_001' });
    expect(casesAction(ctx())).toMatchObject({ state: 'next', to: '/review/case/CASE_001' });
    expect(casesAction(ctx({ allAssignedDone: true, nextCase: null }))).toMatchObject({ state: 'all_done', to: '/review/summary' });
    expect(casesAction(ctx({ nextCase: null }))).toMatchObject({ state: 'no_cases', to: '/review/cases' });
  });

  it('rapidFireStatus: sent, under way (an unsent round with an answer), or not started', () => {
    expect(rapidFireStatus([], null)).toBe('not_started');
    expect(rapidFireStatus([], { version: 1, phase: 'answering', answers: {} })).toBe('not_started');
    expect(rapidFireStatus([], { version: 1, phase: 'answering', answers: { RF_001: 'agree' } })).toBe('in_progress');
    expect(rapidFireStatus([], { version: 1, phase: 'review', revealed: true, answers: { RF_001: 'skip' } })).toBe('in_progress');
    expect(rapidFireStatus([], { version: 1, phase: 'submitted', answers: { RF_001: 'agree' } })).toBe('not_started');
    expect(rapidFireStatus([{ kind: 'case_review' }], 'junk')).toBe('not_started');
    expect(rapidFireStatus([{ kind: 'rapid_fire' }], null)).toBe('submitted');
  });

  it('casesLine gives the cases and no time; withQuery keeps the campaign', () => {
    const done = (ids: string[]) => (id: string) => ids.includes(id);
    expect(casesLine(CASES.slice(0, 1), done([]))).toBe('1 case. Take as long as you need.');
    expect(casesLine(CASES.slice(0, 3), done([]))).toBe('3 cases. Take as long as you need.');
    expect(casesLine(CASES.slice(0, 3), done([CASES[0].case_id]))).toBe('1 of 3 cases submitted. Take as long as you need.');
    expect(casesLine(CASES.slice(0, 2), done(CASES.slice(0, 2).map((c) => c.case_id)))).toBe('2 of 2 cases submitted.');
    expect(withQuery('/review/start', '?campaign=a b', { next: '/review/case/X?campaign=a' })).toBe('/review/start?campaign=a+b&next=%2Freview%2Fcase%2FX%3Fcampaign%3Da');
    expect(withQuery('/review', '')).toBe('/review');
  });

  it('safeReturnPath accepts review pages only', () => {
    expect(safeReturnPath('/review/case/CASE_001?campaign=x')).toBe('/review/case/CASE_001?campaign=x');
    expect(safeReturnPath('/review')).toBe('/review');
    for (const bad of [null, '', 'https://evil.example/review', '//evil.example/review', '/reviewer', '/countries/KOR', '/review/start?next=/review', 'javascript:alert(1)']) expect(safeReturnPath(bad)).toBeNull();
  });

  it('draftStatus reads v2 and v1 drafts', () => {
    expect(draftStatus(null)).toBe('not_started');
    expect(draftStatus({ version: 2, step: 'brief', reached: 'brief', blind: { choice: null, choices: [] }, notes: [] })).toBe('not_started');
    expect(draftStatus({ version: 2, step: 'brief', reached: 'brief', blind: { choice: null, choices: [] }, notes: [{ id: 'n', text: 't' }] })).toBe('in_progress');
    expect(draftStatus({ version: 2, step: 'reveal', reached: 'reveal', blind: { choice: 'partner' } })).toBe('in_progress');
    expect(draftStatus({ version: 1, step: 'context', blind: { choice: null, factors: [] } })).toBe('not_started');
    expect(draftStatus({ version: 1, step: 'blind', blind: { choice: null, factors: [] } })).toBe('in_progress');
  });

  it('the deeper links carry the names the home page uses; rapid fire is in the main nav, right after the profile', () => {
    expect(REVIEW_DEEPER_LINKS.map((l) => l.label)).toEqual(['Challenge the methodology', 'Find a case we got wrong', 'Review the framework']);
    expect(REVIEW_LINKS.map((l) => l.label)).toEqual(['Overview', 'Your profile', 'Rapid fire', 'Your cases']);
  });
});
