// /review/rapid: the rapid-fire round (docs/QC_REVIEWER_GUIDE.md "Rapid fire"). Owner decision 2026-12-16: it comes
// after the cases (step 4 of the journey; first from 2026-12-07 to 2026-12-16) and is optional, never a gate: the
// page offers "Skip it and see your summary" (or "Back to your cases" while assigned cases are open), and once a round
// is sent the main button is "See your summary" (or "Continue to your cases": ReviewLayout.tsx casesAction). About 30 short statements
// drawn from the Explorer's results (public/data/review/rapid_fire.json through ReviewStore.rapidFire()), one at a
// time in an order shuffled per reviewer (rapidFireFlow.ts). Five answer buttons and a separate Skip (neutral is an
// opinion, a skip is not); an answer moves on at once. Keys 1-5 answer, S skips; Back revises the previous answer;
// "End here and review my answers" is always there. The Explorer's reasons are not shown during the round (they
// would colour later answers): the review screen lists each statement answered, the reviewer's answer, why the
// Explorer says it, a link to the Explorer page, an optional comment and "Report a problem" (IssueReportDialog on
// that page). Then one rapid_fire submission for the round through the build's sink, also when ended early.
// The round autosaves to this browser after every answer (storage.ts rapidFireDraftSlot) and resumes on return.
// It needs a saved reviewer profile but not the calibration screen, and is allowed at any time: no statement is
// about the subject of a review case, so the cases stay unanswered; the open cases at the start are recorded.
// Leaving the round re-reads the layout's state (ctx.refresh), so the home page knows a round is under way.

import { useCallback, useEffect, useMemo, useReducer, useRef, useState } from 'react';
import { Link } from 'react-router';
import { EmptyState, Loading, Notice, ProgressBar, Tag } from '../../components/ui.tsx';
import { useTitle } from '../../shell/title.ts';
import { appCommit } from '../appInfo.ts';
import { TextArea } from '../components/form.tsx';
import { IssueReportDialog } from '../components/IssueReportDialog.tsx';
import { newSubmission } from '../context.ts';
import { reviewStore } from '../data/store.ts';
import { RAPID_FIRE_RATING_LABEL, RAPID_FIRE_RATINGS, RAPID_FIRE_SKIP, type RapidFireAnswer, type RapidFireFile, type RapidFirePayload, type RapidFireRating, type RapidFireStatement, type Submission } from '../model.ts';
import { afterRapidLabel, BACK_TO_CASES_LABEL, casesAction, MODULE, REVIEW_PATH, SKIP_LABEL, useReviewCtx, withQuery } from '../ReviewLayout.tsx';
import {
  draftOf,
  initialRapidFireState,
  isComplete,
  nAnswered,
  rapidFireReducer,
  rapidFireSubmitErrors,
  RAPID_FIRE_COMMENT_MAX,
  RAPID_FIRE_KEY_OF,
  RAPID_FIRE_KEYS,
  restoreRapidFireState,
  shuffleStatementIds,
  rapidFireSeed,
  toRapidFirePayload,
} from '../rapidFireFlow.ts';
import { getSink } from '../sink.ts';
import { rapidFireDraftSlot } from '../storage.ts';

/** The page's words (tests check them for banned words and bare acronyms). */
export const RAPID_TEXT = {
  title: 'Rapid fire',
  eyebrow: 'Step 4 of 4 (optional)',
  lede: (n: number) => {
    const m = Math.max(1, Math.round(n / 6));
    return `${n} short statements drawn from the Explorer’s results. Answer on instinct: about ${m} ${m === 1 ? 'minute' : 'minutes'}.`;
  },
  scale:
    'For each statement, say how far you agree, from 1 (strongly disagree) to 5 (strongly agree). Neutral means your view sits in the middle; Skip means you would rather not say. The Explorer’s reasons come at the end, so they do not colour your answers.',
  keys: 'Keys: 1 to 5 answer, S skips.',
  end: 'End here and review my answers',
  back: 'Back',
  skip: 'Skip',
  reviewTitle: 'Your answers',
  why: 'Why the Explorer says this',
  open: 'Open in the Explorer',
  report: 'Report a problem',
  send: 'Send my answers',
  resume: 'Continue answering',
  reveal: 'Finish and see why the Explorer says these',
  paused: 'The Explorer’s reasons are still hidden, so you can carry on where you stopped. Once you see them the round is closed: you can send what you have answered, but not add to it.',
  thanks: 'Thank you: your answers are recorded.',
  nothingMore: 'Nothing more is required.',
  next: 'When you are ready, your assigned cases are next.',
  noProfile: 'The rapid-fire round uses your profile to group answers by expertise.',
  noData: 'This build has no rapid-fire statements.',
  previous: (date: string) => `You sent a round on ${date}. Nothing more is required here; you can do the round again, and only your latest round counts.`,
  again: 'Do the round again',
} as const;

/** The answer as shown on the review screen. */
export const answerLabel = (a: RapidFireAnswer | undefined): string => (!a ? 'Not answered' : a === RAPID_FIRE_SKIP ? 'Skipped' : RAPID_FIRE_RATING_LABEL[a]);

/** The swatch of each rating: the existing diverging tokens, with the neutral grey in the middle. */
export const RATING_SWATCH: Readonly<Record<RapidFireRating, string>> = {
  strongly_disagree: 'var(--color-div-neg-3)',
  disagree: 'var(--color-div-neg-1)',
  neutral: 'var(--color-div-mid)',
  agree: 'var(--color-div-pos-3)',
  strongly_agree: 'var(--color-div-pos-1)',
};

/** Whether a key press belongs to a text field (then the round's keys do nothing). */
const typing = (t: EventTarget | null): boolean => {
  const el = t as HTMLElement | null;
  if (!el || typeof el.tagName !== 'string') return false;
  const tag = el.tagName.toLowerCase();
  return tag === 'input' || tag === 'textarea' || tag === 'select' || el.isContentEditable === true;
};

const now = (): number => (typeof performance !== 'undefined' && typeof performance.now === 'function' ? performance.now() : Date.now());

type Load = { status: 'loading' } | { status: 'ready'; file: RapidFireFile } | { status: 'error'; message: string; missing: boolean };

export default function RapidFireView() {
  useTitle(RAPID_TEXT.title, MODULE);
  const ctx = useReviewCtx();
  const [load, setLoad] = useState<Load>({ status: 'loading' });
  useEffect(() => {
    let live = true;
    reviewStore()
      .rapidFire()
      .then(
        (file) => live && setLoad({ status: 'ready', file }),
        (e: unknown) => {
          if (!live) return;
          const message = String((e as Error)?.message ?? e);
          setLoad({ status: 'error', message, missing: /404|does not exist/.test(message) });
        },
      );
    return () => {
      live = false;
    };
  }, []);

  return (
    <section aria-labelledby="rapid-h" className="max-w-3xl" data-testid="rapid-fire">
      <header className="mb-5">
        <p className="eyebrow">{RAPID_TEXT.eyebrow}</p>
        <h2 id="rapid-h" className="mt-1 text-xl font-medium text-paper">
          {RAPID_TEXT.title}
        </h2>
        {load.status === 'ready' && (
          <>
            <p className="mt-2 text-[0.9375rem] leading-relaxed text-paper-dim" data-testid="rapid-lede">
              {RAPID_TEXT.lede(load.file.statements.length)}
            </p>
            <p className="mt-1 text-sm leading-relaxed text-paper-mute" data-testid="rapid-scale">
              {RAPID_TEXT.scale}
            </p>
          </>
        )}
        {ctx.profile && ctx.rapidFire !== 'submitted' && (
          <p className="mt-2 text-sm">
            <Link className="text-paper-mute underline hover:text-paper" to={casesAction(ctx).to} data-testid="rapid-skip">
              {casesAction(ctx).state === 'all_done' ? SKIP_LABEL : BACK_TO_CASES_LABEL}
            </Link>
          </p>
        )}
      </header>
      {!ctx.profile ? (
        <EmptyState>
          <span>
            {RAPID_TEXT.noProfile}{' '}
            <Link className="link" to={withQuery(REVIEW_PATH.profile, ctx.carry)}>
              Fill in your profile first
            </Link>
            .
          </span>
        </EmptyState>
      ) : load.status === 'loading' ? (
        <Loading label="Loading the statements…" />
      ) : load.status === 'error' ? (
        load.missing ? (
          <Notice kind="info">
            {RAPID_TEXT.noData} <ContinueLink />
          </Notice>
        ) : (
          <Notice kind="error">
            The statements could not be loaded: {load.message} <ContinueLink />
          </Notice>
        )
      ) : !load.file.statements.length ? (
        <Notice kind="info">
          {RAPID_TEXT.noData} <ContinueLink />
        </Notice>
      ) : (
        <Round key={`${ctx.profile.reviewer_id}|${load.file.set_sha256}`} file={load.file} reviewerId={ctx.profile.reviewer_id} />
      )}
    </section>
  );
}

/** The way on from the round: the summary once every assigned case is in, else the open cases (casesAction). */
function ContinueLink() {
  const ctx = useReviewCtx();
  return (
    <Link className="link" to={casesAction(ctx).to}>
      {afterRapidLabel(ctx)}
    </Link>
  );
}

/** The main button once a round is sent: to the summary, or back to the open cases (through the calibration). */
function ContinueButton({ testId }: { testId: string }) {
  const ctx = useReviewCtx();
  return (
    <Link className="btn btn-primary btn-sm" to={casesAction(ctx).to} data-testid={testId}>
      {afterRapidLabel(ctx)}
    </Link>
  );
}

function Round({ file, reviewerId }: { file: RapidFireFile; reviewerId: string }) {
  const ctx = useReviewCtx();
  // leaving the round: let the layout re-read the stored draft (the home page offers to resume it)
  const refreshOnLeave = useRef(ctx.refresh);
  refreshOnLeave.current = ctx.refresh;
  useEffect(() => () => refreshOnLeave.current(), []);
  const cid = ctx.campaign.campaign_id;
  const slot = rapidFireDraftSlot(cid, reviewerId);
  const byId = useMemo(() => new Map(file.statements.map((s) => [s.id, s])), [file]);
  const ids = useMemo(() => file.statements.map((s) => s.id), [file]);
  const order = useMemo(() => shuffleStatementIds(ids, rapidFireSeed(reviewerId, file.set_sha256)), [ids, reviewerId, file.set_sha256]);
  const openCases = ctx.assignments.filter((a) => !a.optional && ctx.statusOf(a.case_id) !== 'submitted').length;
  const previous = useMemo(
    () => ctx.mySubmissions.filter((s): s is Submission<'rapid_fire'> => s.kind === 'rapid_fire').sort((a, b) => ((a.submitted_at ?? a.created_at) < (b.submitted_at ?? b.created_at) ? 1 : -1))[0] ?? null,
    [ctx.mySubmissions],
  );

  const [started, setStarted] = useState<boolean>(() => !previous || ctx.storage.loadDraft(...slot) !== null);
  const [state, dispatch] = useReducer(rapidFireReducer, null, () => restoreRapidFireState(ctx.storage.loadDraft(...slot), { set_sha256: file.set_sha256, order }) ?? initialRapidFireState(ids, { reviewer_id: reviewerId, set_sha256: file.set_sha256, open_cases_at_start: openCases }));
  const [busy, setBusy] = useState(false);
  const [msg, setMsg] = useState<string | null>(null);
  const [report, setReport] = useState<RapidFireStatement | null>(null);
  const reviewHeading = useRef<HTMLHeadingElement | null>(null);

  // autosave after every change (the clock reading is not saved); a sent round leaves no draft
  useEffect(() => {
    if (!started) return;
    if (state.phase === 'submitted') ctx.storage.deleteDraft(...slot);
    else ctx.storage.saveDraft(...slot, draftOf(state));
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [state, started]);

  // when a statement is shown, start its clock
  useEffect(() => {
    if (started && state.phase === 'answering') dispatch({ type: 'shown', at: now() });
  }, [started, state.phase, state.index]);

  const answer = useCallback((a: RapidFireAnswer) => dispatch({ type: 'answer', answer: a, at: now() }), []);

  // the answer buttons that had focus go away when the round moves to the review screen (or the reasons are
  // shown): move focus to its heading so keyboard and screen-reader users land at the top of what is new
  useEffect(() => {
    if (started && state.phase === 'review') reviewHeading.current?.focus();
  }, [started, state.phase, state.revealed]);

  // keys: 1-5 answer, S skips (not while typing, not with a modifier, not while the report dialog is open)
  useEffect(() => {
    if (!started || state.phase !== 'answering' || report) return;
    const onKey = (e: KeyboardEvent) => {
      if (e.ctrlKey || e.metaKey || e.altKey || typing(e.target)) return;
      const a = RAPID_FIRE_KEYS[e.key];
      if (!a) return;
      e.preventDefault();
      answer(a);
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [started, state.phase, report, answer]);

  const submit = async () => {
    if (busy || !ctx.profile || rapidFireSubmitErrors(state).length) return;
    setBusy(true);
    const payload: RapidFirePayload = toRapidFirePayload(state, file.statements);
    const sub = newSubmission('rapid_fire', payload, {
      profile: ctx.profile,
      campaign_id: cid,
      page_context: null,
      release: { data_release: file.data_release ?? ctx.manifest.data_release.id, app_commit: appCommit() },
    });
    const r = await getSink(undefined, ctx.storage).submit(sub);
    setBusy(false);
    setMsg(r.message);
    if (r.ok) {
      dispatch({ type: 'submitted' });
      ctx.refresh();
    }
  };

  if (!started && previous)
    return (
      <div className="panel p-5" data-testid="rapid-previous">
        <p className="text-sm text-paper-dim">{RAPID_TEXT.previous((previous.submitted_at ?? previous.created_at).slice(0, 10))}</p>
        <div className="mt-4 flex flex-wrap items-center gap-3">
          <ContinueButton testId="rapid-continue" />
          <button
            type="button"
            className="btn btn-ghost btn-sm"
            onClick={() => {
              ctx.storage.deleteDraft(...slot);
              setStarted(true);
            }}
          >
            {RAPID_TEXT.again}
          </button>
          <Link className="btn btn-quiet btn-sm" to={withQuery(REVIEW_PATH.home, ctx.carry)}>
            Back to the overview
          </Link>
        </div>
      </div>
    );

  const total = state.order.length;
  if (state.phase === 'answering') {
    const id = state.order[state.index];
    const st = byId.get(id);
    const current = state.answers[id];
    const position = state.index + 1;
    return (
      <div data-testid="rapid-round" data-index={state.index}>
        <div className="mb-3">
          <p className="text-sm font-medium text-paper tabular" role="status" aria-live="polite" aria-atomic="true" data-testid="rapid-progress">
            {position} of {total}
            <span className="sr-only">: {st?.text}</span>
          </p>
          <div className="mt-2">
            <ProgressBar value={nAnswered(state)} max={total} label={`${nAnswered(state)} answered`} />
          </div>
        </div>
        <figure className="panel px-5 py-8 sm:px-8 sm:py-10" data-testid="rapid-statement" data-statement={id}>
          <blockquote className="text-xl font-medium leading-snug text-paper sm:text-2xl">{st?.text ?? id}</blockquote>
        </figure>
        <div role="group" aria-label="Your answer" className="mt-4 grid grid-cols-1 gap-2 sm:grid-cols-5" data-testid="rapid-answers">
          {RAPID_FIRE_RATINGS.map((r) => (
            <button
              key={r}
              type="button"
              data-answer={r}
              aria-pressed={current === r}
              aria-keyshortcuts={RAPID_FIRE_KEY_OF[r]}
              onClick={() => answer(r)}
              className={`flex min-h-12 w-full items-center gap-3 border bg-ink-800 px-3 py-2.5 text-left text-sm transition-colors hover:border-paper hover:text-paper sm:flex-col sm:items-center sm:justify-center sm:gap-1 sm:text-center ${current === r ? 'border-signal text-paper' : 'hairline text-paper-dim'}`}
              style={{ boxShadow: `inset 0 3px 0 ${RATING_SWATCH[r]}` }}
            >
              <span className="tabular text-xs text-paper-mute" aria-hidden="true">
                {RAPID_FIRE_KEY_OF[r]}
              </span>
              <span>{RAPID_FIRE_RATING_LABEL[r]}</span>
              <span className="sr-only"> (key {RAPID_FIRE_KEY_OF[r]})</span>
            </button>
          ))}
        </div>
        <div className="mt-3 flex flex-wrap items-center justify-between gap-2">
          <div className="flex flex-wrap gap-2">
            <button type="button" className="btn btn-quiet btn-sm" onClick={() => dispatch({ type: 'back' })} disabled={state.index <= state.locked}>
              &larr; {RAPID_TEXT.back}
            </button>
            <button type="button" className="btn btn-quiet btn-sm" aria-keyshortcuts="S" aria-pressed={current === RAPID_FIRE_SKIP} onClick={() => answer(RAPID_FIRE_SKIP)} data-answer={RAPID_FIRE_SKIP}>
              {RAPID_TEXT.skip} <span className="text-paper-mute">(S)</span>
            </button>
          </div>
          <button type="button" className="btn btn-quiet btn-sm" onClick={() => dispatch({ type: 'end' })} data-testid="rapid-end">
            {RAPID_TEXT.end}
          </button>
        </div>
        <p className="mt-3 text-xs text-paper-mute">{RAPID_TEXT.keys} Your answers are saved in this browser as you go.</p>
      </div>
    );
  }

  // the review screen (and, once sent, the thank-you above it)
  const sent = state.phase === 'submitted';
  const complete = isComplete(state);
  // ended early: a pause, with the reasons still hidden (they would colour the answers still to come)
  if (!state.revealed && !sent) {
    const answered = state.order.filter((x) => !!state.answers[x]);
    const skippedSoFar = answered.filter((x) => state.answers[x] === RAPID_FIRE_SKIP).length;
    return (
      <div data-testid="rapid-paused">
        <h3 ref={reviewHeading} tabIndex={-1} className="text-lg font-medium text-paper outline-none">
          {RAPID_TEXT.reviewTitle}
        </h3>
        <p className="mt-1 text-sm text-paper-dim" data-testid="rapid-count">
          You answered {answered.length - skippedSoFar} of {total} statements{skippedSoFar ? ` and skipped ${skippedSoFar}` : ''}. {total - answered.length} not reached.
        </p>
        <p className="mt-2 text-sm text-paper-mute">{RAPID_TEXT.paused}</p>
        <div className="mt-4 flex flex-wrap gap-3">
          <button type="button" className="btn btn-primary btn-sm" onClick={() => dispatch({ type: 'resume' })}>
            {RAPID_TEXT.resume}
          </button>
          <button type="button" className="btn btn-ghost btn-sm" onClick={() => dispatch({ type: 'reveal' })} disabled={answered.length === 0} data-testid="rapid-reveal">
            {RAPID_TEXT.reveal}
          </button>
        </div>
      </div>
    );
  }
  const done = state.order.slice(0, state.locked).filter((x) => !!state.answers[x]);
  const skipped = done.filter((x) => state.answers[x] === RAPID_FIRE_SKIP).length;
  const errors = rapidFireSubmitErrors(state);
  return (
    <div data-testid="rapid-review" data-phase={state.phase}>
      {sent && (
        <div className="mb-6" data-testid="rapid-thanks">
          <Notice kind="info" title={RAPID_TEXT.thanks}>
            <p>
              {RAPID_TEXT.nothingMore} {RAPID_TEXT.next} You can still read why the Explorer says each statement below, and report a problem.
            </p>
            <p className="mt-3 flex flex-wrap items-center gap-x-4 gap-y-2">
              <ContinueButton testId="rapid-continue" />
              <Link className="text-sm text-paper-mute hover:text-paper" to={withQuery(REVIEW_PATH.home, ctx.carry)}>
                Back to the overview
              </Link>
            </p>
          </Notice>
        </div>
      )}
      <h3 ref={reviewHeading} tabIndex={-1} className="text-lg font-medium text-paper outline-none">
        {RAPID_TEXT.reviewTitle}
      </h3>
      <p className="mt-1 text-sm text-paper-dim" data-testid="rapid-count">
        You answered {done.length - skipped} of {total} statements{skipped ? ` and skipped ${skipped}` : ''}.
        {!complete && ` ${total - done.length} not reached.`}
      </p>
      <ol className="mt-4 space-y-3" data-testid="rapid-list">
        {done.map((sid) => {
          const st = byId.get(sid);
          if (!st) return null;
          const a = state.answers[sid];
          return (
            <li key={sid} className="panel p-4" data-statement={sid}>
              <div className="flex flex-wrap items-start justify-between gap-2">
                <p className="text-[0.9375rem] font-medium text-paper">{st.text}</p>
                <Tag accent={a !== RAPID_FIRE_SKIP}>{answerLabel(a)}</Tag>
              </div>
              <div className="mt-3 border-l-2 border-l-ink-500 pl-3">
                <p className="eyebrow">{RAPID_TEXT.why}</p>
                <p className="mt-1 text-sm leading-relaxed text-paper-dim" data-testid="rapid-basis">
                  {st.basis}
                </p>
              </div>
              <div className="mt-3 flex flex-wrap items-center gap-x-4 gap-y-1 text-sm">
                <Link className="link" to={st.explorer_path} target="_blank" rel="noreferrer">
                  {RAPID_TEXT.open}
                </Link>
                <button type="button" className="btn btn-quiet btn-sm" onClick={() => setReport(st)}>
                  {RAPID_TEXT.report}
                </button>
              </div>
              {!sent ? (
                <div className="mt-3">
                  <TextArea label="Comment (optional)" rows={2} value={state.comments[sid] ?? ''} onChange={(v) => dispatch({ type: 'comment', id: sid, text: v.slice(0, RAPID_FIRE_COMMENT_MAX) })} />
                </div>
              ) : state.comments[sid] ? (
                <p className="mt-3 text-sm text-paper-mute">Your comment: {state.comments[sid]}</p>
              ) : null}
            </li>
          );
        })}
      </ol>
      {!sent && (
        <div className="mt-5 panel p-4">
          <p className="text-sm text-paper-dim">
            {complete ? 'One submission for the whole round. Add comments first if you like.' : 'You can send the answers you have given; the statements not reached are left out.'}
          </p>
          <button type="button" className="btn btn-primary btn-sm mt-3" onClick={() => void submit()} disabled={busy || errors.length > 0} data-testid="rapid-send">
            {busy ? 'Sending…' : complete ? RAPID_TEXT.send : `${RAPID_TEXT.send} (${done.length} of ${total})`}
          </button>
          {errors.length > 0 && <p className="mt-2 text-sm text-paper-mute">{errors[0]}</p>}
        </div>
      )}
      {sent && (
        <div className="mt-5">
          <ContinueButton testId="rapid-continue-bottom" />
        </div>
      )}
      {msg && (
        <p role="status" className="mt-2 text-sm text-paper-dim">
          {msg}
        </p>
      )}
      <IssueReportDialog
        open={report !== null}
        onClose={() => setReport(null)}
        mode="data_issue"
        target={report?.explorer_path ?? null}
        campaignId={cid}
        displayedResult={report?.text ?? null}
        initialText={report ? `Rapid-fire statement ${report.id} (“${report.text}”): ` : null}
        store={ctx.storage}
        onSubmitted={() => ctx.refresh()}
      />
    </div>
  );
}

