// /review: the campaign's start page (UX v2, docs/QC_UX_REVIEW.md 14). It leads with "Help us break the AIB
// Explorer" and three short paragraphs (what is being tested, what NEIS wants to learn, how a case works), the
// reviewer's own cases ("3 cases. Take as long as you need.": no time per case is shown, owner decision 2026-12-07),
// and ONE primary action (ReviewLayout.tsx primaryAction): to the profile when there is none; then through the
// one-minute calibration when it has not been read to the next open case (an unfinished one first; the resume state
// is said under the button); once every assigned case is in, "Finish with rapid fire" (owner decision 2026-12-16:
// rapid fire after the cases), with a quiet "Skip it and see your summary" beside it so the round is never a gate. Only once every assigned case is in does it
// offer "Want to go deeper?" (methodology, a case we got wrong, the framework). Lower down: the campaign, what happens to the answers (getSink().mode said
// plainly: Demo stays in this browser / Packet you download and send a file / Live sent to private RMI storage; the
// endpoint URL and the service behind it are never shown), in Live mode a "Send them again" notice for answers whose
// sending was never confirmed (sink.ts pendingSubmissions; re-sent with the same ids), and a download of this
// browser's answers as one packet file for NEIS (in Live mode it also carries the reviewer's unconfirmed sends from
// outside the campaign, such as an issue reported on an Explorer page: downloadableSubmissions).

import { useState } from 'react';
import { Link } from 'react-router';
import { Notice } from '../../components/ui.tsx';
import { downloadText } from '../../lib/download.ts';
import { useTitle } from '../../shell/title.ts';
import type { ReviewCase, Submission } from '../model.ts';
import { casesAction, MODULE, primaryAction, REVIEW_DEEPER_LINKS, REVIEW_PATH, SKIP_LABEL, useReviewCtx, withQuery, type PrimaryAction } from '../ReviewLayout.tsx';
import { buildPacket, getSink, packetFileName, pendingSubmissions, sinkMode, type SinkMode } from '../sink.ts';

/** What each storage mode means for the reviewer (design 5 step 1). */
export const SINK_MODE_TEXT: Readonly<Record<SinkMode, { title: string; body: string }>> = {
  local: {
    title: 'Demo mode: your answers stay in this browser',
    body: 'Nothing is sent anywhere. When you have finished, download your answers as one file below and send it to NEIS. Clearing this browser’s site data deletes them.',
  },
  packet: {
    title: 'Packet mode: you download and send a file',
    body: 'Each time you submit, your browser downloads a small file with your answers. Send the files to NEIS. A copy also stays in this browser.',
  },
  http: {
    title: 'Live mode: your answers are sent to NEIS',
    body: 'Each answer is sent, when you submit it, to private RMI storage that only the NEIS team can open. Nothing is published. A copy also stays in this browser, so nothing is lost if sending fails: an answer that did not go through can be sent again from this page.',
  },
};

/** Live mode only: answers kept in this browser whose sending was never confirmed. */
export const PENDING_TEXT = {
  title: (n: number) => `${n === 1 ? '1 answer has' : `${n} answers have`} not reached NEIS yet`,
  body: 'They are safe in this browser. Send them again now; sending an answer twice is harmless. If it keeps failing, download your answers below and send the file to NEIS.',
  button: 'Send them again',
  sending: 'Sending…',
} as const;

export const CAMPAIGN_STATUS_TEXT = {
  draft: 'This campaign is a draft: answers given now are for testing the review pages.',
  active: 'This campaign is open.',
  closed: 'This campaign is closed: you can still look through the cases, but NEIS is no longer collecting answers.',
} as const;

/** The three lead paragraphs (the third depends on whether cases have been chosen yet). */
export const HOME_LEAD = {
  title: 'Help us break the AIB Explorer',
  testing: 'We’re testing an analytical tool for deciding where countries should build strategic capabilities, rely on trusted partners, or leave supply open.',
  wantToKnow: 'We want to know where the data, reasoning or recommendations fail.',
  selected: 'We’ve selected cases based on your expertise. You’ll first make your own assessment, then see how the Explorer reached its conclusion.',
  toSelect: 'We select cases based on your expertise, from a two-minute profile. You’ll first make your own assessment, then see how the Explorer reached its conclusion.',
} as const;

/** No time per case is given (owner decision 2026-12-07: unlimited time per case). */
export const TAKE_YOUR_TIME = 'Take as long as you need.';
/** Before the profile: the two quick steps, then the cases with no time limit. */
export const HOME_PLAN = 'About two minutes for your profile and five for the rapid-fire round, then your cases. Take as long as you need on each case.';

/** "3 cases. Take as long as you need." for the reviewer's assigned cases (how many are in once some are). */
export function casesLine(required: readonly ReviewCase[], isSubmitted: (id: string) => boolean): string {
  const n = required.length;
  const done = required.filter((c) => isSubmitted(c.case_id)).length;
  const cases = (k: number) => `${k} ${k === 1 ? 'case' : 'cases'}`;
  if (done === n) return `${done} of ${cases(n)} submitted.`;
  if (done === 0) return `${cases(n)}. ${TAKE_YOUR_TIME}`;
  return `${done} of ${cases(n)} submitted. ${TAKE_YOUR_TIME}`;
}

function ActionNote({ action, next, nCases }: { action: PrimaryAction; next: ReviewCase | null; nCases: number }) {
  void nCases;
  switch (action.state) {
    case 'no_profile':
      return <>First, a two-minute profile of what you know. It decides which cases you are given and stays in this browser.</>;
    case 'rapid':
      return <>Your cases are in. To finish, an optional 5 minutes of short statements from the Explorer&rsquo;s results: agree or disagree on instinct.</>;
    case 'rapid_resume':
      return <>You have an unfinished rapid-fire round. Your answers so far are saved in this browser.</>;
    case 'no_cases':
      return <>No case in this campaign matches your profile yet. Your cases page lets you add areas or choose a case yourself.</>;
    case 'calibration':
      return <>First, one minute on how to read the cases. Then {next ? <>&ldquo;{next.title}&rdquo;</> : 'your first case'}.</>;
    case 'resume':
      return (
        <>
          You have an unfinished case: <strong className="text-paper">{next?.title}</strong>. Your answers so far are saved in this browser.
        </>
      );
    case 'next':
      return <>Next: {next?.title}.</>;
    case 'all_done':
      return <>You have submitted every assigned case. Thank you: nothing more is required.</>;
  }
}

/**
 * What "Download your answers" puts in the packet: the reviewer's answers in this campaign, then any of their
 * unconfirmed sends not among them (live mode; e.g. an issue reported on an Explorer page, which has no campaign).
 * Only the reviewer's own (a packet holds one reviewer), each id once.
 */
export function downloadableSubmissions(mine: readonly Submission[], pending: readonly Submission[], reviewerId: string | null): Submission[] {
  if (!reviewerId) return [...mine];
  const seen = new Set(mine.map((s) => s.submission_id));
  const extra: Submission[] = [];
  for (const s of pending) {
    if (s.reviewer?.reviewer_id !== reviewerId || seen.has(s.submission_id)) continue;
    seen.add(s.submission_id);
    extra.push(s);
  }
  return [...mine, ...extra];
}

/** Live mode: the answers whose sending was never confirmed, with one button that sends them again (same ids). */
function PendingNotice() {
  const ctx = useReviewCtx();
  const [, setVersion] = useState(0);
  const [busy, setBusy] = useState(false);
  const [msg, setMsg] = useState<string | null>(null);
  const pending = pendingSubmissions(ctx.storage);
  if (!pending.length && !msg) return null;
  const resend = async () => {
    const sink = getSink(import.meta.env, ctx.storage);
    if (!sink.resendPending || busy) return;
    setBusy(true);
    const r = await sink.resendPending();
    setBusy(false);
    setMsg(r.message);
    setVersion((v) => v + 1);
  };
  return (
    <div data-testid="home-pending" aria-live="polite">
      {pending.length > 0 && (
        <Notice kind="warning" title={PENDING_TEXT.title(pending.length)}>
          {PENDING_TEXT.body}
          <span className="mt-2 block">
            <button type="button" className="btn btn-ghost btn-sm" onClick={() => void resend()} disabled={busy} data-testid="home-resend">
              {busy ? PENDING_TEXT.sending : PENDING_TEXT.button}
            </button>
          </span>
        </Notice>
      )}
      {msg && <p className="mt-2 text-sm text-paper-dim" data-testid="home-resend-result">{msg}</p>}
    </div>
  );
}

export default function ReviewHome() {
  useTitle('Overview', MODULE);
  const ctx = useReviewCtx();
  const mode = sinkMode(import.meta.env);
  const text = SINK_MODE_TEXT[mode];
  const required = ctx.assignments
    .filter((a) => !a.optional)
    .map((a) => ctx.caseById(a.case_id))
    .filter((c): c is ReviewCase => c !== null);
  const action = primaryAction(ctx);
  const next = action.caseId ? ctx.caseById(action.caseId) : null;
  const mine = ctx.mySubmissions;
  const count = (k: string) => mine.filter((s) => s.kind === k).length;
  const rapidStep = action.state === 'rapid' || action.state === 'rapid_resume';
  // the quiet way past the rapid-fire round: to the summary (it is offered only once every assigned case is in)
  const skip = rapidStep ? casesAction(ctx) : null;

  // live mode: this reviewer's unconfirmed sends travel in the download too, also those outside this campaign (an
  // issue reported from an Explorer page carries no campaign, and the intake may refuse it)
  const toDownload = downloadableSubmissions(mine, mode === 'http' ? pendingSubmissions(ctx.storage) : [], ctx.profile?.reviewer_id ?? null);

  const download = () => {
    if (!toDownload.length) return;
    const packet = buildPacket(toDownload);
    downloadText(JSON.stringify(packet, null, 2), packetFileName(packet), 'application/json');
  };

  return (
    <div className="space-y-10">
      <section aria-labelledby="lead-h" className="max-w-3xl">
        <h2 id="lead-h" className="text-2xl font-medium text-paper lg:text-3xl">
          Help us break the <abbr title="Allied Industrial Base">AIB</abbr> Explorer
        </h2>
        <div className="mt-3 space-y-2 text-[0.9375rem] leading-relaxed text-paper-dim" data-testid="home-lead">
          <p>{HOME_LEAD.testing}</p>
          <p>{HOME_LEAD.wantToKnow}</p>
          <p>{ctx.profile ? HOME_LEAD.selected : HOME_LEAD.toSelect}</p>
        </div>
        <p className="mt-4 text-sm font-medium text-paper tabular" data-testid="home-cases-line">
          {ctx.profile && required.length ? casesLine(required, (id) => ctx.statusOf(id) === 'submitted') : HOME_PLAN}
        </p>
        <div className="mt-5">
          <Link className="btn btn-primary" to={action.to} data-testid="home-primary" data-state={action.state}>
            {action.label}
          </Link>
          <p className="mt-2 text-sm text-paper-dim" data-testid="home-resume">
            <ActionNote action={action} next={next} nCases={required.length} />
          </p>
          {skip && (
            <p className="mt-1 text-sm">
              <Link className="text-paper-mute underline hover:text-paper" to={skip.to} data-testid="home-skip-rapid">
                {SKIP_LABEL}
              </Link>
            </p>
          )}
          {ctx.profile && (
            <p className="mt-3 flex flex-wrap gap-x-4 gap-y-1 text-xs text-paper-mute">
              <Link className="link" to={withQuery(REVIEW_PATH.cases, ctx.carry)}>
                See all your cases
              </Link>
              <Link className="link" to={withQuery(REVIEW_PATH.profile, ctx.carry)}>
                Edit your profile
              </Link>
              {action.state !== 'all_done' && mine.some((s) => s.kind === 'case_review') && (
                <Link className="link" to={withQuery(REVIEW_PATH.summary, ctx.carry)}>
                  Your summary so far
                </Link>
              )}
            </p>
          )}
        </div>
      </section>

      {action.state === 'all_done' && (
        <section aria-labelledby="deeper-h" data-testid="home-deeper">
          <h2 id="deeper-h" className="text-lg font-medium text-paper">
            Want to go deeper?
          </h2>
          <p className="mt-1 max-w-3xl text-sm text-paper-mute">Optional. Each is useful on its own; do as much or as little as you like.</p>
          <ul className="mt-3 grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
            {REVIEW_DEEPER_LINKS.map((l) => (
              <li key={l.to} className="card p-4">
                <Link className="text-base font-medium text-paper hover:underline" to={withQuery(l.to, ctx.carry)}>
                  {l.label}
                </Link>
                <p className="mt-1 text-sm text-paper-dim">{l.blurb}</p>
              </li>
            ))}
          </ul>
          <p className="mt-2 text-xs text-paper-mute tabular">
            So far: {count('method_feedback')} methodology answers, {count('framework_answer')} framework answers, {count('break_model') + count('data_issue')} problems reported
            {count('rapid_fire') > 0 ? `, ${count('rapid_fire')} rapid-fire ${count('rapid_fire') === 1 ? 'round' : 'rounds'}` : ''}.
          </p>
        </section>
      )}

      <section aria-labelledby="about-h" className="space-y-4 border-t hairline pt-6">
        <h2 id="about-h" className="text-lg font-medium text-paper">
          About this review
        </h2>
        <div className="max-w-3xl">
          <h3 className="text-base font-medium text-paper">{ctx.campaign.name}</h3>
          {ctx.campaign.description && <p className="mt-1 text-sm leading-relaxed text-paper-dim">{ctx.campaign.description}</p>}
          <ul className="mt-3 list-disc space-y-1 pl-5 text-sm text-paper-dim">
            <li>Disagreement with a reason is the most useful answer you can give. A surprising result is not necessarily an error, and agreeing is not the goal.</li>
            <li>Every judgement question lets you answer &ldquo;Insufficient evidence to judge&rdquo; or &ldquo;Outside my expertise&rdquo;. Written comments are optional.</li>
            <li>Nothing you write is published. Your name is optional and is never shared beyond NEIS.</li>
          </ul>
          <p className="mt-3 text-sm text-paper-mute">{CAMPAIGN_STATUS_TEXT[ctx.campaign.status]}</p>
        </div>

        <Notice kind="info" title={text.title}>
          {text.body}
        </Notice>

        {mode === 'http' && <PendingNotice />}

        {ctx.profile && (
          <div>
            <button type="button" className="btn btn-ghost btn-sm" onClick={download} disabled={!toDownload.length} data-testid="home-download">
              Download your answers ({toDownload.length})
            </button>
            <p className="mt-1 text-xs text-paper-mute">One file with every answer you submitted in this browser, to send to NEIS. It carries your random reviewer code, and your name only if you gave one and did not choose to stay anonymous.</p>
          </div>
        )}

        {ctx.fallbackRules.length > 0 && (
          <p className="text-xs text-paper-mute">
            Note for NEIS: this build&rsquo;s review data does not carry the campaign&rsquo;s {ctx.fallbackRules.join(' and ').replace(/_/g, ' ')}; the standard rules of the review design are used.
          </p>
        )}
      </section>
    </div>
  );
}
