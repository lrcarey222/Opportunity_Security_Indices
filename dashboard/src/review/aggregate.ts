// Everything the internal QC dashboard (/review/admin) and the CSV exports summarise from submissions
// (docs/QC_SYSTEM_DESIGN.md 6.6): overview, coverage, anchor coverage against the campaign target,
// model-vs-expert and expert-vs-expert agreement per case, blind-vs-reveal transitions, the disagreement
// taxonomy, priority fixes (materiality x confidence the issue is real x breadth; adjudication overrides;
// corroboration raises confidence, capped at 1; frequency shown, never used alone), unresolved critical
// issues, and method / framework / decision-use / threat summaries.
// Rules: "I don't know" blind answers and verdict 7 are counted but excluded from every agreement
// denominator; a case with fewer than 3 interpretable reviews is "too few reviews to summarise" and its
// shares are null. No kappa, no significance. Expert disagreement is evidence to investigate, not a vote.
// UX v2 (blind.ux_version === 2, reveal.verdict_code): the three reviewer states (none of these / insufficient
// evidence / outside expertise) are counted and reported but, like "I don't know", kept out of every agreement
// denominator; the verdict taxonomy, prior x validity x persuasion, evidence gaps, product questions, notes and
// drivers are summarised beside the v1 outputs (section "UX v2" below), and v1 submissions aggregate unchanged.
// Rapid fire (section "rapid fire" at the end): per statement, by product, by expertise match and by whether the
// round started before or after the reviewer's cases; the latest round per reviewer; skips kept out of every share.
// Pure: no IO.

import {
  DISAGREEING_VERDICT_CODES,
  DONT_KNOW,
  DRIVER_FACTOR_LABEL,
  EVIDENCE_GAP_LABEL,
  INSUFFICIENT_EVIDENCE,
  ISSUE_TYPE_LABEL,
  NONE_OF_THESE,
  NOTE_CONVERSION_LABEL,
  OUTSIDE_EXPERTISE,
  PRODUCT_QUESTIONS,
  REVIEWER_STATES,
  REVIEW_VERDICT_CODES,
  REVIEW_VERDICT_ISSUE_TYPE,
  RAPID_FIRE_RATING_SCORE,
  RAPID_FIRE_SKIP,
  MATCH_WEIGHT,
  SEVERITY_WEIGHT,
  VERDICT_ISSUE_TYPE,
  type Adjudication,
  type AdjudicationStatus,
  type Campaign,
  type CaseReviewPayload,
  type DataIssuePayload,
  type DecisionUsePayload,
  type DriverFactor,
  type EvidenceGap,
  type ExpertiseMatch,
  type FrameworkAnswerPayload,
  type FrameworkScenario,
  type IssueType,
  type MethodCard,
  type MethodFeedbackPayload,
  type NoteConversion,
  type Persuasion,
  type RapidFireAnswer,
  type RapidFirePayload,
  type RapidFirePolarity,
  type RapidFireProduct,
  type RapidFireStatement,
  type ReviewCase,
  type ReviewProduct,
  type ReviewVerdictCode,
  type RobustnessClass,
  type Severity,
  type Submission,
  type SubmissionKind,
  type ThreatReviewPayload,
  type Validity,
  type Verdict,
} from './model.ts';
import { explorerComparisonValue, explorerStageSet, priorDiffers, productOf, stageJaccard, verdictCodeConsistency, type BlindAnswerV2 } from './flow.ts';
import { caseTags, DEFAULT_MIN_CONFIDENCE, isExpertIn, normaliseCountryTag, normaliseSectorTag, normaliseStageTag, profileMatchesCase, reporterConfidence, tagConfidence } from './tags.ts';

export const MIN_REVIEWS_TO_SUMMARISE = 3;
export const TOO_FEW_LABEL = 'Too few reviews to summarise';
/** Reporter confidence assumed when a report carries none (no rating on the matching tags). */
export const DEFAULT_REPORTER_CONFIDENCE = 0.5;

const ISSUE_TYPES = Object.keys(ISSUE_TYPE_LABEL) as IssueType[];
const SEVERITIES: Severity[] = ['cosmetic', 'minor', 'material', 'critical'];
const CLOSED: readonly AdjudicationStatus[] = ['resolved', 'rejected', 'duplicate', 'wont_fix'];

type Sub<K extends SubmissionKind> = Submission<K>;
const ofKind = <K extends SubmissionKind>(subs: readonly Submission[], k: K): Sub<K>[] => subs.filter((s): s is Sub<K> => s.kind === k);
const when = (s: Submission) => s.submitted_at ?? s.created_at ?? '';

// ---- de-duplication -----------------------------------------------------------------------------------------

/** One copy of each submission_id (the latest submitted), in a stable order. */
export function dedupeSubmissions(subs: readonly Submission[]): Submission[] {
  const by = new Map<string, Submission>();
  for (const s of subs) {
    if (!s || typeof s.submission_id !== 'string') continue;
    const prev = by.get(s.submission_id);
    if (!prev || when(s) > when(prev)) by.set(s.submission_id, s);
  }
  return [...by.values()].sort((a, b) => (when(a) < when(b) ? -1 : when(a) > when(b) ? 1 : a.submission_id < b.submission_id ? -1 : 1));
}

/** Whether a case review is complete enough to count: a stored blind choice and a verdict 1-7. */
const isCompleteReview = (p: CaseReviewPayload | null | undefined): boolean =>
  !!p &&
  typeof p.case_id === 'string' &&
  typeof p.blind === 'object' &&
  p.blind !== null &&
  typeof p.blind.choice === 'string' &&
  typeof p.reveal === 'object' &&
  p.reveal !== null &&
  typeof p.reveal.verdict === 'number' &&
  p.reveal.verdict >= 1 &&
  p.reveal.verdict <= 7;

/**
 * Case reviews, the latest per (reviewer, case): a reviewer who resubmits counts once. Incomplete reviews
 * (no blind choice or no verdict: a hand-edited or truncated packet) are left out rather than miscounted.
 */
export function latestCaseReviews(subs: readonly Submission[]): Sub<'case_review'>[] {
  const by = new Map<string, Sub<'case_review'>>();
  for (const s of ofKind(dedupeSubmissions(subs), 'case_review')) {
    if (!s.reviewer || !isCompleteReview(s.payload)) continue;
    const k = `${s.reviewer.reviewer_id}|${s.payload.case_id}`;
    const prev = by.get(k);
    if (!prev || when(s) >= when(prev)) by.set(k, s);
  }
  return [...by.values()];
}

/** Whether a case review is an outside-expertise answer (counted, never in an agreement denominator). */
export const isOutsideAnswer = (p: CaseReviewPayload): boolean =>
  p.blind?.choice === DONT_KNOW || p.blind?.choice === OUTSIDE_EXPERTISE || p.reveal?.verdict === 7 || p.reveal?.verdict_code === 'outside_expertise';
/** Whether the blind answer is a v2 reviewer state (none of these / insufficient evidence / outside expertise). */
export const isReviewerStateAnswer = (p: CaseReviewPayload): boolean => typeof p.blind?.choice === 'string' && REVIEWER_STATES.includes(p.blind.choice);
/** Reviews kept out of every agreement denominator: outside expertise (v1 or v2) and the v2 reviewer states. */
export const isExcludedFromAgreement = (p: CaseReviewPayload): boolean => isOutsideAnswer(p) || isReviewerStateAnswer(p);
/** Whether a case review was given with the v2 blind question. */
export const isV2Review = (p: CaseReviewPayload): boolean => p.blind?.ux_version === 2;
const isPersuaded = (v: Verdict | undefined) => v === 2;
const isRejecting = (v: Verdict | undefined) => v === 4 || v === 5 || v === 6;

// ---- per-case agreement ------------------------------------------------------------------------------------

export interface CaseAgreement {
  case_id: string;
  kind: string | null;
  title: string | null;
  anchor: boolean;
  model_choice: string | null;
  model_label: string | null;
  n_reviews: number;
  n_dont_know: number;
  n_verdict7: number;
  /** Reviews outside expertise (DONT_KNOW / OUTSIDE_EXPERTISE or verdict 7; a review with both counts once). */
  n_outside: number;
  /** v2 reviewer states (reported; not in agreement denominators). */
  n_none_of_these: number;
  n_insufficient_evidence: number;
  /** Every review kept out of the agreement denominators (outside expertise + reviewer states). */
  n_excluded: number;
  n_interpretable: number;
  /** Blind choices of the interpretable reviews. */
  blind_distribution: Record<string, number>;
  /** The most frequent blind choice(s); ties listed in option order. */
  modal: string[];
  /** Expert vs expert: share of interpretable reviews on the modal answer (null when too few). */
  modal_share: number | null;
  n_matching_model: number;
  n_persuaded: number;
  n_rejecting: number;
  share_matching_model: number | null;
  share_persuaded: number | null;
  share_rejecting: number | null;
  verdict_counts: Record<number, number>;
  /** v2 verdict statements (reviews without one are v1 and appear only in verdict_counts). */
  verdict_code_counts: Partial<Record<ReviewVerdictCode, number>>;
  /** Expert prior differed from the Explorer and the evidence persuaded them (v2; see priorPersuasion). */
  n_prior_differs_persuaded: number;
  /** Sector chains: mean Jaccard overlap of the reviewers' stage sets with the Explorer's (null when none). */
  mean_stage_jaccard: number | null;
  issue_types: Partial<Record<IssueType, number>>;
  suggested_choices: Record<string, number>;
  /** Reviews made against a different snapshot than the current case file (another data release). */
  n_snapshot_mismatch: number;
  too_few: boolean;
  summary_label: string | null;
}

const share = (n: number, d: number): number | null => (d > 0 ? n / d : null);

/** Agreement per case: every case in `cases` (reviewed or not) plus any reviewed case missing from them. */
export function caseAgreement(subs: readonly Submission[], cases: readonly ReviewCase[]): CaseAgreement[] {
  const reviews = latestCaseReviews(subs);
  const byCase = new Map<string, Sub<'case_review'>[]>();
  for (const r of reviews) byCase.set(r.payload.case_id, [...(byCase.get(r.payload.case_id) ?? []), r]);
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const ids = [...cases.map((c) => c.case_id), ...[...byCase.keys()].filter((id) => !caseById.has(id)).sort()];
  return ids.map((id) => {
    const c = caseById.get(id) ?? null;
    const rs = byCase.get(id) ?? [];
    const model = c ? explorerComparisonValue(c.kind, c.snapshot) : null;
    const interp = rs.filter((r) => !isExcludedFromAgreement(r.payload));
    const dist: Record<string, number> = {};
    for (const r of interp) dist[r.payload.blind.choice] = (dist[r.payload.blind.choice] ?? 0) + 1;
    const order = c?.answer_options?.map((o) => o.value) ?? [];
    const top = Math.max(0, ...Object.values(dist));
    const modal = top > 0 ? Object.keys(dist).filter((k) => dist[k] === top).sort((a, b) => (order.indexOf(a) + 1 || 999) - (order.indexOf(b) + 1 || 999) || (a < b ? -1 : 1)) : [];
    const nMatch = model === null ? 0 : interp.filter((r) => r.payload.blind.choice === model).length;
    const nPers = interp.filter((r) => isPersuaded(r.payload.reveal?.verdict)).length;
    const nRej = interp.filter((r) => isRejecting(r.payload.reveal?.verdict)).length;
    const verdicts: Record<number, number> = { 1: 0, 2: 0, 3: 0, 4: 0, 5: 0, 6: 0, 7: 0 };
    const codes: Partial<Record<ReviewVerdictCode, number>> = {};
    const issues: Partial<Record<IssueType, number>> = {};
    const suggested: Record<string, number> = {};
    const stageSet = c ? explorerStageSet(c.kind, c.snapshot) : null;
    const jac: number[] = [];
    for (const r of rs) {
      const v = r.payload.reveal?.verdict;
      if (v) verdicts[v] = (verdicts[v] ?? 0) + 1;
      const code = r.payload.reveal?.verdict_code;
      if (code && REVIEW_VERDICT_CODES.includes(code)) codes[code] = (codes[code] ?? 0) + 1;
      const set = reviewerStageSet(r.payload);
      if (stageSet && set) jac.push(stageJaccard(set, stageSet));
      const t = disagreementType(r.payload);
      if (t) issues[t] = (issues[t] ?? 0) + 1;
      const sc = r.payload.reveal?.suggested_choice;
      if (sc) suggested[sc] = (suggested[sc] ?? 0) + 1;
    }
    const tooFew = interp.length < MIN_REVIEWS_TO_SUMMARISE;
    return {
      case_id: id,
      kind: c?.kind ?? null,
      title: c?.title ?? null,
      anchor: c?.anchor === true,
      model_choice: model,
      model_label: c?.snapshot?.conclusion?.label ?? null,
      n_reviews: rs.length,
      n_dont_know: rs.filter((r) => r.payload.blind?.choice === DONT_KNOW).length,
      n_verdict7: rs.filter((r) => r.payload.reveal?.verdict === 7).length,
      n_outside: rs.filter((r) => isOutsideAnswer(r.payload)).length,
      n_none_of_these: rs.filter((r) => r.payload.blind?.choice === NONE_OF_THESE).length,
      n_insufficient_evidence: rs.filter((r) => r.payload.blind?.choice === INSUFFICIENT_EVIDENCE).length,
      n_excluded: rs.length - interp.length,
      n_interpretable: interp.length,
      blind_distribution: dist,
      modal,
      modal_share: tooFew ? null : share(top, interp.length),
      n_matching_model: nMatch,
      n_persuaded: nPers,
      n_rejecting: nRej,
      share_matching_model: tooFew || model === null ? null : share(nMatch, interp.length),
      share_persuaded: tooFew ? null : share(nPers, interp.length),
      share_rejecting: tooFew ? null : share(nRej, interp.length),
      verdict_counts: verdicts,
      verdict_code_counts: codes,
      n_prior_differs_persuaded: rs.filter((r) => isPersuadedByEvidence(r.payload, c)).length,
      mean_stage_jaccard: jac.length ? jac.reduce((a, b) => a + b, 0) / jac.length : null,
      issue_types: issues,
      suggested_choices: suggested,
      n_snapshot_mismatch: c ? rs.filter((r) => r.payload.case_snapshot_sha256 !== c.snapshot_sha256).length : 0,
      too_few: tooFew,
      summary_label: tooFew ? TOO_FEW_LABEL : null,
    };
  });
}

/**
 * The disagreement type a case review records. v2: the issue type each disagreeing statement maps to
 * (REVIEW_VERDICT_ISSUE_TYPE), and for "same conclusion, different reasons" the type the reviewer picked (a right
 * answer for a contested reason is still a finding); agreeing and outside-expertise statements record none.
 * v1 (verdicts 3-6 only): the stated issue type, else the verdict's.
 */
export function disagreementType(p: CaseReviewPayload): IssueType | null {
  const code = p.reveal?.verdict_code;
  if (code) {
    if (DISAGREEING_VERDICT_CODES.includes(code)) return REVIEW_VERDICT_ISSUE_TYPE[code] ?? p.reveal.main_issue?.type ?? null;
    if (code === 'same_different_reasons') return p.reveal.main_issue?.type ?? null;
    return null;
  }
  const v = p.reveal?.verdict;
  if (v !== 3 && v !== 4 && v !== 5 && v !== 6) return null;
  return p.reveal.main_issue?.type ?? VERDICT_ISSUE_TYPE[v] ?? null;
}

// ---- blind vs reveal ----------------------------------------------------------------------------------------

export type TransitionKind =
  | 'agreed_confirmed'
  | 'agreed_doubtful'
  | 'agreed_rejecting'
  | 'differed_persuaded'
  | 'differed_unconvinced'
  | 'differed_rejecting'
  | 'outside'
  | 'reviewer_state'
  | 'inconsistent'
  | 'no_model';

export interface TransitionSummary {
  counts: Record<TransitionKind, number>;
  /** blind choice x model choice x verdict, for the transition chart. */
  matrix: { blind: string; model: string; verdict: number; n: number }[];
  /** Reviews whose verdict contradicts their own blind answer (verdict 1 with a different blind answer; verdict 2 with the same). */
  inconsistent: { submission_id: string; case_id: string; blind: string; model: string; verdict: number }[];
}

/** How each blind prior moved after the reveal. */
export function blindRevealTransitions(subs: readonly Submission[], cases: readonly ReviewCase[]): TransitionSummary {
  const model = new Map(cases.map((c) => [c.case_id, explorerComparisonValue(c.kind, c.snapshot)]));
  const counts: Record<TransitionKind, number> = {
    agreed_confirmed: 0, agreed_doubtful: 0, agreed_rejecting: 0, differed_persuaded: 0, differed_unconvinced: 0, differed_rejecting: 0, outside: 0, reviewer_state: 0, inconsistent: 0, no_model: 0,
  };
  const cells = new Map<string, { blind: string; model: string; verdict: number; n: number }>();
  const inconsistent: TransitionSummary['inconsistent'] = [];
  for (const r of latestCaseReviews(subs)) {
    const p = r.payload;
    const m = model.get(p.case_id) ?? null;
    const v = p.reveal?.verdict;
    if (isOutsideAnswer(p)) {
      counts.outside++;
      continue;
    }
    if (isReviewerStateAnswer(p)) {
      counts.reviewer_state++;
      continue;
    }
    if (m === null) {
      counts.no_model++;
      continue;
    }
    const same = p.blind.choice === m;
    const key = `${p.blind.choice}|${m}|${v}`;
    const cell = cells.get(key) ?? { blind: p.blind.choice, model: m, verdict: v, n: 0 };
    cell.n++;
    cells.set(key, cell);
    if ((v === 1 && !same) || (v === 2 && same)) {
      counts.inconsistent++;
      inconsistent.push({ submission_id: r.submission_id, case_id: p.case_id, blind: p.blind.choice, model: m, verdict: v });
      continue;
    }
    if (same) counts[v === 1 ? 'agreed_confirmed' : v === 3 ? 'agreed_doubtful' : 'agreed_rejecting']++;
    else counts[v === 2 ? 'differed_persuaded' : v === 3 ? 'differed_unconvinced' : 'differed_rejecting']++;
  }
  return { counts, matrix: [...cells.values()].sort((a, b) => b.n - a.n || (a.blind < b.blind ? -1 : 1)), inconsistent };
}

// ---- coverage -----------------------------------------------------------------------------------------------

export type CoverageDimension = 'sector' | 'country' | 'stage' | 'kind';

export interface CoverageRow {
  dimension: CoverageDimension;
  key: string;
  n_cases: number;
  n_cases_reviewed: number;
  n_reviews: number;
  n_interpretable: number;
}

const inScope = (cases: readonly ReviewCase[], campaign?: Campaign | null) => (campaign?.case_ids?.length ? cases.filter((c) => campaign.case_ids.includes(c.case_id)) : [...cases]);

/** Cases and reviews by sector tag, country, stage and kind (a case counts under each of its tags). */
export function coverage(subs: readonly Submission[], cases: readonly ReviewCase[], campaign?: Campaign | null): CoverageRow[] {
  const agree = new Map(caseAgreement(subs, cases).map((a) => [a.case_id, a]));
  const rows = new Map<string, CoverageRow>();
  const bump = (dimension: CoverageDimension, key: string, c: ReviewCase) => {
    const k = `${dimension}|${key}`;
    const row = rows.get(k) ?? { dimension, key, n_cases: 0, n_cases_reviewed: 0, n_reviews: 0, n_interpretable: 0 };
    const a = agree.get(c.case_id);
    row.n_cases++;
    if (a && a.n_reviews > 0) row.n_cases_reviewed++;
    row.n_reviews += a?.n_reviews ?? 0;
    row.n_interpretable += a?.n_interpretable ?? 0;
    rows.set(k, row);
  };
  for (const c of inScope(cases, campaign)) {
    const t = caseTags(c);
    for (const s of t.sectors.length ? t.sectors : ['(none)']) bump('sector', s, c);
    for (const s of t.countries.length ? t.countries : ['(none)']) bump('country', s, c);
    bump('stage', t.stage ?? '(none)', c);
    bump('kind', c.kind, c);
  }
  const dimOrder: CoverageDimension[] = ['kind', 'sector', 'country', 'stage'];
  return [...rows.values()].sort((a, b) => dimOrder.indexOf(a.dimension) - dimOrder.indexOf(b.dimension) || (a.key < b.key ? -1 : 1));
}

export interface AnchorCoverageRow {
  case_id: string;
  title: string | null;
  target: number;
  n_reviews: number;
  n_interpretable: number;
  remaining: number;
  /** Met on interpretable reviews (outside-expertise answers do not count toward the target). */
  met: boolean;
}

export function anchorCoverage(subs: readonly Submission[], cases: readonly ReviewCase[], campaign: Campaign | null | undefined): AnchorCoverageRow[] {
  const anchors = campaign?.anchor_cases?.length ? campaign.anchor_cases : cases.filter((c) => c.anchor).map((c) => c.case_id);
  const target = campaign?.target_reviews_per_anchor ?? MIN_REVIEWS_TO_SUMMARISE;
  const agree = new Map(caseAgreement(subs, cases).map((a) => [a.case_id, a]));
  const titles = new Map(cases.map((c) => [c.case_id, c.title]));
  return anchors.map((id) => {
    const a = agree.get(id);
    const ni = a?.n_interpretable ?? 0;
    return { case_id: id, title: titles.get(id) ?? null, target, n_reviews: a?.n_reviews ?? 0, n_interpretable: ni, remaining: Math.max(0, target - ni), met: ni >= target };
  });
}

// ---- disagreement taxonomy ---------------------------------------------------------------------------------

export interface TaxonomyRow {
  issue_type: IssueType;
  label: string;
  from_case_reviews: number;
  from_framework: number;
  from_decision_use: number;
  total: number;
}

/** Low actionability: a decision-use answer of 1 or 2 on "actionable". */
export const isLowActionability = (p: DecisionUsePayload): boolean => p.actionable === 1 || p.actionable === 2;
/** A framework mismatch (an answer other than the intended one; "I don't know" is not a mismatch). */
export const isFrameworkMismatch = (p: FrameworkAnswerPayload): boolean => p.answer !== DONT_KNOW && p.answer !== p.intended_answer;

export function disagreementTaxonomy(subs: readonly Submission[]): TaxonomyRow[] {
  const rows = new Map<IssueType, TaxonomyRow>(ISSUE_TYPES.map((t) => [t, { issue_type: t, label: ISSUE_TYPE_LABEL[t], from_case_reviews: 0, from_framework: 0, from_decision_use: 0, total: 0 }]));
  for (const r of latestCaseReviews(subs)) {
    const t = disagreementType(r.payload);
    if (t) rows.get(t)!.from_case_reviews++;
  }
  const all = dedupeSubmissions(subs);
  for (const f of ofKind(all, 'framework_answer')) if (f.payload && isFrameworkMismatch(f.payload)) rows.get('framework')!.from_framework++;
  for (const d of ofKind(all, 'decision_use')) if (d.payload && isLowActionability(d.payload)) rows.get('actionability')!.from_decision_use++;
  for (const row of rows.values()) row.total = row.from_case_reviews + row.from_framework + row.from_decision_use;
  return [...rows.values()];
}

// ---- priority fixes -----------------------------------------------------------------------------------------

export type PrioritySource = 'data_issue' | 'break_model' | 'case_review' | 'method_feedback';

export interface PriorityItem {
  /** Stable for the same inputs: the grouping key of the issue. */
  group_id: string;
  source: PrioritySource;
  title: string;
  issue_type: IssueType;
  severity: Severity;
  materiality: number;
  confidence_real: number;
  confidence_basis: 'adjudication' | 'reports';
  affected_outputs: number;
  breadth: number;
  score: number;
  /** Frequency: shown, never used alone. */
  n_reports: number;
  n_reviewers: number;
  submission_ids: string[];
  adjudication_status: AdjudicationStatus | null;
  unresolved: boolean;
  case_id: string | null;
  metric_id: string | null;
  country: string | null;
  tech: string | null;
  stage: string | null;
}

interface Report {
  sub: Submission;
  source: PrioritySource;
  group: string;
  title: string;
  issue_type: IssueType;
  severity: Severity;
  confidence: number;
  affected_default: number;
  case_id: string | null;
  metric_id: string | null;
  country: string | null;
  tech: string | null;
  stage: string | null;
}

/** A case review's materiality (design 6.6 gives none for verdicts): "probably wrong" 4-6 material, 3 minor. */
export const VERDICT_SEVERITY: Readonly<Partial<Record<Verdict, Severity>>> = { 3: 'minor', 4: 'material', 5: 'material', 6: 'material' };
/** A v2 statement's materiality: a wrong fact, a missing factor, the weighting, the rule or a poorly defined
 *  recommendation "material"; insufficient evidence and "same conclusion, different reasons" minor (the
 *  conclusion itself is not disputed). */
export const VERDICT_CODE_SEVERITY: Readonly<Partial<Record<ReviewVerdictCode, Severity>>> = {
  same_different_reasons: 'minor',
  plausible_insufficient: 'minor',
  wrong_fact: 'material',
  missing_factor: 'material',
  wrong_weighting: 'material',
  wrong_rule: 'material',
  too_broad: 'material',
};
/** A method card's materiality answer (1-4) as a severity; unanswered = minor. */
export const METHOD_MATERIALITY_SEVERITY: Readonly<Record<1 | 2 | 3 | 4, Severity>> = { 1: 'cosmetic', 2: 'minor', 3: 'material', 4: 'critical' };

/** The expertise match of a report on a data point (reviewer tags vs the point's country / technology / stage). */
export function reportMatch(sub: Submission, at: { country: string | null; tech: string | null; stage: string | null }): { match: ExpertiseMatch; reporter: number | null } {
  const ex = sub.reviewer.expertise;
  if (!ex) return { match: 'adjacent', reporter: null };
  const holder = { ...ex };
  const sector = at.tech ? normaliseSectorTag(at.tech) : null;
  const pseudo = { sector_groups: sector ? [sector] : [], country_groups: at.country ? [at.country] : [], stage: at.stage, key: {} };
  return {
    match: profileMatchesCase(holder, pseudo, DEFAULT_MIN_CONFIDENCE),
    reporter: reporterConfidence(holder, { sectors: pseudo.sector_groups, countries: pseudo.country_groups, stage: at.stage }),
  };
}

function reportsOf(subs: readonly Submission[], cases: readonly ReviewCase[], cards: readonly MethodCard[]): Report[] {
  const out: Report[] = [];
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const cardById = new Map(cards.map((c) => [c.card_id, c]));
  const all = dedupeSubmissions(subs);
  for (const s of all) {
    if (s.kind === 'data_issue' || s.kind === 'break_model') {
      const p = s.payload as DataIssuePayload;
      if (!p) continue;
      const pc = s.page_context ?? null;
      const country = normaliseCountryTag(p.metric?.country ?? pc?.country ?? null);
      const tech = normaliseSectorTag(p.metric?.tech ?? pc?.tech ?? null) ?? p.metric?.tech ?? pc?.tech ?? null;
      const stage = normaliseStageTag(p.metric?.stage ?? pc?.stage ?? null);
      const metricId = p.metric?.id ?? null;
      const { match, reporter } = reportMatch(s, { country, tech, stage });
      const where = [country, tech, stage].filter(Boolean).join(' / ');
      out.push({
        sub: s,
        source: s.kind,
        group: `data:${metricId ?? (pc?.route ?? '-')}:${country ?? '-'}:${tech ?? '-'}:${stage ?? '-'}${metricId ? '' : `:${pc?.node ?? pc?.pair ?? pc?.sid ?? '-'}`}`,
        title: `${p.metric?.label ?? metricId ?? 'Page'}${where ? ` (${where})` : ''}: ${p.what_is_wrong}`,
        issue_type: 'data',
        severity: SEVERITIES.includes(p.severity) ? p.severity : 'minor',
        confidence: (reporter ?? DEFAULT_REPORTER_CONFIDENCE) * MATCH_WEIGHT[match],
        affected_default: 1,
        case_id: null,
        metric_id: metricId,
        country,
        tech,
        stage,
      });
    } else if (s.kind === 'case_review') {
      const p = s.payload as CaseReviewPayload;
      const t = p ? disagreementType(p) : null;
      // verdict 7 gives no type; a reviewer who answered "I don't know" / "outside my expertise" blind but still
      // judged the result wrong after the reveal is a report, weighted as outside their expertise
      if (!p || !t) continue;
      const c = caseById.get(p.case_id);
      const ct = c ? caseTags(c) : { sectors: [], countries: [], stage: null };
      const conf = typeof p.blind?.confidence === 'number' ? p.blind.confidence / 5 : DEFAULT_REPORTER_CONFIDENCE;
      const match: ExpertiseMatch = isOutsideAnswer(p) ? 'outside' : (p.expertise_match ?? 'adjacent');
      out.push({
        sub: s,
        source: 'case_review',
        group: `case:${p.case_id}:${t}`,
        title: `${c?.title ?? p.case_id}: ${p.reveal.main_issue?.text ?? ISSUE_TYPE_LABEL[t]}`,
        issue_type: t,
        severity: (p.reveal.verdict_code ? VERDICT_CODE_SEVERITY[p.reveal.verdict_code] : VERDICT_SEVERITY[p.reveal.verdict]) ?? 'minor',
        confidence: conf * MATCH_WEIGHT[match],
        affected_default: 1,
        case_id: p.case_id,
        metric_id: p.reveal.main_issue?.metric_ids?.[0] ?? null,
        country: ct.countries[0] ?? c?.key?.iso3 ?? null,
        tech: ct.sectors[0] ?? null,
        stage: ct.stage,
      });
    } else if (s.kind === 'method_feedback') {
      const p = s.payload as MethodFeedbackPayload;
      if (!p || (p.stance !== 'reject' && p.stance !== 'modify') || p.outside_expertise) continue;
      const card = cardById.get(p.card_id);
      const ex = s.reviewer.expertise;
      let match: ExpertiseMatch = 'adjacent';
      let rep: number | null = null;
      if (ex && card) {
        match = card.method_tags.some((t) => isExpertIn(ex, 'method', t, DEFAULT_MIN_CONFIDENCE)) ? 'in' : 'outside';
        const rs = card.method_tags.map((t) => tagConfidence(ex, 'method', t)).filter((x): x is number => x !== null);
        rep = rs.length ? Math.max(...rs) / 5 : null;
      }
      out.push({
        sub: s,
        source: 'method_feedback',
        group: `method:${p.card_id}`,
        title: `${card?.title ?? p.card_id}: ${p.stance}${p.alternative ? ` (${p.alternative})` : ''}`,
        issue_type: 'method',
        severity: p.materiality ? METHOD_MATERIALITY_SEVERITY[p.materiality] : 'minor',
        confidence: (rep ?? DEFAULT_REPORTER_CONFIDENCE) * MATCH_WEIGHT[match],
        affected_default: card?.affected_outputs?.length || 1,
        case_id: null,
        metric_id: null,
        country: null,
        tech: null,
        stage: null,
      });
    }
  }
  return out;
}

/** The latest adjudication of each submission (a decided status wins over 'open' at the same time). */
export function latestAdjudications(adjs: readonly Adjudication[]): Map<string, Adjudication> {
  const by = new Map<string, Adjudication>();
  for (const a of adjs) {
    if (!a || typeof a.submission_id !== 'string') continue;
    const prev = by.get(a.submission_id);
    if (!prev || a.decided_at > prev.decided_at || (a.decided_at === prev.decided_at && prev.status === 'open')) by.set(a.submission_id, a);
  }
  return by;
}

const affectedCount = (x: Adjudication['affected_outputs']): number | null => (typeof x === 'number' && Number.isFinite(x) && x >= 0 ? x : Array.isArray(x) ? x.length : null);
/** breadth = 1 + log2(1 + affected outputs) (design 6.6). */
export const breadthOf = (affected: number): number => 1 + Math.log2(1 + Math.max(0, affected));

export interface PriorityOptions {
  cards?: readonly MethodCard[];
}

/**
 * Priority fixes, ranked by materiality x confidence-real x breadth (design 6.6). Reports on the same issue
 * (same metric and cell, same case and issue type, same method card; or linked by an adjudication's
 * duplicate_of) are one item. Confidence: the adjudication's when one is decided (rejected = 0), else the
 * reports' combined as independent evidence, 1 - prod(1 - c_reviewer), capped at 1, where c = reporter
 * confidence x expertise match weight. Ordered by score, then materiality, then reports, then id.
 */
export function priorityFixes(subs: readonly Submission[], cases: readonly ReviewCase[], adjudications: readonly Adjudication[] = [], opts: PriorityOptions = {}): PriorityItem[] {
  const reports = reportsOf(subs, cases, opts.cards ?? []);
  const adj = latestAdjudications(adjudications);
  // duplicate_of links move a report into the group of the report it duplicates
  const groupOfSub = new Map(reports.map((r) => [r.sub.submission_id, r.group]));
  for (const r of reports) {
    const a = adj.get(r.sub.submission_id);
    const target = a?.duplicate_of ? groupOfSub.get(a.duplicate_of) : undefined;
    if (target) r.group = target;
  }
  const groups = new Map<string, Report[]>();
  for (const r of reports) groups.set(r.group, [...(groups.get(r.group) ?? []), r]);

  const items: PriorityItem[] = [];
  for (const [gid, rs] of groups) {
    const first = rs[0];
    const severity = rs.map((r) => r.severity).sort((a, b) => SEVERITIES.indexOf(b) - SEVERITIES.indexOf(a))[0];
    // the deciding adjudication: the latest decided one among the group's reports (a duplicate link is not a verdict on the issue)
    const decided = rs
      .map((r) => adj.get(r.sub.submission_id))
      .filter((a): a is Adjudication => !!a && !(a.status === 'duplicate' && a.duplicate_of && groupOfSub.get(a.duplicate_of) === gid))
      .sort((a, b) => (a.decided_at < b.decided_at ? 1 : -1));
    const ruling = decided.find((a) => a.status !== 'open') ?? decided[0] ?? null;
    let confidence: number;
    let basis: PriorityItem['confidence_basis'] = 'reports';
    if (ruling && ruling.status !== 'open') {
      basis = 'adjudication';
      confidence = ruling.status === 'rejected' || ruling.status === 'duplicate' ? (ruling.confidence_real ?? 0) : (ruling.confidence_real ?? 1);
    } else if (ruling && ruling.confidence_real !== null && ruling.confidence_real !== undefined) {
      basis = 'adjudication';
      confidence = ruling.confidence_real;
    } else {
      const perReviewer = new Map<string, number>();
      for (const r of rs) perReviewer.set(r.sub.reviewer.reviewer_id, Math.max(perReviewer.get(r.sub.reviewer.reviewer_id) ?? 0, r.confidence));
      confidence = 1 - [...perReviewer.values()].reduce((p, c) => p * (1 - Math.min(1, Math.max(0, c))), 1);
    }
    confidence = Math.min(1, Math.max(0, confidence));
    const affected = (ruling ? affectedCount(ruling.affected_outputs) : null) ?? Math.max(...rs.map((r) => r.affected_default));
    const materiality = SEVERITY_WEIGHT[severity];
    const breadth = breadthOf(affected);
    const status = ruling?.status ?? null;
    items.push({
      group_id: gid,
      source: first.source,
      title: first.title,
      issue_type: (ruling?.issue_type as IssueType | null) ?? first.issue_type,
      severity,
      materiality,
      confidence_real: confidence,
      confidence_basis: basis,
      affected_outputs: affected,
      breadth,
      score: materiality * confidence * breadth,
      n_reports: rs.length,
      n_reviewers: new Set(rs.map((r) => r.sub.reviewer.reviewer_id)).size,
      submission_ids: rs.map((r) => r.sub.submission_id).sort(),
      adjudication_status: status,
      unresolved: status === null || !CLOSED.includes(status),
      case_id: first.case_id,
      metric_id: first.metric_id,
      country: first.country,
      tech: first.tech,
      stage: first.stage,
    });
  }
  return items.sort((a, b) => b.score - a.score || b.materiality - a.materiality || b.n_reports - a.n_reports || (a.group_id < b.group_id ? -1 : 1));
}

/** Critical issues not resolved, rejected, duplicated or declined (and not judged unreal). */
export const unresolvedCritical = (items: readonly PriorityItem[]): PriorityItem[] => items.filter((i) => i.severity === 'critical' && i.unresolved && i.confidence_real > 0);

// ---- method, framework, decision-use and threat summaries ---------------------------------------------------

export interface MethodSummary {
  card_id: string;
  title: string | null;
  n: number;
  n_outside: number;
  stance: Record<string, number>;
  mean_materiality: number | null;
  bias: Record<string, number>;
  alternatives: string[];
}

export function methodSummary(subs: readonly Submission[], cards: readonly MethodCard[] = []): MethodSummary[] {
  const fb = ofKind(dedupeSubmissions(subs), 'method_feedback').filter((s) => s.payload && typeof s.payload.card_id === 'string');
  const ids = [...new Set([...cards.map((c) => c.card_id), ...fb.map((s) => s.payload.card_id)])];
  return ids.map((id) => {
    const rs = fb.filter((s) => s.payload.card_id === id).map((s) => s.payload);
    const stance: Record<string, number> = { retain: 0, modify: 0, reject: 0, unsure: 0 };
    const bias: Record<string, number> = {};
    for (const p of rs) {
      stance[p.stance] = (stance[p.stance] ?? 0) + 1;
      bias[p.bias_direction] = (bias[p.bias_direction] ?? 0) + 1;
    }
    const mats = rs.map((p) => p.materiality).filter((m): m is 1 | 2 | 3 | 4 => typeof m === 'number');
    return {
      card_id: id,
      title: cards.find((c) => c.card_id === id)?.title ?? null,
      n: rs.length,
      n_outside: rs.filter((p) => p.outside_expertise).length,
      stance,
      mean_materiality: mats.length ? mats.reduce((a, b) => a + b, 0) / mats.length : null,
      bias,
      alternatives: rs.map((p) => p.alternative ?? '').filter((x) => x.trim()),
    };
  });
}

export interface FrameworkSummary {
  scenario_id: string;
  concept: string | null;
  intended_answer: string | null;
  n: number;
  n_dont_know: number;
  n_correct: number;
  share_correct: number | null;
  answers: Record<string, number>;
  confusing_terms: Record<string, number>;
  too_few: boolean;
}

export function frameworkSummary(subs: readonly Submission[], scenarios: readonly FrameworkScenario[] = []): FrameworkSummary[] {
  const fa = ofKind(dedupeSubmissions(subs), 'framework_answer').filter((s) => s.payload && typeof s.payload.scenario_id === 'string');
  const ids = [...new Set([...scenarios.map((s) => s.scenario_id), ...fa.map((s) => s.payload.scenario_id)])];
  return ids.map((id) => {
    const sc = scenarios.find((s) => s.scenario_id === id) ?? null;
    const rs = fa.filter((s) => s.payload.scenario_id === id).map((s) => s.payload);
    const intended = sc?.intended_answer ?? rs[0]?.intended_answer ?? null;
    const answers: Record<string, number> = {};
    const terms: Record<string, number> = {};
    for (const p of rs) {
      answers[p.answer] = (answers[p.answer] ?? 0) + 1;
      for (const t of p.confusing_terms ?? []) terms[t] = (terms[t] ?? 0) + 1;
    }
    const known = rs.filter((p) => p.answer !== DONT_KNOW);
    // correctness is recomputed against the current scenario, not trusted from the payload
    const nCorrect = known.filter((p) => p.answer === intended).length;
    const tooFew = known.length < MIN_REVIEWS_TO_SUMMARISE;
    return {
      scenario_id: id,
      concept: sc?.concept ?? null,
      intended_answer: intended,
      n: rs.length,
      n_dont_know: rs.length - known.length,
      n_correct: nCorrect,
      share_correct: tooFew ? null : share(nCorrect, known.length),
      answers,
      confusing_terms: terms,
      too_few: tooFew,
    };
  });
}

const mean = (xs: (number | null | undefined)[]): number | null => {
  const v = xs.filter((x): x is number => typeof x === 'number' && Number.isFinite(x));
  return v.length ? v.reduce((a, b) => a + b, 0) / v.length : null;
};

export interface DecisionUseSummary {
  case_id: string;
  n: number;
  mean_actionable: number | null;
  mean_identifies_problem: number | null;
  mean_separates: number | null;
  mean_right_geography: number | null;
  n_low_actionability: number;
}

export function decisionUseSummary(subs: readonly Submission[]): DecisionUseSummary[] {
  const du = ofKind(dedupeSubmissions(subs), 'decision_use').filter((s) => s.payload && typeof s.payload.case_id === 'string');
  return [...new Set(du.map((s) => s.payload.case_id))].sort().map((id) => {
    const rs = du.filter((s) => s.payload.case_id === id).map((s) => s.payload);
    return {
      case_id: id,
      n: rs.length,
      mean_actionable: mean(rs.map((p) => p.actionable)),
      mean_identifies_problem: mean(rs.map((p) => p.identifies_problem)),
      mean_separates: mean(rs.map((p) => p.separates_diagnosis_from_prescription)),
      mean_right_geography: mean(rs.map((p) => p.right_geography)),
      n_low_actionability: rs.filter(isLowActionability).length,
    };
  });
}

export interface ThreatSummary {
  case_id: string;
  n: number;
  mean_reduces_threat: number | null;
  mean_scale_sufficient: number | null;
  mean_timing_plausible: number | null;
  mean_commercially_plausible: number | null;
  missing_constraints: Record<string, number>;
  /** Reviews of a threat snapshot other than the current one. */
  n_snapshot_mismatch: number;
}

/** Threat-review means per case; with the current threat snapshot hashes by case, reviews of an older snapshot are counted. */
export function threatSummary(subs: readonly Submission[], currentThreatSha?: Readonly<Record<string, string>>): ThreatSummary[] {
  const tr = ofKind(dedupeSubmissions(subs), 'threat_review').filter((s) => s.payload && typeof s.payload.case_id === 'string');
  return [...new Set(tr.map((s) => s.payload.case_id))].sort().map((id) => {
    const rs: ThreatReviewPayload[] = tr.filter((s) => s.payload.case_id === id).map((s) => s.payload);
    const mc: Record<string, number> = {};
    for (const p of rs) for (const m of p.missing_constraints ?? []) mc[m] = (mc[m] ?? 0) + 1;
    const cur = currentThreatSha?.[id];
    return {
      case_id: id,
      n: rs.length,
      mean_reduces_threat: mean(rs.map((p) => p.reduces_threat)),
      mean_scale_sufficient: mean(rs.map((p) => p.scale_sufficient)),
      mean_timing_plausible: mean(rs.map((p) => p.timing_plausible)),
      mean_commercially_plausible: mean(rs.map((p) => p.commercially_plausible)),
      missing_constraints: mc,
      n_snapshot_mismatch: cur ? rs.filter((p) => p.threat_snapshot_sha256 !== cur).length : 0,
    };
  });
}

export interface RobustnessSummary {
  counts: Record<RobustnessClass | 'missing', number>;
  drivers: Record<string, number>;
}

/** Robustness classes of the cases (from their snapshots; 'missing' when a case carries none). */
export function robustnessSummary(cases: readonly ReviewCase[]): RobustnessSummary {
  const counts: RobustnessSummary['counts'] = { stable: 0, sensitive: 0, fragile: 0, not_testable: 0, missing: 0 };
  const drivers: Record<string, number> = {};
  for (const c of cases) {
    const r = c.snapshot?.robustness;
    if (!r) {
      counts.missing++;
      continue;
    }
    counts[r.class] = (counts[r.class] ?? 0) + 1;
    for (const d of r.drivers ?? []) drivers[d] = (drivers[d] ?? 0) + 1;
  }
  return { counts, drivers };
}

// ---- overview -----------------------------------------------------------------------------------------------

export interface Overview {
  n_submissions: number;
  n_reviewers: number;
  by_kind: Record<SubmissionKind, number>;
  n_cases_in_scope: number;
  n_cases_reviewed: number;
  n_case_reviews: number;
  n_outside_answers: number;
  /** v2 reviewer-state answers (none of these / insufficient evidence), reported apart from outside expertise. */
  n_reviewer_state_answers: number;
  /** Case reviews made with the v2 blind question. */
  n_v2_reviews: number;
  n_anchor_cases: number;
  n_anchor_met: number;
  sectors_covered: string[];
  countries_covered: string[];
  n_data_reports: number;
  n_open_data_reports: number;
  n_unresolved_critical: number;
  /** Data releases the submissions were made against: more than one means agreement mixes releases. */
  data_releases: string[];
  n_snapshot_mismatch: number;
}

export interface DashboardInput {
  submissions: readonly Submission[];
  cases: readonly ReviewCase[];
  campaign?: Campaign | null;
  adjudications?: readonly Adjudication[];
  cards?: readonly MethodCard[];
  scenarios?: readonly FrameworkScenario[];
  /** The rapid-fire statements (public/data/review/rapid_fire.json), for their text, product and polarity. */
  rapidFire?: readonly RapidFireStatement[];
}

export interface Dashboard {
  overview: Overview;
  coverage: CoverageRow[];
  anchors: AnchorCoverageRow[];
  agreement: CaseAgreement[];
  transitions: TransitionSummary;
  taxonomy: TaxonomyRow[];
  priorities: PriorityItem[];
  unresolved_critical: PriorityItem[];
  methods: MethodSummary[];
  framework: FrameworkSummary[];
  decision_use: DecisionUseSummary[];
  threat: ThreatSummary[];
  robustness: RobustnessSummary;
  /** UX v2 summaries (empty when no v2 review is in). */
  v2: V2Summaries;
  /** The rapid-fire statements (empty when no round is in). */
  rapid_fire: RapidFireSummary;
}

/** Everything the admin dashboard shows, from one call. Missing inputs give empty sections, never a throw. */
export function buildDashboard(input: DashboardInput): Dashboard {
  const subs = dedupeSubmissions(input.submissions ?? []).filter((s) => !input.campaign || s.campaign_id === null || s.campaign_id === input.campaign.campaign_id);
  const cases = inScope(input.cases ?? [], input.campaign);
  const adjs = input.adjudications ?? [];
  const agreement = caseAgreement(subs, cases);
  const anchors = anchorCoverage(subs, cases, input.campaign);
  const priorities = priorityFixes(subs, cases, adjs, { cards: input.cards });
  const crit = unresolvedCritical(priorities);
  const byKind: Record<SubmissionKind, number> = { case_review: 0, method_feedback: 0, framework_answer: 0, decision_use: 0, threat_review: 0, data_issue: 0, break_model: 0, rapid_fire: 0 };
  for (const s of subs) byKind[s.kind] = (byKind[s.kind] ?? 0) + 1;
  const reviewed = agreement.filter((a) => a.n_reviews > 0);
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const sectors = new Set<string>();
  const countries = new Set<string>();
  for (const a of reviewed) {
    const c = caseById.get(a.case_id);
    if (!c) continue;
    const t = caseTags(c);
    t.sectors.forEach((x) => sectors.add(x));
    t.countries.forEach((x) => countries.add(x));
  }
  const dataReports = priorities.filter((p) => p.source === 'data_issue' || p.source === 'break_model');
  return {
    overview: {
      n_submissions: subs.length,
      n_reviewers: new Set(subs.map((s) => s.reviewer.reviewer_id)).size,
      by_kind: byKind,
      n_cases_in_scope: cases.length,
      n_cases_reviewed: reviewed.length,
      n_case_reviews: agreement.reduce((n, a) => n + a.n_reviews, 0),
      n_outside_answers: agreement.reduce((n, a) => n + a.n_outside, 0),
      n_reviewer_state_answers: agreement.reduce((n, a) => n + a.n_none_of_these + a.n_insufficient_evidence, 0),
      n_v2_reviews: latestCaseReviews(subs).filter((r) => isV2Review(r.payload)).length,
      n_anchor_cases: anchors.length,
      n_anchor_met: anchors.filter((a) => a.met).length,
      sectors_covered: [...sectors].sort(),
      countries_covered: [...countries].sort(),
      n_data_reports: dataReports.reduce((n, p) => n + p.n_reports, 0),
      n_open_data_reports: dataReports.filter((p) => p.unresolved).reduce((n, p) => n + p.n_reports, 0),
      n_unresolved_critical: crit.length,
      data_releases: [...new Set(subs.map((s) => s.data_release).filter((x): x is string => !!x))].sort(),
      n_snapshot_mismatch: agreement.reduce((n, a) => n + a.n_snapshot_mismatch, 0),
    },
    coverage: coverage(subs, cases),
    anchors,
    agreement,
    transitions: blindRevealTransitions(subs, cases),
    taxonomy: disagreementTaxonomy(subs),
    priorities,
    unresolved_critical: crit,
    methods: methodSummary(subs, input.cards ?? []),
    framework: frameworkSummary(subs, input.scenarios ?? []),
    decision_use: decisionUseSummary(subs),
    threat: threatSummary(subs),
    robustness: robustnessSummary(cases),
    v2: v2Summaries(subs, cases),
    rapid_fire: rapidFireSummary(subs, input.rapidFire ?? []),
  };
}

// ---- UX v2 --------------------------------------------------------------------------------------------------
// Outputs beside the v1 ones. All use the latest review per (reviewer, case). A v1 review (no verdict_code) is
// counted as such and never given v2 fields it did not record.

/** The stage set a sector-chain blind answer names (null for other kinds, reviewer states and v1 answers). */
export function reviewerStageSet(p: CaseReviewPayload): string[] | null {
  const ch = p.blind?.choices;
  if (!Array.isArray(ch) || isReviewerStateAnswer(p) || isOutsideAnswer(p)) return null;
  return ch.filter((x): x is string => typeof x === 'string');
}

export type PriorBucket = 'same' | 'different' | 'reviewer_state' | 'unknown';

/** Prior: the stored prior_differs (what the reviewer was compared with at submission), else recomputed from the case. */
export function priorOf(p: CaseReviewPayload, c: ReviewCase | null | undefined): PriorBucket {
  if (isExcludedFromAgreement(p) && (isReviewerStateAnswer(p) || p.blind?.choice === DONT_KNOW)) return 'reviewer_state';
  const stored = p.reveal?.prior_differs;
  const d = typeof stored === 'boolean' ? stored : c ? priorDiffers(p.blind?.choice, explorerComparisonValue(c.kind, c.snapshot)) : null;
  return d === null ? 'unknown' : d ? 'different' : 'same';
}

/** "Expert prior != Explorer, evidence persuaded": a different blind answer and the statement "persuaded" or persuasion "changed". */
export function isPersuadedByEvidence(p: CaseReviewPayload, c: ReviewCase | null | undefined): boolean {
  if (!p.reveal?.verdict_code) return false;
  return priorOf(p, c) === 'different' && (p.reveal.verdict_code === 'persuaded' || p.reveal.persuasion === 'changed');
}

const bump = <K extends string>(o: Partial<Record<K, number>>, k: K, n = 1) => {
  o[k] = (o[k] ?? 0) + n;
};
const sortedIds = (m: Map<string, unknown>, cases: readonly ReviewCase[]) => {
  const order = cases.map((c) => c.case_id);
  return [...m.keys()].sort((a, b) => (order.indexOf(a) + 1 || 1e9) - (order.indexOf(b) + 1 || 1e9) || (a < b ? -1 : 1));
};
const groupByCase = (subs: readonly Submission[]) => {
  const by = new Map<string, Sub<'case_review'>[]>();
  for (const r of latestCaseReviews(subs)) by.set(r.payload.case_id, [...(by.get(r.payload.case_id) ?? []), r]);
  return by;
};

// -- verdict taxonomy

export interface VerdictCodeCaseRow {
  case_id: string;
  title: string | null;
  product: ReviewProduct | null;
  n_reviews: number;
  /** Reviews with a v2 statement. */
  n_coded: number;
  counts: Partial<Record<ReviewVerdictCode, number>>;
  n_disagreeing: number;
}
export interface VerdictCodeSummary {
  overall: Record<ReviewVerdictCode, number>;
  n_coded: number;
  /** v1 reviews (a 1-7 verdict only). */
  n_uncoded: number;
  by_case: VerdictCodeCaseRow[];
}

export function verdictCodeSummary(subs: readonly Submission[], cases: readonly ReviewCase[]): VerdictCodeSummary {
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const overall = Object.fromEntries(REVIEW_VERDICT_CODES.map((c) => [c, 0])) as Record<ReviewVerdictCode, number>;
  const by = groupByCase(subs);
  let coded = 0;
  let uncoded = 0;
  const rows = sortedIds(by, cases).map((id) => {
    const rs = by.get(id) ?? [];
    const c = caseById.get(id);
    const counts: Partial<Record<ReviewVerdictCode, number>> = {};
    for (const r of rs) {
      const code = r.payload.reveal?.verdict_code;
      if (code && REVIEW_VERDICT_CODES.includes(code)) {
        bump(counts, code);
        overall[code]++;
        coded++;
      } else uncoded++;
    }
    return {
      case_id: id,
      title: c?.title ?? null,
      product: c ? productOf(c.kind) : null,
      n_reviews: rs.length,
      n_coded: Object.values(counts).reduce((a, b) => a + (b ?? 0), 0),
      counts,
      n_disagreeing: DISAGREEING_VERDICT_CODES.reduce((n, k) => n + (counts[k] ?? 0), 0),
    };
  });
  return { overall, n_coded: coded, n_uncoded: uncoded, by_case: rows };
}

// -- prior x validity x persuasion

export interface PriorPersuasionRow {
  prior: PriorBucket;
  validity: Validity | 'unanswered';
  persuasion: Persuasion | 'unanswered';
  n: number;
}
export interface PersuadedReview {
  submission_id: string;
  case_id: string;
  title: string | null;
  product: ReviewProduct | null;
  blind: string;
  model: string | null;
  verdict_code: ReviewVerdictCode;
  validity: Validity | null;
  persuasion: Persuasion | null;
}
export interface PriorPersuasionSummary {
  /** v2 reviews by prior x validity x persuasion (most frequent first). */
  table: PriorPersuasionRow[];
  /** The highlighted group: expert prior differed from the Explorer and the evidence persuaded them. */
  persuaded_group: PersuadedReview[];
  /** Prior differed and persuasion "somewhat" (not in the group; shown beside it). */
  n_partly_persuaded: number;
  /** Statements that contradict the reviewer's own prior ("same conclusion" after a different blind answer, or "persuaded" after the same one). */
  inconsistent: { submission_id: string; case_id: string; verdict_code: ReviewVerdictCode; prior: PriorBucket }[];
  by_case: { case_id: string; n_coded: number; n_prior_same: number; n_prior_different: number; n_reviewer_state: number; n_persuaded_group: number }[];
}

export function priorPersuasion(subs: readonly Submission[], cases: readonly ReviewCase[]): PriorPersuasionSummary {
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const cells = new Map<string, PriorPersuasionRow>();
  const group: PersuadedReview[] = [];
  const inconsistent: PriorPersuasionSummary['inconsistent'] = [];
  let partly = 0;
  const by = groupByCase(subs);
  const byCase: PriorPersuasionSummary['by_case'] = [];
  for (const id of sortedIds(by, cases)) {
    const c = caseById.get(id) ?? null;
    const row = { case_id: id, n_coded: 0, n_prior_same: 0, n_prior_different: 0, n_reviewer_state: 0, n_persuaded_group: 0 };
    for (const r of by.get(id) ?? []) {
      const p = r.payload;
      const code = p.reveal?.verdict_code;
      if (!code) continue;
      row.n_coded++;
      const prior = priorOf(p, c);
      if (prior === 'same') row.n_prior_same++;
      else if (prior === 'different') row.n_prior_different++;
      else if (prior === 'reviewer_state') row.n_reviewer_state++;
      const validity = p.reveal.validity ?? 'unanswered';
      const persuasion = p.reveal.persuasion ?? 'unanswered';
      const k = `${prior}|${validity}|${persuasion}`;
      const cell = cells.get(k) ?? { prior, validity, persuasion, n: 0 };
      cell.n++;
      cells.set(k, cell);
      if (isPersuadedByEvidence(p, c)) {
        row.n_persuaded_group++;
        group.push({
          submission_id: r.submission_id,
          case_id: id,
          title: c?.title ?? null,
          product: c ? productOf(c.kind) : null,
          blind: p.blind.choice,
          model: c ? explorerComparisonValue(c.kind, c.snapshot) : null,
          verdict_code: code,
          validity: p.reveal.validity ?? null,
          persuasion: p.reveal.persuasion ?? null,
        });
      } else if (prior === 'different' && p.reveal.persuasion === 'somewhat') partly++;
      if (prior === 'same' || prior === 'different') {
        if (verdictCodeConsistency(code, prior === 'different') === 'inconsistent') inconsistent.push({ submission_id: r.submission_id, case_id: id, verdict_code: code, prior });
      }
    }
    if (row.n_coded) byCase.push(row);
  }
  const PRIORS: PriorBucket[] = ['different', 'same', 'reviewer_state', 'unknown'];
  const table = [...cells.values()].sort((a, b) => b.n - a.n || PRIORS.indexOf(a.prior) - PRIORS.indexOf(b.prior) || (`${a.validity}|${a.persuasion}` < `${b.validity}|${b.persuasion}` ? -1 : 1));
  return { table, persuaded_group: group, n_partly_persuaded: partly, inconsistent, by_case: byCase };
}

// -- evidence gaps

export type EvidenceGapSource = 'insufficient_evidence' | 'red_team';
export interface EvidenceGapMention {
  submission_id: string;
  reviewer_id: string;
  case_id: string;
  case_kind: string | null;
  product: ReviewProduct | null;
  source: EvidenceGapSource;
  category: EvidenceGap;
  text: string | null;
}
const GAP_KEYS = Object.keys(EVIDENCE_GAP_LABEL) as EvidenceGap[];
const isGap = (x: unknown): x is EvidenceGap => typeof x === 'string' && (GAP_KEYS as string[]).includes(x);
const txt = (x: unknown): string | null => (typeof x === 'string' && x.trim() ? x.trim() : null);

/**
 * One row per evidence-gap mention: each missing-evidence category of an "insufficient evidence" blind answer,
 * and the red-team "single piece of evidence that would most help" (category 'other' when only text was given).
 */
export function evidenceGapMentions(subs: readonly Submission[], cases: readonly ReviewCase[]): EvidenceGapMention[] {
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const out: EvidenceGapMention[] = [];
  for (const r of latestCaseReviews(subs)) {
    const p = r.payload;
    const c = caseById.get(p.case_id);
    const base = { submission_id: r.submission_id, reviewer_id: r.reviewer.reviewer_id, case_id: p.case_id, case_kind: c?.kind ?? null, product: c ? productOf(c.kind) : null };
    if (p.blind?.choice === INSUFFICIENT_EVIDENCE) {
      const cats = [...new Set((p.blind.missing_evidence ?? []).filter(isGap))];
      for (const category of cats) out.push({ ...base, source: 'insufficient_evidence', category, text: txt(p.blind.missing_evidence_text) });
    }
    const rt = p.reveal?.red_team;
    if (rt && (isGap(rt.resolving_evidence) || txt(rt.resolving_evidence_text))) {
      out.push({ ...base, source: 'red_team', category: isGap(rt.resolving_evidence) ? rt.resolving_evidence : 'other', text: txt(rt.resolving_evidence_text) });
    }
  }
  return out;
}

/** Insufficient-evidence answers on one case at or above which the case is flagged: a repeated inability to judge is a finding. */
export const REPEATED_INABILITY_MIN = 2;

export interface EvidenceGapCategoryRow {
  category: EvidenceGap;
  label: string;
  n_insufficient_evidence: number;
  n_red_team: number;
  total: number;
  n_cases: number;
  n_reviewers: number;
}
export interface EvidenceGapCaseRow {
  case_id: string;
  title: string | null;
  product: ReviewProduct | null;
  n_reviews: number;
  n_insufficient_evidence_answers: number;
  /** Share of reviews answering "insufficient evidence" (null with fewer than MIN_REVIEWS_TO_SUMMARISE reviews). */
  share_insufficient: number | null;
  repeated_inability: boolean;
  gaps: Partial<Record<EvidenceGap, number>>;
}
export interface EvidenceGapSummary {
  n_mentions: number;
  n_insufficient_evidence_answers: number;
  by_category: EvidenceGapCategoryRow[];
  by_case: EvidenceGapCaseRow[];
  by_product: { product: ReviewProduct; n_mentions: number; gaps: Partial<Record<EvidenceGap, number>> }[];
}

export function evidenceGapSummary(subs: readonly Submission[], cases: readonly ReviewCase[]): EvidenceGapSummary {
  const mentions = evidenceGapMentions(subs, cases);
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const by = groupByCase(subs);
  const cats = GAP_KEYS.map((category) => {
    const ms = mentions.filter((m) => m.category === category);
    return {
      category,
      label: EVIDENCE_GAP_LABEL[category],
      n_insufficient_evidence: ms.filter((m) => m.source === 'insufficient_evidence').length,
      n_red_team: ms.filter((m) => m.source === 'red_team').length,
      total: ms.length,
      n_cases: new Set(ms.map((m) => m.case_id)).size,
      n_reviewers: new Set(ms.map((m) => m.reviewer_id)).size,
    };
  })
    .filter((r) => r.total > 0)
    .sort((a, b) => b.total - a.total || GAP_KEYS.indexOf(a.category) - GAP_KEYS.indexOf(b.category));
  const caseRows: EvidenceGapCaseRow[] = sortedIds(by, cases)
    .map((id) => {
      const rs = by.get(id) ?? [];
      const c = caseById.get(id);
      const nIns = rs.filter((r) => r.payload.blind?.choice === INSUFFICIENT_EVIDENCE).length;
      const gaps: Partial<Record<EvidenceGap, number>> = {};
      for (const m of mentions) if (m.case_id === id) bump(gaps, m.category);
      return {
        case_id: id,
        title: c?.title ?? null,
        product: c ? productOf(c.kind) : null,
        n_reviews: rs.length,
        n_insufficient_evidence_answers: nIns,
        share_insufficient: rs.length >= MIN_REVIEWS_TO_SUMMARISE ? nIns / rs.length : null,
        repeated_inability: nIns >= REPEATED_INABILITY_MIN,
        gaps,
      };
    })
    .filter((r) => r.n_insufficient_evidence_answers > 0 || Object.keys(r.gaps).length > 0)
    .sort((a, b) => b.n_insufficient_evidence_answers - a.n_insufficient_evidence_answers || (a.case_id < b.case_id ? -1 : 1));
  const products: ReviewProduct[] = ['country', 'sector', 'partnership', 'compact'];
  const byProduct = products
    .map((product) => {
      const gaps: Partial<Record<EvidenceGap, number>> = {};
      const ms = mentions.filter((m) => m.product === product);
      for (const m of ms) bump(gaps, m.category);
      return { product, n_mentions: ms.length, gaps };
    })
    .filter((r) => r.n_mentions > 0);
  return {
    n_mentions: mentions.length,
    n_insufficient_evidence_answers: caseRows.reduce((n, r) => n + r.n_insufficient_evidence_answers, 0),
    by_category: cats,
    by_case: caseRows,
    by_product: byProduct,
  };
}

// -- reviewer states, product questions, notes, drivers

export interface ReviewerStateCounts {
  n_reviews: number;
  none_of_these: number;
  insufficient_evidence: number;
  outside_expertise: number;
  /** v1 "I don't know" answers. */
  dont_know: number;
}
export interface ReviewerStateSummary {
  overall: ReviewerStateCounts;
  by_case: (ReviewerStateCounts & { case_id: string })[];
}

/** Reviewer-state answers per case and overall: reported, never in an agreement denominator. */
export function reviewerStateSummary(subs: readonly Submission[], cases: readonly ReviewCase[]): ReviewerStateSummary {
  const by = groupByCase(subs);
  const count = (rs: Sub<'case_review'>[]): ReviewerStateCounts => ({
    n_reviews: rs.length,
    none_of_these: rs.filter((r) => r.payload.blind?.choice === NONE_OF_THESE).length,
    insufficient_evidence: rs.filter((r) => r.payload.blind?.choice === INSUFFICIENT_EVIDENCE).length,
    outside_expertise: rs.filter((r) => r.payload.blind?.choice === OUTSIDE_EXPERTISE).length,
    dont_know: rs.filter((r) => r.payload.blind?.choice === DONT_KNOW).length,
  });
  const ids = sortedIds(by, cases);
  return { overall: count(ids.flatMap((id) => by.get(id) ?? [])), by_case: ids.map((case_id) => ({ case_id, ...count(by.get(case_id) ?? []) })) };
}

export interface ProductQuestionTally {
  product: ReviewProduct;
  question_id: string;
  text: string;
  n: number;
  /** Answers by option value (every option listed, zero included). */
  counts: Record<string, number>;
  by_case: Record<string, Record<string, number>>;
}

/** Answers to the tailored product questions, per question and per case. */
export function productQuestionTallies(subs: readonly Submission[], cases: readonly ReviewCase[]): ProductQuestionTally[] {
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const reviews = latestCaseReviews(subs);
  const out: ProductQuestionTally[] = [];
  for (const product of Object.keys(PRODUCT_QUESTIONS) as ReviewProduct[]) {
    for (const q of PRODUCT_QUESTIONS[product]) {
      const counts: Record<string, number> = Object.fromEntries(q.options.map((o) => [o.value, 0]));
      const byCase: Record<string, Record<string, number>> = {};
      let n = 0;
      for (const r of reviews) {
        const c = caseById.get(r.payload.case_id);
        if (c && productOf(c.kind) !== product) continue;
        const v = r.payload.reveal?.product_answers?.[q.id];
        if (typeof v !== 'string' || !(v in counts)) continue;
        counts[v]++;
        n++;
        byCase[r.payload.case_id] ??= {};
        bump(byCase[r.payload.case_id], v);
      }
      out.push({ product, question_id: q.id, text: q.text, n, counts, by_case: byCase });
    }
  }
  return out;
}

export interface NoteSummary {
  n_notes: number;
  n_reviews_with_notes: number;
  by_conversion: Record<NoteConversion | 'unconverted', number>;
  by_case: { case_id: string; n_notes: number; by_conversion: Partial<Record<NoteConversion | 'unconverted', number>> }[];
}
const CONVERSION_KEYS = Object.keys(NOTE_CONVERSION_LABEL) as NoteConversion[];

/** Reviewer notes carried with case reviews, by what the reviewer converted them into. */
export function noteSummary(subs: readonly Submission[], cases: readonly ReviewCase[]): NoteSummary {
  const by = groupByCase(subs);
  const overall = { ...Object.fromEntries(CONVERSION_KEYS.map((k) => [k, 0])), unconverted: 0 } as Record<NoteConversion | 'unconverted', number>;
  let n = 0;
  let withNotes = 0;
  const rows: NoteSummary['by_case'] = [];
  for (const id of sortedIds(by, cases)) {
    const conv: Partial<Record<NoteConversion | 'unconverted', number>> = {};
    let nCase = 0;
    for (const r of by.get(id) ?? []) {
      const notes = Array.isArray(r.payload.notes) ? r.payload.notes.filter((x) => x && typeof x.text === 'string' && x.text.trim()) : [];
      if (notes.length) withNotes++;
      for (const note of notes) {
        const k = note.converted_to && CONVERSION_KEYS.includes(note.converted_to) ? note.converted_to : 'unconverted';
        bump(conv, k);
        overall[k]++;
        nCase++;
      }
    }
    n += nCase;
    if (nCase) rows.push({ case_id: id, n_notes: nCase, by_conversion: conv });
  }
  return { n_notes: n, n_reviews_with_notes: withNotes, by_conversion: overall, by_case: rows };
}

export interface DriverSummary {
  /** Blind answers that named a driver (v2). */
  n_with_driver: number;
  overall: Record<DriverFactor, number>;
  by_case: { case_id: string; counts: Partial<Record<DriverFactor, number>> }[];
  /** Drivers among reviews whose prior differed from the Explorer: what made experts see it differently. */
  when_prior_differs: Partial<Record<DriverFactor, number>>;
}
const DRIVER_KEYS = Object.keys(DRIVER_FACTOR_LABEL) as DriverFactor[];

export function driverSummary(subs: readonly Submission[], cases: readonly ReviewCase[]): DriverSummary {
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const by = groupByCase(subs);
  const overall = Object.fromEntries(DRIVER_KEYS.map((k) => [k, 0])) as Record<DriverFactor, number>;
  const differs: Partial<Record<DriverFactor, number>> = {};
  let n = 0;
  const rows: DriverSummary['by_case'] = [];
  for (const id of sortedIds(by, cases)) {
    const counts: Partial<Record<DriverFactor, number>> = {};
    for (const r of by.get(id) ?? []) {
      const d = r.payload.blind?.driver;
      if (!d || !DRIVER_KEYS.includes(d)) continue;
      n++;
      overall[d]++;
      bump(counts, d);
      if (priorOf(r.payload, caseById.get(id)) === 'different') bump(differs, d);
    }
    if (Object.keys(counts).length) rows.push({ case_id: id, counts });
  }
  return { n_with_driver: n, overall, by_case: rows, when_prior_differs: differs };
}

export interface V2Summaries {
  verdict_codes: VerdictCodeSummary;
  prior_persuasion: PriorPersuasionSummary;
  evidence_gaps: EvidenceGapSummary;
  reviewer_states: ReviewerStateSummary;
  product_questions: ProductQuestionTally[];
  notes: NoteSummary;
  drivers: DriverSummary;
}

export function v2Summaries(subs: readonly Submission[], cases: readonly ReviewCase[]): V2Summaries {
  return {
    verdict_codes: verdictCodeSummary(subs, cases),
    prior_persuasion: priorPersuasion(subs, cases),
    evidence_gaps: evidenceGapSummary(subs, cases),
    reviewer_states: reviewerStateSummary(subs, cases),
    product_questions: productQuestionTallies(subs, cases),
    notes: noteSummary(subs, cases),
    drivers: driverSummary(subs, cases),
  };
}

// -- the reviewer's completion summary

export interface ReviewerCompletionSummary {
  n_cases_reviewed: number;
  /** The Explorer reached the reviewer's own initial assessment. */
  n_matched_initial: number;
  /** The reviewer's view changed after the evidence ("persuaded", or persuasion changed / somewhat; v1: verdict 2). */
  n_changed_view: number;
  /** A potential data issue: an underlying fact judged wrong, a note converted to a data issue, or a data report filed from the case. */
  n_raised_data_issue: number;
  /** The blind answer was "insufficient evidence to judge". */
  n_insufficient_evidence: number;
  n_outside_expertise: number;
  /** Data and break-the-model reports, whether or not filed from a case. */
  n_data_reports: number;
  case_ids: { matched: string[]; changed_view: string[]; data_issue: string[]; insufficient_evidence: string[] };
}

const CASE_ROUTE_RE = /\/review\/case\/([^/?#]+)/;
const caseOfReport = (s: Submission): string | null => {
  const pc = s.page_context;
  for (const x of [pc?.route, pc?.url]) {
    const m = typeof x === 'string' ? CASE_ROUTE_RE.exec(x) : null;
    // the route pattern (/review/case/:caseId) names no case; the URL does
    if (m && !m[1].startsWith(':')) {
      try {
        return decodeURIComponent(m[1]);
      } catch {
        return m[1];
      }
    }
  }
  return null;
};

/** What the completion screen shows: from the reviewer's own submissions (the latest review per case). */
export function reviewerSummary(subs: readonly Submission[], cases: readonly ReviewCase[]): ReviewerCompletionSummary {
  const caseById = new Map(cases.map((c) => [c.case_id, c]));
  const reviews = latestCaseReviews(subs);
  const all = dedupeSubmissions(subs);
  const reports = all.filter((s) => (s.kind === 'data_issue' || s.kind === 'break_model') && !!s.payload);
  const reportedCases = new Set(reports.map(caseOfReport).filter((x): x is string => !!x));
  const ids = { matched: new Set<string>(), changed_view: new Set<string>(), data_issue: new Set<string>(), insufficient_evidence: new Set<string>() };
  let outside = 0;
  for (const r of reviews) {
    const p = r.payload;
    const id = p.case_id;
    const c = caseById.get(id) ?? null;
    if (priorOf(p, c) === 'same') ids.matched.add(id);
    const code = p.reveal?.verdict_code;
    const changed = code ? code === 'persuaded' || p.reveal.persuasion === 'changed' || p.reveal.persuasion === 'somewhat' : p.reveal?.verdict === 2;
    if (changed) ids.changed_view.add(id);
    const dataNote = Array.isArray(p.notes) && p.notes.some((n) => n?.converted_to === 'data_issue' && typeof n.text === 'string' && n.text.trim());
    const dataVerdict = code ? code === 'wrong_fact' : p.reveal?.verdict === 4;
    if (dataVerdict || p.reveal?.main_issue?.type === 'data' || dataNote || reportedCases.has(id)) ids.data_issue.add(id);
    if (p.blind?.choice === INSUFFICIENT_EVIDENCE) ids.insufficient_evidence.add(id);
    if (isOutsideAnswer(p)) outside++;
  }
  const list = (x: Set<string>) => [...x].sort();
  return {
    n_cases_reviewed: reviews.length,
    n_matched_initial: ids.matched.size,
    n_changed_view: ids.changed_view.size,
    n_raised_data_issue: ids.data_issue.size,
    n_insufficient_evidence: ids.insufficient_evidence.size,
    n_outside_expertise: outside,
    n_data_reports: reports.length,
    case_ids: { matched: list(ids.matched), changed_view: list(ids.changed_view), data_issue: list(ids.data_issue), insufficient_evidence: list(ids.insufficient_evidence) },
  };
}

/** The v2 blind answer of a payload, typed (own_recommendation is the v2 extension; flow.ts BlindAnswerV2). */
export const blindV2 = (p: CaseReviewPayload): BlindAnswerV2 => p.blind as BlindAnswerV2;

// ---- rapid fire ---------------------------------------------------------------------------------------------
// The rapid-fire round (rapidFireFlow.ts): short statements the Explorer's results support, rated -2..2 (agreement
// with the Explorer positive) or skipped. Only the latest round per reviewer counts (a reviewer who does the round
// twice counts once). A skip is not an opinion: it is kept out of every share and mean and reported as the skip
// rate. Agreement is with the statement, which the build checked is what the Explorer says: disagreement is a lead
// to investigate, not a vote. The acquiescence check compares the mean on statements that call for action with the
// mean on statements that call for restraint: agreeing strongly with both can be a habit of agreeing rather than
// agreement with the Explorer.

/** Ratings a statement needs before it can be flagged contested or polarised. */
export const RAPID_FIRE_MIN_N = 3;
/** Contested: at least this share of ratings disagree (strongly or not). */
export const RAPID_FIRE_CONTESTED_SHARE = 0.4;
/** Polarised: at least this share of ratings at each end (disagree side and agree side). */
export const RAPID_FIRE_POLARISED_SHARE = 0.25;

export type RapidFireCounts = Record<RapidFireAnswer, number>;
const emptyRapidCounts = (): RapidFireCounts => ({ strongly_disagree: 0, disagree: 0, neutral: 0, agree: 0, strongly_agree: 0, skip: 0 });

/** A rapid-fire statement's expertise match for a reviewer: 'no_subject' when the statement names no sector or country. */
export type RapidFireMatch = ExpertiseMatch | 'no_subject';

/** The subject tags of a statement, read from its assertion key (iso3 / country, tech / sector, stage, pair). */
export function rapidFireStatementTags(st: Pick<RapidFireStatement, 'assertion'> | null | undefined): { sectors: string[]; countries: string[]; stage: string | null } {
  const k = (st?.assertion?.key ?? {}) as Record<string, unknown>;
  const sectors: string[] = [];
  for (const raw of [k.tech, k.sector]) {
    const t = normaliseSectorTag(raw);
    if (t && !sectors.includes(t)) sectors.push(t);
  }
  const countries: string[] = [];
  for (const raw of [k.iso3, k.country, ...(typeof k.pair === 'string' ? k.pair.split(/[^A-Za-z]+/) : [])]) {
    const c = normaliseCountryTag(raw);
    if (c && !countries.includes(c)) countries.push(c);
  }
  return { sectors, countries, stage: normaliseStageTag(k.stage) };
}

/** How a reviewer's stated expertise (the stamp the submission carries) matches a statement's subject. */
export function rapidFireExpertiseMatch(reviewer: Pick<Submission['reviewer'], 'expertise'> | null | undefined, st: Pick<RapidFireStatement, 'assertion'> | null | undefined): RapidFireMatch {
  const t = rapidFireStatementTags(st);
  if (!t.sectors.length && !t.countries.length) return 'no_subject';
  const e = reviewer?.expertise;
  if (!e) return 'outside';
  return profileMatchesCase(
    { sectors: e.sectors ?? [], countries: e.countries ?? [], stages: e.stages ?? [], methods: e.methods ?? [], confidence: e.confidence ?? {} },
    { sector_groups: t.sectors, country_groups: t.countries, stage: t.stage, key: {} },
    DEFAULT_MIN_CONFIDENCE,
  );
}

const isRapidPayload = (p: unknown): p is RapidFirePayload => !!p && typeof p === 'object' && Array.isArray((p as RapidFirePayload).entries);
const isRapidAnswer = (a: unknown): a is RapidFireAnswer => a === RAPID_FIRE_SKIP || (typeof a === 'string' && a in RAPID_FIRE_RATING_SCORE);

/** Rapid-fire rounds, the latest per reviewer (by submission time); a payload without entries is left out. */
export function latestRapidFireRounds(subs: readonly Submission[]): Sub<'rapid_fire'>[] {
  const by = new Map<string, Sub<'rapid_fire'>>();
  for (const s of ofKind(dedupeSubmissions(subs), 'rapid_fire')) {
    if (!s.reviewer || !isRapidPayload(s.payload)) continue;
    const prev = by.get(s.reviewer.reviewer_id);
    if (!prev || when(s) >= when(prev)) by.set(s.reviewer.reviewer_id, s);
  }
  return [...by.values()].sort((a, b) => (a.reviewer.reviewer_id < b.reviewer.reviewer_id ? -1 : 1));
}

/** Ratings (no skips) summarised: n, mean -2..2, the shares agreeing / neutral / disagreeing, the skip rate. */
export interface RapidFireStats {
  n: number;
  n_skip: number;
  mean: number | null;
  share_agree: number | null;
  share_neutral: number | null;
  share_disagree: number | null;
  /** skips / (ratings + skips) */
  skip_rate: number | null;
}

export function rapidFireStats(c: RapidFireCounts): RapidFireStats {
  const n = c.strongly_disagree + c.disagree + c.neutral + c.agree + c.strongly_agree;
  const sum = -2 * c.strongly_disagree - c.disagree + c.agree + 2 * c.strongly_agree;
  const shown = n + c.skip;
  return {
    n,
    n_skip: c.skip,
    mean: n ? sum / n : null,
    share_agree: n ? (c.agree + c.strongly_agree) / n : null,
    share_neutral: n ? c.neutral / n : null,
    share_disagree: n ? (c.disagree + c.strongly_disagree) / n : null,
    skip_rate: shown ? c.skip / shown : null,
  };
}

export interface RapidFireStatementRow extends RapidFireStats {
  statement_id: string;
  /** The statement as built (null when the loaded statement set does not have it). */
  text: string | null;
  product: RapidFireProduct | null;
  polarity: RapidFirePolarity | null;
  subject_label: string | null;
  counts: RapidFireCounts;
  /** At least RAPID_FIRE_MIN_N ratings and at least 40% disagree. */
  contested: boolean;
  /** At least RAPID_FIRE_MIN_N ratings and at least 25% at each end. */
  polarised: boolean;
  n_comments: number;
  /** Answers given to a different version of the statement (its sha256 differs from the loaded set's). */
  n_other_version: number;
  /** Ratings by reviewers whose expertise matches the statement's subject ('in'), and their mean. */
  n_expert: number;
  mean_expert: number | null;
}

export interface RapidFireGroupRow extends RapidFireStats {
  group: string;
  n_statements: number;
}

export interface RapidFireSummary {
  /** Latest round per reviewer. */
  n_rounds: number;
  /** Every round loaded, earlier ones included (only the latest per reviewer is summarised). */
  n_rounds_all: number;
  n_completed: number;
  n_ratings: number;
  n_skips: number;
  /** Most contested first: share disagreeing, then ratings, then id. */
  statements: RapidFireStatementRow[];
  by_product: RapidFireGroupRow[];
  /** Mean on action vs restraint statements; `gap` = action minus restraint. */
  acquiescence: { action: RapidFireStats; restraint: RapidFireStats; gap: number | null };
  /** By whether the reviewer's expertise matches the statement's subject: in / adjacent / outside / no_subject. */
  by_expertise: RapidFireGroupRow[];
  /** Rounds started with assigned cases still open ('before_cases') or with none open ('after_cases'). */
  by_timing: RapidFireGroupRow[];
  /** Statement sets the rounds were made against: more than one means the rounds mix versions of the statements. */
  set_sha256s: string[];
}

const RAPID_GROUP_ORDER = ['country', 'sector', 'partnership', 'compact', 'framework', 'in', 'adjacent', 'outside', 'no_subject', 'before_cases', 'after_cases', 'unknown'];
type RapidGroups = Map<string, { c: RapidFireCounts; ids: Set<string> }>;
const groupRows = (m: RapidGroups): RapidFireGroupRow[] =>
  [...m.entries()]
    .sort((a, b) => {
      const ia = RAPID_GROUP_ORDER.indexOf(a[0]);
      const ib = RAPID_GROUP_ORDER.indexOf(b[0]);
      return (ia < 0 ? 99 : ia) - (ib < 0 ? 99 : ib) || (a[0] < b[0] ? -1 : 1);
    })
    .map(([group, v]) => ({ group, n_statements: v.ids.size, ...rapidFireStats(v.c) }));

/** The admin's rapid-fire summary. The statements give the text, product and polarity of each id. */
export function rapidFireSummary(subs: readonly Submission[], statements: readonly RapidFireStatement[] = []): RapidFireSummary {
  const all = ofKind(dedupeSubmissions(subs), 'rapid_fire');
  const rounds = latestRapidFireRounds(subs);
  const byId = new Map(statements.map((s) => [s.id, s]));
  const rows = new Map<string, { c: RapidFireCounts; comments: number; other: number; expert: RapidFireCounts }>();
  const product: RapidGroups = new Map();
  const action = emptyRapidCounts();
  const restraint = emptyRapidCounts();
  const expertise: RapidGroups = new Map();
  const timing: RapidGroups = new Map();
  const bump = (m: RapidGroups, k: string, id: string, a: RapidFireAnswer) => {
    const v = m.get(k) ?? { c: emptyRapidCounts(), ids: new Set<string>() };
    v.c[a] += 1;
    v.ids.add(id);
    m.set(k, v);
  };
  let ratings = 0;
  let skips = 0;
  for (const r of rounds) {
    const p = r.payload;
    const t = typeof p.open_cases_at_start === 'number' ? (p.open_cases_at_start > 0 ? 'before_cases' : 'after_cases') : 'unknown';
    const seen = new Set<string>();
    for (const e of p.entries) {
      if (!e || typeof e.statement_id !== 'string' || seen.has(e.statement_id) || !isRapidAnswer(e.answer)) continue;
      const a = e.answer;
      seen.add(e.statement_id);
      const st = byId.get(e.statement_id) ?? null;
      const row = rows.get(e.statement_id) ?? { c: emptyRapidCounts(), comments: 0, other: 0, expert: emptyRapidCounts() };
      row.c[a] += 1;
      if (typeof e.comment === 'string' && e.comment.trim()) row.comments += 1;
      if (st && e.statement_sha256 !== st.statement_sha256) row.other += 1;
      const match = rapidFireExpertiseMatch(r.reviewer, st);
      if (match === 'in') row.expert[a] += 1;
      rows.set(e.statement_id, row);
      if (a === RAPID_FIRE_SKIP) skips += 1;
      else ratings += 1;
      bump(product, st?.product ?? 'unknown', e.statement_id, a);
      if (st?.polarity === 'action') action[a] += 1;
      else if (st?.polarity === 'restraint') restraint[a] += 1;
      bump(expertise, st ? match : 'unknown', e.statement_id, a);
      bump(timing, t, e.statement_id, a);
    }
  }
  const out: RapidFireStatementRow[] = [...rows.entries()].map(([id, v]) => {
    const st = byId.get(id) ?? null;
    const s = rapidFireStats(v.c);
    const enough = s.n >= RAPID_FIRE_MIN_N;
    const low = s.n ? (v.c.disagree + v.c.strongly_disagree) / s.n : 0;
    const high = s.n ? (v.c.agree + v.c.strongly_agree) / s.n : 0;
    const ex = rapidFireStats(v.expert);
    return {
      statement_id: id,
      text: st?.text ?? null,
      product: st?.product ?? null,
      polarity: st?.polarity ?? null,
      subject_label: st?.subject_label ?? null,
      counts: v.c,
      ...s,
      contested: enough && low >= RAPID_FIRE_CONTESTED_SHARE,
      polarised: enough && low >= RAPID_FIRE_POLARISED_SHARE && high >= RAPID_FIRE_POLARISED_SHARE,
      n_comments: v.comments,
      n_other_version: v.other,
      n_expert: ex.n,
      mean_expert: ex.mean,
    };
  });
  out.sort((a, b) => (b.share_disagree ?? -1) - (a.share_disagree ?? -1) || b.n - a.n || (a.statement_id < b.statement_id ? -1 : 1));
  const act = rapidFireStats(action);
  const res = rapidFireStats(restraint);
  return {
    n_rounds: rounds.length,
    n_rounds_all: all.length,
    n_completed: rounds.filter((r) => r.payload.completed === true).length,
    n_ratings: ratings,
    n_skips: skips,
    statements: out,
    by_product: groupRows(product),
    acquiescence: { action: act, restraint: res, gap: act.mean !== null && res.mean !== null ? act.mean - res.mean : null },
    by_expertise: groupRows(expertise),
    by_timing: groupRows(timing),
    set_sha256s: [...new Set(rounds.map((r) => r.payload.set_sha256).filter((x): x is string => typeof x === 'string' && !!x))].sort(),
  };
}

/** What the reviewer's own completion screen says about rapid fire: statements rated and skipped in the latest round. */
export function reviewerRapidFireCounts(subs: readonly Submission[]): { n_rated: number; n_skipped: number; completed: boolean } | null {
  const rounds = latestRapidFireRounds(subs);
  if (!rounds.length) return null;
  const last = rounds.reduce((a, b) => (when(b) >= when(a) ? b : a));
  const entries = last.payload.entries.filter((e) => !!e && isRapidAnswer(e.answer));
  return { n_rated: entries.filter((e) => e.answer !== RAPID_FIRE_SKIP).length, n_skipped: entries.filter((e) => e.answer === RAPID_FIRE_SKIP).length, completed: last.payload.completed === true };
}
