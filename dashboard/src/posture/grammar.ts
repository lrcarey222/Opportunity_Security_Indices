// The posture visual grammar, one for the whole site (spec XX; design 5b): the same colour and words for a
// choice on the Country, Sector and AIB views.
//
// - One colour per choice, NEIS tokens only, grouped by fence (the user's Yards & Fences framing,
//   2026-10-30; VERB_COLOR, FENCE_OF_VERB): High fence Secure (signal orange); Medium fence Preserve (brand
//   blue), Catch Up (the lightest step of the NEIS sequential ramp), Partner (teal), and at Deployment & Use the
//   Deploy priority High (brand green) and Medium (stage-mid olive); Low fence Watch and a Low Deploy priority
//   (ink-600). Supply-chain nodes: High = Secure, Medium = Preserve / Catch Up / Partner, Low = Watch;
//   Deployment & Use nodes: Medium = a high or medium deployment priority, Low = a low deployment priority (no deployment node is Secure). A
//   node that is not assessed has no colour: it is drawn empty and hatched (design D1).
// - The Country Strategy Map is colour alone (user, 2026-10-30: "make it all color-coded, rather than the
//   arrows"): no letters, arrows, dots or border codes in a cell. Every cell's accessible name and its
//   tooltip say the choice, its fence, the policy alignment and the evidence in words; the table twin and the
//   drawer name the choice with its fence (VERB_LONG, "Partner · Medium fence").
// - Need, Prize and Position are evidence dimensions in neutral ink: no colour of their own.
//
// The choice colours, checked with the dataviz validator on the dark card #1f2937 (2026-10-30):
// - Catch Up: the approved #5cbfe8 (NEIS seq-5) cannot be told from Partner #55c4c5 (CVD dE 5.3 deutan,
//   normal vision 5.8: FAIL), so Catch Up takes seq-7 #b4e7fe: against Partner CVD dE 12.9 (protan), normal
//   15.4, and the four Medium-fence colours pass all pairs (CVD and normal floor).
// - The five producing-stage choices "#f58229,#1889b0,#b4e7fe,#55c4c5,#4b5563" pass all-pairs CVD (worst
//   12.9) and the normal-vision floor (15.4): the scatters and the five producing columns of the map.
// - Secure orange and the Deploy greens collide under deuteranopia (brand green dE 1.9): they never share a context
//   (the Deploy priority only at Deployment & Use, where nothing is Secure; the scatters plot no Deploy priority).
//   The two Deploy greens (#a3b63b High, #8b9d17 Medium) differ mainly in lightness: not yet run through the
//   validator (schema 3, 2026-12-11) and to be confirmed by NEIS.
// - Watch #4b5563 is 1.94:1 on the card (below 3:1): it carries a paper-mute outline (VERB_OUTLINE) and the
//   table twin; the lightness-band and chroma checks fail for the pale Catch Up and the grey Watch by design
//   (the user's tokens).

import type {
  AibGap, Alignment, AlignmentConfidence, AssessedPosture, CompeteMode, DeployCase, DeployCaseId, DeployMode, Evidence, Momentum, Pathway, PostureCell, PostureCode, PostureWord,
  SecurityRationale, Verb,
} from './contract.ts';

// The stage shorts (Ext, Ref, Com, Asm, Dep, Rec) and the display names live in src/lib/stages.ts, so every
// module uses one map; re-exported here for the posture views.
export { STAGE_DISPLAY, STAGE_SHORT, stageDisplay, stageShort } from '../lib/stages.ts';
import { DEPLOYMENT_STAGE } from '../lib/stages.ts';
// The user-facing words (choice names and actions, fence names, alignment and Secure-rationale labels) come from
// the shared vocabulary (content/vocabulary.ts, the NEIS copy refresh of 2026-10-30), so every page says them alike.
import { ALIGNMENT_DEPLOYMENT_GAP, ALIGNMENT_EXAMPLE, ALIGNMENT_NAME, CHOICE_ACTION, CHOICE_NAME, FENCE_NAME, RATIONALE_NAME } from '../content/vocabulary.ts';

// ---- the three families -----------------------------------------------------------------------------

/** The family colours where the Secure / Compete / Deploy families are still drawn (NEIS orange, blue, green). */
export const POSTURE_COLOR: Record<AssessedPosture, string> = { S: '#f58229', C: '#1889b0', D: '#a3b63b' };
export const POSTURE_LABEL: Record<PostureCode, string> = { S: 'Secure', C: 'Compete', D: 'Deploy', N: 'Not assessed' };
export const POSTURE_ORDER: AssessedPosture[] = ['S', 'C', 'D'];
export const POSTURE_FROM_WORD: Record<PostureWord, PostureCode> = { secure: 'S', compete: 'C', deploy: 'D', not_assessed: 'N' };
export const isAssessed = (p: PostureCode): p is AssessedPosture => p !== 'N';

/** The fill of a node that is not assessed: empty, hatched (never a family colour). */
export const NOT_ASSESSED_HATCH = 'repeating-linear-gradient(135deg, rgb(255 255 255 / 0.16) 0 2px, transparent 2px 6px)';
export const NOT_ASSESSED_BORDER = '1px dashed rgb(255 255 255 / 0.3)';

// ---- the six verbs ------------------------------------------------------------------------------------

/** The verbs in the order of the counts line and the Choices section (the Deploy priority at Deployment & Use). */
export const VERB_ORDER: Verb[] = ['secure', 'preserve', 'catch_up', 'partner', 'deploy_high', 'deploy_medium', 'deploy_low', 'watch'];
export const VERB_LABEL: Record<Verb, string> = CHOICE_NAME;
/** The family each verb belongs to (its background). */
export const VERB_FAMILY: Record<Verb, AssessedPosture> = {
  secure: 'S', preserve: 'C', catch_up: 'C', partner: 'C', deploy_high: 'D', deploy_medium: 'D', deploy_low: 'D', watch: 'D',
};
/**
 * A choice with its fence, the words of every label that names a node's choice (the drawer, the tables, the
 * tooltips): "Secure · High fence", "Partner · Medium fence", "Watch · Low fence". The fence of a choice is the
 * same at every stage (nodeFence), so a producing-stage Watch is never "Deploy · Watch": the R families
 * (Secure / Compete / Deploy) stay in POSTURE_LABEL and the CSV's posture column only.
 */
export const VERB_LONG: Record<Verb, string> = {
  secure: 'Secure · High fence',
  preserve: 'Preserve · Medium fence',
  catch_up: 'Catch Up · Medium fence',
  partner: 'Partner · Medium fence',
  deploy_high: 'High deployment priority · Medium fence',
  deploy_medium: 'Medium deployment priority · Medium fence',
  deploy_low: 'Low deployment priority · Low fence',
  watch: 'Watch · Low fence',
};
/** Each choice as an action: the Choices section's subtitles (spec XIV), the counts lines (vocabulary CHOICE_ACTION). */
export const VERB_SUBTITLE: Record<Verb, string> = CHOICE_ACTION;

export const MODE_LABEL: Record<CompeteMode, string> = { preserve: 'Preserve', catch_up: 'Catch Up', partner: 'Partner' };
export const DEPLOY_MODE_LABEL: Record<DeployMode, string> = { deploy_high: 'High', deploy_medium: 'Medium', deploy_low: 'Low', watch: 'Watch' };
/** The Deploy priority's lenses in words: "Strong on energy security and climate additionality; demand growth not
 *  assessed" (R deploy_priority.R dp_reason). Null without lenses. */
export function deployLensWords(l: { security: 'strong' | 'weak' | null; demand: 'strong' | 'weak' | null; climate: 'strong' | 'weak' | null } | null | undefined): string | null {
  if (!l) return null;
  const names = { security: 'energy security', demand: 'demand growth', climate: 'climate additionality' } as const;
  const keys = ['security', 'demand', 'climate'] as const;
  const strong = keys.filter((k) => l[k] === 'strong').map((k) => names[k]);
  const na = keys.filter((k) => l[k] === null).map((k) => names[k]);
  const join = (xs: string[]) => (xs.length <= 1 ? xs.join('') : `${xs.slice(0, -1).join(', ')} and ${xs[xs.length - 1]}`);
  let out = strong.length ? `Strong on ${join(strong)}` : 'No strong case';
  if (na.length) out += `; ${join(na)} not assessed`;
  return out;
}
/**
 * Why more deployment is needed, in words (R decision_engine.R SP_DEPLOY_CASE_LABEL): a sub-label of Accelerate
 * and Watch, never a seventh choice. Climate reads the country's own targets and a climate-aligned pathway; grid
 * integration is a wind and solar share that storage, grids and flexible gas must firm.
 */
export const DEPLOY_CASE_LABEL: Record<DeployCaseId, string> = {
  security: 'energy security',
  climate: 'climate',
  demand: 'demand growth',
  integration: 'grid integration',
};
/**
 * The deployment case colours on the Strategy Map (a strip along the bottom of a Deployment & Use cell). Validated
 * as a categorical set on the dark card (#1f2937; dataviz validate_palette, 2026-11-19: lightness band, chroma,
 * CVD and normal-vision separation, contrast all pass) and kept clear of the six choice colours.
 */
export const DEPLOY_CASE_COLOR: Record<DeployCaseId, string> = {
  security: '#e05252',
  climate: '#7c6cf0',
  demand: '#b98a12',
  integration: '#d04f9a',
};
/** What each case means, for the legend. */
export const DEPLOY_CASE_DEFINITION: Record<DeployCaseId, string> = {
  security: 'more of it would cut imported fuel from risky suppliers, electricity imports or a thin firm-capacity margin',
  climate: 'national climate targets, or a climate-aligned pathway, call for more of it',
  demand: 'electricity, car or fuel demand is growing, or many people still lack electricity',
  integration: 'a high wind and solar share that storage, grids and flexible gas must firm',
};
/** The cases of a deployment case code, stronger first; [] for none or no case. */
export const deployCaseParts = (c: DeployCase | null | undefined): DeployCaseId[] =>
  !c || c === 'none' ? [] : (c.split('+') as DeployCaseId[]).filter((k) => k in DEPLOY_CASE_COLOR);
/** A deployment case code in words ("energy security and demand growth"); null for none or no case. */
export const deployCaseWords = (c: DeployCase | null | undefined): string | null =>
  !c || c === 'none' ? null : c.split('+').map((k) => DEPLOY_CASE_LABEL[k as DeployCaseId] ?? k).join(' and ');

/** The verb of a node (null: not assessed). */
export function verbOf(c: Pick<PostureCell, 'posture' | 'mode' | 'deployMode'>): Verb | null {
  if (c.posture === 'S') return 'secure';
  if (c.posture === 'C') return c.mode;
  if (c.posture === 'D') return c.deployMode;
  return null;
}

/** "Preserve · Medium fence", "Watch · Low fence", "Secure · High fence", "Not assessed" (a Compete or Deploy node without its mode: the family alone). */
export function choiceWord(c: Pick<PostureCell, 'posture' | 'mode' | 'deployMode'>): string {
  const v = verbOf(c);
  return v ? VERB_LONG[v] : POSTURE_LABEL[c.posture];
}

// ---- the choice colours and the fences (2026-10-30) ------------------------------------------------------

/** The one colour of each choice (NEIS tokens; the header says how they were checked). */
export const VERB_COLOR: Record<Verb, string> = {
  secure: '#f58229',
  preserve: '#1889b0',
  catch_up: '#b4e7fe',
  partner: '#55c4c5',
  deploy_high: '#a3b63b',
  deploy_medium: '#8b9d17',
  deploy_low: '#4b5563',
  watch: '#4b5563',
};
/** The outline of a choice's mark on the dark card: the card colour as a ring between marks, except Watch,
 *  whose ink-600 fill is 1.94:1 on the card and so takes a paper-mute hairline to read as a mark. */
export const VERB_OUTLINE: Record<Verb, string> = {
  secure: '#1f2937', preserve: '#1f2937', catch_up: '#1f2937', partner: '#1f2937', deploy_high: '#1f2937', deploy_medium: '#1f2937',
  deploy_low: '#9ca3af', watch: '#9ca3af',
};

export type Fence = 'high' | 'medium' | 'low';
export const FENCE_ORDER: Fence[] = ['high', 'medium', 'low'];
export const FENCE_LABEL: Record<Fence, 'High fence' | 'Medium fence' | 'Low fence'> = FENCE_NAME;
/** The fence of each choice: Secure high; Preserve, Catch Up, Partner and a High or Medium Deploy priority medium; Watch and a
 *  Low Deploy priority low. */
export const FENCE_OF_VERB: Record<Verb, Fence> = {
  secure: 'high', preserve: 'medium', catch_up: 'medium', partner: 'medium', deploy_high: 'medium', deploy_medium: 'medium', deploy_low: 'low', watch: 'low',
};
/** The choices of each fence, in VERB_ORDER. */
export const FENCE_VERBS: Record<Fence, Verb[]> = {
  high: VERB_ORDER.filter((v) => FENCE_OF_VERB[v] === 'high'),
  medium: VERB_ORDER.filter((v) => FENCE_OF_VERB[v] === 'medium'),
  low: VERB_ORDER.filter((v) => FENCE_OF_VERB[v] === 'low'),
};
/**
 * The fence of one node from its choice and stage (null: not assessed). Supply-chain (producing-stage)
 * nodes: Secure high, Preserve / Catch Up / Partner medium, Watch low. Deployment & Use nodes: a High or Medium
 * Deploy priority medium, a Low one low (the engine writes no Secure there; were it to, Secure stays the high fence).
 */
export function nodeFence(verb: Verb | null, stage: string): Fence | null {
  if (!verb) return null;
  if (stage === DEPLOYMENT_STAGE) return verb === 'watch' || verb === 'deploy_low' ? 'low' : verb === 'secure' ? 'high' : 'medium';
  return FENCE_OF_VERB[verb];
}
/** "Partner · Medium fence", "Secure · High fence", "Not assessed". */
export function fenceChoiceWord(c: Pick<PostureCell, 'posture' | 'mode' | 'deployMode' | 'stage'>): string {
  const v = verbOf(c);
  const f = nodeFence(v, c.stage);
  return v && f ? `${VERB_LABEL[v]} · ${FENCE_LABEL[f]}` : POSTURE_LABEL[c.posture];
}
/** The fill of a node: its choice colour, or the not-assessed hatch (a Compete or Deploy node without its mode: its family colour). */
export function nodeFill(c: Pick<PostureCell, 'posture' | 'mode' | 'deployMode'>): string {
  const v = verbOf(c);
  if (v) return VERB_COLOR[v];
  return c.posture === 'N' ? NOT_ASSESSED_HATCH : POSTURE_COLOR[c.posture];
}

// ---- Secure rationales ---------------------------------------------------------------------------------

/** Why a node is Secure, in plain words: "Control-system risk", "Chokepoint risk", "System resilience" (vocabulary RATIONALE_NAME). */
export const RATIONALE_LABEL: Record<SecurityRationale, string> = RATIONALE_NAME;
/** The short words of the strategy sentence and the decision trace: the plain rationale names in lower case ("control-system risk", "chokepoint risk", "system resilience"). */
export const RATIONALE_SHORT: Record<SecurityRationale, string> = {
  operational_control: RATIONALE_NAME.operational_control.toLowerCase(),
  coercive_chokepoint: RATIONALE_NAME.coercive_chokepoint.toLowerCase(),
  systemic_resilience: RATIONALE_NAME.systemic_resilience.toLowerCase(),
};
export const RATIONALE_ORDER: SecurityRationale[] = ['operational_control', 'coercive_chokepoint', 'systemic_resilience'];
export const RATIONALE_WORDS: Record<SecurityRationale, string> = {
  operational_control: 'a foreign actor could command, update or disable it, or it serves national-security end uses',
  coercive_chokepoint: 'a potentially coercive supplier could withhold it, substitution is hard and trusted supply too slow to restore',
  systemic_resilience: 'it carries an essential function, the country depends on imports, supply takes years to rebuild and trusted partners cannot replace it',
};

/** The reason tags of the Need ranking (spec XII A). */
export type NeedTag = 'CHOKEPOINT' | 'SYSTEMIC RESILIENCE' | 'CONTROL LAYER' | 'HIGH DEPENDENCE';
export const RATIONALE_TAG: Record<SecurityRationale, NeedTag> = {
  operational_control: 'CONTROL LAYER',
  coercive_chokepoint: 'CHOKEPOINT',
  systemic_resilience: 'SYSTEMIC RESILIENCE',
};

// ---- policy alignment ---------------------------------------------------------------------------------

/** The five classes the Policy Alignment section shows (plus no data): a deployment gap is shown as under-prioritized. */
export type AlignmentClass = 'aligned' | 'under_prioritized' | 'over_prioritized' | 'misaligned' | 'mixed' | 'insufficient_data';
export const ALIGNMENT_CLASS_ORDER: AlignmentClass[] = ['aligned', 'under_prioritized', 'over_prioritized', 'misaligned', 'mixed'];
export const alignmentClass = (a: Alignment): AlignmentClass => (a === 'deployment_gap' ? 'under_prioritized' : a);

/** The classes in plain words (vocabulary ALIGNMENT_NAME): Broadly aligned, Needs more attention, Too much intervention, Wrong tool for the problem, Mixed signals, Not enough policy evidence. */
export const ALIGNMENT_CLASS_LABEL: Record<AlignmentClass, string> = ALIGNMENT_NAME;
/** The words of one alignment value: a deployment gap is "Needs more attention: deployment policy lags". */
export const ALIGNMENT_LABEL: Record<Alignment, string> = {
  ...ALIGNMENT_CLASS_LABEL,
  deployment_gap: ALIGNMENT_DEPLOYMENT_GAP,
};
/** A vocabulary sentence as a clause: no final full stop (the drawer adds its own). */
const clause = (s: string): string => s.replace(/\.$/, '');
/** What each alignment means, for the drawer and the Policy Alignment section (spec X; the guide's examples, vocabulary ALIGNMENT_EXAMPLE). */
export const ALIGNMENT_WORDS: Record<Alignment, string> = {
  aligned: 'observed policy matches the recommended choice',
  under_prioritized: 'the recommended choice calls for more policy attention than this step receives',
  over_prioritized: clause(ALIGNMENT_EXAMPLE.watchHeavyProtection),
  misaligned: clause(ALIGNMENT_EXAMPLE.partnerLocalization),
  deployment_gap: clause(ALIGNMENT_EXAMPLE.accelerateWeakPolicy),
  mixed: 'the policy signals disagree',
  insufficient_data: 'too few policy records to judge',
};
/** A border style per class (never colour alone; the tooltip and drawer say it in words). */
export const ALIGNMENT_BORDER: Record<AlignmentClass, string> = {
  aligned: '1px solid rgb(255 255 255 / 0.18)',
  under_prioritized: '2px dashed #ffffff',
  over_prioritized: '2px dotted #ffffff',
  misaligned: '2px solid #ffffff',
  mixed: '2px double #ffffff',
  insufficient_data: '1px solid transparent',
};
export const ALIGNMENT_ICON: Partial<Record<AlignmentClass, string>> = { under_prioritized: '▽', over_prioritized: '△', misaligned: '≠', mixed: '≈' };
export const ALIGNMENT_CONFIDENCE_LABEL: Record<AlignmentConfidence, string> = { high: 'High', medium: 'Medium', low: 'Low' };

/** Policy alignment classes in the order the Policy Alignment section lists them (the ones needing attention first). */
export const ALIGNMENT_ATTENTION: Alignment[] = ['misaligned', 'under_prioritized', 'deployment_gap', 'over_prioritized', 'mixed', 'aligned', 'insufficient_data'];

// ---- evidence -------------------------------------------------------------------------------------------

export const EVIDENCE_LEVELS: Evidence[] = ['strong', 'moderate', 'weak'];
export const EVIDENCE_LABEL: Record<Evidence, string> = { strong: 'Strong', moderate: 'Moderate', weak: 'Weak' };

// ---- trade momentum (words only: the drawer and the table, never the cell) --------------------------------

export const MOMENTUM_LABEL: Record<Momentum, string> = { up: 'rising', flat: 'flat', down: 'falling' };
export const MOMENTUM_UNAVAILABLE = 'Current momentum unavailable — incomplete matched-period reporting';

// ---- other words --------------------------------------------------------------------------------------

export const PATHWAY_LABEL: Record<Pathway, string> = { yes: 'Credible', no: 'Not credible', unknown: 'Unknown (too little evidence observed, or the resource base unknown; counts as not credible)' };
export const NEED_TYPE_LABEL = { supply_chain: 'Supply-chain need', deployment: 'Deployment need' } as const;
/** The observed-policy sources of a node (detail policy.sources), in words. */
export const POLICY_SOURCE_LABEL: Record<string, string> = { nipo: 'NIPO industrial policy records', pams: 'IEA Policies and Measures' };
/** Where a value comes from (design D12). */
export const BASIS_LABEL: Record<string, string> = {
  national: 'national data',
  regional_proxy: 'regional proxy',
  observed_trend: 'observed trend',
  global_context: 'global context',
  not_assessed: 'not assessed',
  peers: 'among peers',
  contenders: 'among the main producers',
};
export const basisWords = (b: string | null | undefined): string | null => (b ? (BASIS_LABEL[b] ?? b.replace(/_/g, ' ')) : null);
export const DELIVERY_LABEL: Record<string, string> = { domestic: 'domestic', allied: 'allied', diversified_global: 'diversified global', mixed: 'mixed' };
export const deliveryWords = (d: string | null | undefined): string | null => (d ? (DELIVERY_LABEL[d] ?? d.replace(/_/g, ' ')) : null);
/** A consistency flag in words (review_strong_position_low_prize -> "review: strong position, low prize"). */
export const FLAG_LABEL: Record<string, string> = {
  review_strong_position_low_prize: 'Review: strong position with high need but a low prize (kept as Preserve, not Partner)',
  // R decision_engine.R SP_CHOICE_FLAGS
  review_top_quarter_below_floor: 'Review: position in the top quarter of the main producers but below the capability floor (so not Preserve)',
};
export const flagWords = (f: string | null | undefined): string | null => (f ? (FLAG_LABEL[f] ?? f.replace(/_/g, ' ')) : null);

/**
 * Why a Watch node is Watch, in words: the engine's codes (R decision_engine.R sp_watch_reasons, the detail's
 * watch_reasons). Ample diversified supply is the engine's own test (no concentration watch: no potentially
 * coercive supplier holds much of world supply and own imports are not concentrated); a weak domestic case is a
 * high prize without a top-quarter position or a credible pathway; option value marks an emerging technology.
 */
export const WATCH_REASON_LABEL: Record<string, string> = {
  low_need: 'Low need',
  low_prize: 'Low prize',
  ample_diversified_supply: 'Ample diversified supply',
  weak_domestic_case: 'Weak domestic case (no strong position or credible pathway)',
  option_value: 'Emerging technology, research and option value',
  low_deployment_need: 'No strong security, demand or climate case (Low deployment priority)',
  // R decision_engine.R (2026-10-30): the large-yard case holds, so affordable, diversified access should dominate
  large_yard_case: 'Large yard: affordable, diversified access should dominate',
  // R decision_engine.R (2026-11-17): one deployment case is in the top quarter although overall need is below the bar
  strong_deployment_case: 'A strong case on one ground (energy security, climate, demand growth or grid integration), though overall need is below the bar',
  // R deployment_need.R dn_watch_kind (2026-11-17): what kind of deployment Watch
  phase_down: 'Phase-down: a climate-aligned pathway deploys substantially less of it by 2035',
  strong_momentum: 'Already growing fast (or the national target is met at the recent build rate)',
  declining: 'Deployment is falling',
};
/** One Watch reason code in words (an unknown code loses its underscores). */
export const watchReasonWords = (r: string): string => WATCH_REASON_LABEL[r] ?? r.replace(/_/g, ' ');

/** The policy-alignment notes R writes (posture_engine.R sp_policy_alignment flags; docs/strategic_position.md). */
export const ALIGNMENT_FLAG_LABEL: Record<string, string> = {
  partner_autarkic: 'protection or localization in the top third where the choice is Partner',
  fence_without_build: 'heavy protection with little support (a fence without a build)',
  watch_protection: 'heavy protection or localization where the choice is Watch',
  watch_localisation_deployment: 'heavy local-content protection on the equipment of a Watch deployment',
  watch_attention: 'heavy total policy attention where the choice is Watch (protection not measured)',
  weak_deployment_policy: 'deployment policy below the middle where the Deploy priority is High or Medium',
  sources_disagree: 'the policy sources (industrial-policy measures and IEA records) disagree',
};
export const alignmentFlagWords = (f: string | null | undefined): string | null => (f ? (ALIGNMENT_FLAG_LABEL[f] ?? f.replace(/_/g, ' ')) : null);

/**
 * The credible-pathway evidence legs and states R writes in pathway_basis (pathway.R: SP_PATHWAY_EVIDENCE, and
 * the reasons a pathway is not credible or unknown).
 */
export const PATHWAY_EVIDENCE_LABEL: Record<string, string> = {
  feasibility: 'feasibility',
  pipeline: 'pipeline',
  adjacent_stage: 'adjacent stage',
  learning: 'learning',
  input_cost: 'input-cost advantage',
  no_resource_base: 'no resource base',
  resource_base_unknown: 'resource base unknown',
  none_observed_fires: 'evidence observed, none sufficient',
  no_evidence: 'no evidence observed',
  // fewer legs fired than the pathway requires (config pathway.min_legs)
  too_few_legs: 'too few pieces of evidence',
  too_few_observed: 'too little evidence observed to reach the bar',
  // the capability-anchor rule (2026-10-30, pathway.R rule "anchor"; docs/decision_framework_report.md section 20):
  // an anchor, a supporting signal of another kind, or the state; in plain words (the NEIS copy refresh)
  direct_supply_share: 'world supply share (anchor)',
  direct_export_share: 'world export share (anchor)',
  operating_capacity: 'operating capacity (anchor)',
  committed_pipeline: 'committed capacity (anchor)',
  adjacent_stage_share: 'strong adjacent stage (anchor)',
  resource_base: 'resource base (anchor)',
  adjacent_stage_relative: 'relatively strong adjacent stage',
  announced_pipeline: 'announced capacity',
  no_anchor: 'no capability anchor',
  anchor_uncorroborated: 'anchor not corroborated',
  anchor_unobserved: 'too little evidence to find an anchor',
  corroboration_unobserved: 'too little evidence to corroborate the anchor',
  greenfield_option: 'greenfield option: no base to build on yet',
};
/** A ";"-list or array of R codes in words through a label table (unknown codes lose their underscores). */
function codeList(v: string | readonly string[] | null | undefined, labels: Record<string, string>): string | null {
  const parts = (typeof v === 'string' ? v.split(';') : (v ?? [])).map((x) => x.trim()).filter(Boolean);
  return parts.length ? parts.map((x) => labels[x] ?? x.replace(/_/g, ' ')).join(', ') : null;
}
export const pathwayEvidenceWords = (v: string | readonly string[] | null | undefined): string | null => codeList(v, PATHWAY_EVIDENCE_LABEL);

// ---- the prize (2026-10-30: Strategic Industrial Value) ---------------------------------------------------

/** The prize the choice reads under meta.prize_measure strategic_value: market prize, industrial commons and future option value. */
export const PRIZE_LABEL = 'Strategic Industrial Value';
/** The market prize alone (industrial_opportunity): the legacy prize measure, and one family of the Strategic Industrial Value. */
export const MARKET_PRIZE_LABEL = 'Industrial Opportunity';
/** The name of the prize a core's cells hold: "Strategic Industrial Value", or "Industrial Opportunity" for a core whose prize is the market measure. */
export const prizeLabel = (meta: { prize_measure?: string } | null | undefined): string => (meta?.prize_measure === 'market' ? MARKET_PRIZE_LABEL : PRIZE_LABEL);

/** The tests of the compact decision trace (R decision_engine.R sp_choice_trace). */
export const TRACE_TEST_LABEL: Record<string, string> = {
  secure_override: 'Secure tests',
  large_yard_case: 'Large-yard case (commodity signals)',
  deployment_need: 'Deployment need',
  supply_chain_need: 'Supply-chain vulnerability',
  strategic_industrial_value: PRIZE_LABEL,
  industrial_opportunity: 'Industrial Opportunity (market prize)',
  cp_contender_pct: 'Competitive Position among the main producers',
  pathway_credible: 'Credible pathway',
  choice: 'Choice',
};
/**
 * A trace value or bar in words: the large-yard step counts commodity signals ("3 signals"), every other
 * number is a 0-1 score shown as a percentage, a code through traceCodeWords.
 */
export function traceNumberWords(test: string, v: number, pctOf: (x: number) => string): string {
  return test === 'large_yard_case' ? `${v} ${v === 1 ? 'signal' : 'signals'}` : pctOf(v);
}
/** The coded values and results of the trace: routes, pathway evidence, levels and verbs. */
const TRACE_CODE_LABEL: Record<string, string> = {
  ...RATIONALE_SHORT,
  ...PATHWAY_EVIDENCE_LABEL,
  ...VERB_LABEL,
  not_assessed: 'not assessed',
  not_classified: 'not classified',
  not_top_quarter: 'not in the top quarter',
  capability_floor_not_met: 'top quarter, capability floor not met',
  not_a_contender: 'top quarter, not a main producer',
};
export const traceTestWords = (t: string): string => TRACE_TEST_LABEL[t] ?? t.replace(/_/g, ' ');
export const traceCodeWords = (v: string): string => codeList(v, TRACE_CODE_LABEL) ?? v;

/** The decision inputs a borderline node is near the threshold of (R names in the core's `bd`, ";"-separated). */
export const BORDERLINE_INPUT_LABEL: Record<string, string> = {
  supply_chain_need: 'supply-chain need',
  deployment_need: 'deployment need',
  // the legacy market prize (a core whose prize is the market measure writes this name)
  industrial_opportunity: 'Industrial Opportunity',
  strategic_industrial_value: PRIZE_LABEL,
  large_yard_case: 'the large-yard case',
  cp_contender_pct: 'Competitive Position',
  // the pivotal inputs R writes beside the borderline ones (decision_engine.R pivotal_inputs)
  coercive_import_share: 'coercive share of own imports',
  home_share: 'world supply share',
  stockpile: 'inventories',
  exposed: 'exposure to a coercive supplier',
  need: 'need',
  prize: 'the prize',
  cp: 'Competitive Position',
};
export const borderlineWords = (b: string | null | undefined): string | null =>
  b ? b.split(';').map((x) => x.trim()).filter(Boolean).map((x) => BORDERLINE_INPUT_LABEL[x] ?? x.replace(/_/g, ' ')).join(', ') : null;

// ---- the allied division's gaps -------------------------------------------------------------------------

export const GAP_LABEL: Record<AibGap, string> = {
  none: 'Covered',
  no_trusted_supplier: 'No trusted supplier',
  single_point_of_failure: 'Single point of failure',
  insufficient_redundancy: 'Insufficient redundancy',
  insufficient_allied_capacity: 'Insufficient allied capacity',
  excessive_concentration: 'Excessive concentration',
  weak_evidence: 'Weak evidence',
};
/** The Allied Strategy gap logic in the spec's words (XVI.1). */
export const ALLIED_GAP_WORDS: Record<Exclude<AibGap, 'none'>, string> = {
  no_trusted_supplier: 'no trusted supplier exists',
  single_point_of_failure: 'only one credible supplier exists',
  weak_evidence: 'capability evidence is weak',
  insufficient_redundancy: 'allied capacity is insufficient',
  insufficient_allied_capacity: 'allied capacity is insufficient',
  excessive_concentration: 'concentration remains excessive',
};
/** An economy's own partner-gap reasons for one node (R partner_gap_reasons), worst first, in the spec's words (XVI.1). */
export const PARTNER_GAP_REASON_ORDER = ['no_trusted_supplier', 'single_credible_supplier', 'excessive_concentration', 'insufficient_allied_capacity', 'weak_evidence'] as const;
export const PARTNER_GAP_REASON_WORDS: Record<string, string> = {
  no_trusted_supplier: 'no trusted supplier exists',
  single_credible_supplier: 'only one credible supplier exists',
  weak_evidence: 'capability evidence is weak',
  insufficient_allied_capacity: 'allied capacity is insufficient',
  excessive_concentration: 'concentration remains excessive',
};
export const partnerGapReasonWords = (r: string): string => PARTNER_GAP_REASON_WORDS[r] ?? r.replace(/_/g, ' ');

/** Gap severity order (worst first) and a ring for the AIB matrix: a gap is drawn as a ring and a word. */
export const GAP_ORDER: AibGap[] = [
  'no_trusted_supplier', 'single_point_of_failure', 'excessive_concentration', 'insufficient_allied_capacity', 'insufficient_redundancy', 'weak_evidence', 'none',
];
export const GAP_RING: Record<AibGap, string> = {
  no_trusted_supplier: '#e2574c',
  single_point_of_failure: '#f58229',
  excessive_concentration: '#f58229',
  insufficient_allied_capacity: '#d1d5db',
  insufficient_redundancy: '#d1d5db',
  weak_evidence: '#6b7280',
  none: 'transparent',
};
