// The fact ids that give a case's conclusion away. Kept in its own module so the reviewer's case page can read it
// without importing manifest.ts, the authoring validator (brief linter, rapid-fire checks, AIB contract): Vite 8
// (Rolldown) puts manifest.ts in one chunk with those modules, which put ~39 kB of QC code on the case page.

/** Fact ids that give the conclusion away: never allowed in context_fields. */
export const REVEALING_FACT_IDS: readonly string[] = [
  'choice', 'fence', 'posture', 'reason', 'confidence', 'borderline', 'partner', 'policy_alignment', 'class', 'decision', 'missions', 'choices_summary', 'headline',
  'lead_stage', 'explorer_stages', 'node_classes',
];
