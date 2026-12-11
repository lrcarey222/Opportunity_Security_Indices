// The submission kinds. Kept in its own module, like revealingFacts.ts, so the submission sink (sink.ts via
// firebaseIntake.ts), which the reviewer's case page loads, can read them without importing manifest.ts, the
// authoring validator: Vite 8 (Rolldown) puts manifest.ts in one chunk with the brief linter, the snapshot builder and
// the rapid-fire checks, about 28 kB of QC code the case page never runs.

import type { SubmissionKind } from './model.ts';

export const SUBMISSION_KINDS: readonly SubmissionKind[] = ['case_review', 'method_feedback', 'framework_answer', 'decision_use', 'threat_review', 'data_issue', 'break_model', 'rapid_fire'];
