// The change notes as lazy components: they render only after the change history is fetched, so their code need not
// travel with a page's first view (the Country profile's first-view budget, dashboard/scripts/check-budget.mjs).

import { lazy, Suspense } from 'react';
import type { ChangedCellsNoteProps } from './ChangedCellsNote.tsx';

const Note = lazy(() => import('./ChangedCellsNote.tsx').then((m) => ({ default: m.ChangedCellsNote })));
const Since = lazy(() => import('./ChangeSince.tsx').then((m) => ({ default: m.ChangeSince })));
const Intel = lazy(() => import('./IntelligenceLink.tsx').then((m) => ({ default: m.IntelligenceLink })));

export function LazyChangedCellsNote(p: ChangedCellsNoteProps) {
  return (
    <Suspense fallback={null}>
      <Note {...p} />
    </Suspense>
  );
}

export function LazyChangeSince(p: { iso3: string; tech: string; stage: string }) {
  return (
    <Suspense fallback={null}>
      <Since {...p} />
    </Suspense>
  );
}

/** The link to the cell's page in NEIS Intelligence (signed-in); nothing in a build without VITE_NEIS_URL. */
export function LazyIntelligenceLink(p: { iso3: string; tech: string; stage: string }) {
  if (!import.meta.env.VITE_NEIS_URL) return null;
  return (
    <Suspense fallback={null}>
      <Intel {...p} />
    </Suspense>
  );
}
