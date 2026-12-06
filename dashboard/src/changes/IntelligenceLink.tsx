// "Intelligence on this step in NEIS Intelligence": a link from a posture cell's drawer to the assessment's page in
// NEIS Intelligence (its /aib/<ISO3>/<tech-slug>/<stage-slug>), which lists the items NEIS editors linked to the
// assessment and recent items matched to it, each read against the recommendation. NEIS Intelligence is signed-in and
// carries paywalled sources, so the public Explorer shows none of that here: only the link, and only in a build that
// names NEIS (VITE_NEIS_URL). Lazy (changes/lazy.tsx), so the Country profile's first view does not carry it.

/** The R change layer's slug (R/change/posture_vintage.R change_slug): "Electric Grid" -> "electric-grid". */
export const changeSlug = (x: string): string =>
  x
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, '-')
    .replace(/(^-+|-+$)/g, '');

/** The NEIS Intelligence page of a cell, or null when the build names no NEIS URL. */
export function neisAssessmentUrl(base: string | undefined, cell: { iso3: string; tech: string; stage: string }): string | null {
  const b = (base ?? '').trim().replace(/\/+$/, '');
  if (!/^https?:\/\//.test(b)) return null;
  return `${b}/aib/${cell.iso3.toUpperCase()}/${changeSlug(cell.tech)}/${changeSlug(cell.stage)}`;
}

export function IntelligenceLink(cell: { iso3: string; tech: string; stage: string }) {
  const href = neisAssessmentUrl(import.meta.env.VITE_NEIS_URL as string | undefined, cell);
  if (!href) return null;
  return (
    <p className="mt-3 text-sm" data-testid="neis-intelligence-link">
      <a className="link" href={href} target="_blank" rel="noreferrer">
        Intelligence on this step in NEIS Intelligence ↗
      </a>
      <span className="text-paper-mute"> (sign-in required)</span>
    </p>
  );
}
