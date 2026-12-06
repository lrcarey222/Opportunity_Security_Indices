// The drawer's link to a cell's page in NEIS Intelligence (changes/IntelligenceLink.tsx): the slug matches the R change
// layer's assessment ids, and a build that names no NEIS URL (the public default) gets no link at all.

import { describe, expect, it } from 'vitest';
import { changeSlug, neisAssessmentUrl } from '../IntelligenceLink.tsx';

describe('the NEIS Intelligence link', () => {
  it('uses the change layer\'s slugs (R change_slug), so the page matches the assessment id', () => {
    expect(changeSlug('Electric Grid')).toBe('electric-grid');
    expect(changeSlug('Green Hydrogen')).toBe('green-hydrogen');
    expect(changeSlug(' Oil & Gas ')).toBe('oil-gas');
    expect(neisAssessmentUrl('https://intel.neiscenter.org/', { iso3: 'usa', tech: 'Electric Grid', stage: 'Components' })).toBe(
      'https://intel.neiscenter.org/aib/USA/electric-grid/components',
    );
  });

  it('gives no link without a NEIS URL, or with one that is not http(s)', () => {
    const cell = { iso3: 'USA', tech: 'Solar', stage: 'Assembly' };
    expect(neisAssessmentUrl(undefined, cell)).toBeNull();
    expect(neisAssessmentUrl('', cell)).toBeNull();
    expect(neisAssessmentUrl('javascript:alert(1)', cell)).toBeNull();
  });
});
