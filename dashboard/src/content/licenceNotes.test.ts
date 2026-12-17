// Provenance wording (review items I06, I07, S14; 2026-12-15): the BNEF licence note is the same text on every
// page that carries it, and the Country About page names the capacity-share source and its edition.

import { describe, expect, it } from 'vitest';
import { BNEF_DERIVED_NOTE } from './licenceNotes.ts';
import methodsMd from './methods.md?raw';
import sectorMd from './sector.md?raw';
import drawerSrc from '../posture/CellDrawer.tsx?raw';
import methodologySrc from '../fence/views/MethodologyView.tsx?raw';
import aboutSrc from '../country/views/CountryAboutView.tsx?raw';

describe('BNEF licence note', () => {
  it('says raw values are never shown and names the derived indicators', () => {
    expect(BNEF_DERIVED_NOTE).toBe(
      'Raw BloombergNEF values are never shown; some indicators (deployment cost position, demand inputs, overcapacity premium) are derived in part from licensed BNEF data.',
    );
  });

  it('appears verbatim on the Methods and Sector notes pages', () => {
    expect(methodsMd).toContain(BNEF_DERIVED_NOTE);
    expect(sectorMd).toContain(BNEF_DERIVED_NOTE);
    expect(sectorMd).not.toContain('BNEF and BCG data are licensed and are not part of the public explorer');
  });

  it('is used by the posture drawer and the fence methodology safeguards', () => {
    expect(drawerSrc).toContain('BNEF_DERIVED_NOTE');
    expect(methodologySrc).toContain('BNEF_DERIVED_NOTE');
    expect(methodologySrc).not.toContain("'Restricted (BNEF, BCG) data cannot enter");
  });
});

describe('Country About capacity-share source', () => {
  it('names the GCIM capacity measure with its edition, not "announced 2035 shares (IEA ETP)"', () => {
    const text = aboutSrc.replace(/\s+/g, ' ');
    // the index's Market Share is current operational capacity (2025); the pipeline to 2030 is Sector-page context
    expect(text).toContain('current operational capacity in 2025');
    expect(text).toContain('GCIM pipeline to 2030 (announced, under construction and operating)');
    expect(text).toContain('2026 Global CIM, Q4 2025 data, released March 2026');
    expect(text).toContain('Energy Technology Perspectives 2024 (project cut-off June 2024)');
    // electrolysers (ETP 2026, Europe as one bloc) and the EV regions are the only regional figures left
    expect(text).toContain('Energy Technology Perspectives 2026, which reports Europe as one bloc');
    expect(text).toContain('Global EV Outlook 2026');
    expect(text).not.toMatch(/Two kinds of figure exist only for the EU/);
  });
});
