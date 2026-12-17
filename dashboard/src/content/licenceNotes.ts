// Licence notes shown wherever an indicator rests in part on licensed data (review item I06, 2026-12-15).
// Raw BloombergNEF values never reach the bundles (the Sector build checks for them), but some indicators
// are derived in part from them: the deployment cost position (BNEF LCOE, the Competitive Position cost
// family at Deployment), demand inputs (BNEF New Energy Outlook) and the overcapacity premium (BNEF Energy
// Transition Supply Chains). Keep this text identical to content/methods.md and content/sector.md.

export const BNEF_DERIVED_NOTE =
  'Raw BloombergNEF values are never shown; some indicators (deployment cost position, demand inputs, overcapacity premium) are derived in part from licensed BNEF data.';
