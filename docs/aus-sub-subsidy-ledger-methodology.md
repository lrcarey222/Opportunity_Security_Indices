# Australia state and territory subsidy ledger: methodology (draft, 2026-12-07)

State and territory support for energy and critical-minerals industrial policy at subsidy value, added to the federal
ledger as an "Australia incl. subnational" bar (`scripts/53` adds any `<iso>_sub` ledger to its parent). Built with the
generic classifier (`scripts/utils/subsidy_config/classify_generic.py aus_sub`), `config/aus_sub_subsidies/ratios.csv`
and `overrides.csv` (programme-specific ratios), and `scripts/52_build_country_subsidies.R --country aus_sub`.
Fiscal-year rows are dated at 30 June.

Only state shares of co-funded deals are here (Whyalla: SA's own share of the administration funding; Marinus Link:
Tasmania's equity cap and Victoria's derived share; hydrogen hubs; Nyrstar 2025). Every state recipient was checked
against the federal records and the federal demand-side file: no state row repeats federal money.

## Sources

`data/reference/aus_sub_subsidies/awards_source.csv`: 113 researched rows (state budget papers and annual reports,
auditor-general reports, grant portals, ministerial releases); research notes in `research_summary.md` and
`ratios_evidence.md`. 71 rows are flagged "verify"; the Queensland Audit Office energy reports, the SEC annual report and
the NSW budget site were blocked, so several rows cite news reports.

| Block (AUD, 2018-2025, face) | Coverage and ratio |
|---|---|
| State-owned energy company capital (8.1bn) | CopperString 2032 (2.4bn, 50%: written down), Synergy Collie battery and wind (2.7bn, 30%), NSW Transmission Acceleration Facility (1.1bn, 15%: recovered through charges), Queensland Renewable Energy and Hydrogen Jobs Fund money to Stanwell and CleanCo (30%; 1.0 would add about AUD 0.64bn), SEC Victoria (20%), Marinus Link state equity (35%), Hydro Tasmania Tarraleah (0) |
| Demand side (1.5bn) | Victoria Solar Homes rebates (750m) and interest-free loans (365m at 18%), state ZEV and EV rebates, SA and Queensland battery schemes, ACT zero-interest loans (33%) |
| Hydrogen, minerals, clean energy, R&D | SA Hydrogen Jobs Plan (cancelled; 285m spent to June 2025 counted), state hydrogen-hub shares, Queensland Critical Minerals Fund (equity 25%), Nyrstar, WA nickel royalty rebate (25%) |
| Steel | SA share of Whyalla administration funding (90%: repayable only from sale proceeds) |
| Fossil (0.5bn) | WA support to Griffin Coal (308m), the HESC brown-coal hydrogen pilot |
| Not counted | Queensland Electricity Maintenance Guarantee (1.6bn, mainly coal), Eraring underwriting (cap, nothing paid), Borumba, Tarong West, CS Energy wind ceilings, NSW net-zero industry envelope, SEC's unallocated capital, NSW royalty deferral, the Mount Isa copper package; NSW Long-Term Energy Service Agreements (consumer levy); bill relief (consumer relief) |

## Results (2021-2025, share of GDP)

Corrected 2026-12-23: Griffin Coal support (AUD 220m) and the Port Bonython hub share (AUD 30m) are grants and count in full;
they had taken the Synergy equity (30%) and Whyalla steelworks (90%) ratios because their descriptions name those places.

Australia incl. subnational: **0.162% of GDP, 0.153% net** (federal only 0.125% / 0.118%), almost all deployment
(Solar Homes, state grid and storage capital).

## Gaps

VRET payments from the Victorian budget; EV duty and registration concessions in NSW, ACT and NT; Pioneer-Burdekin spend;
state gas / LNG concessions with a budget cost; Callide, Yallourn and Tomago terms. Swanbank and some programme caps are
budget figures rather than paid amounts.
