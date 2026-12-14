# Extending the NEIS federal spending tracker to uncovered agencies (research note)

Status: research note for the Institutional Atlas, 2026-12-14. No tracker files were changed. The tracker
(`config/federal_spending/agencies.csv`, `scripts/47-49`, `docs/federal-spending-tracker-methodology.md`) now pulls
11 toptier agencies (DOE, EPA, DOC, DOT, DOI, USDA, Treasury, GSA, HUD, EXIM, and DoD restricted to federal accounts
5985 and 6348, i.e. 097-0360 DPA Purchases and 097-0361 DPA Program Account). The methodology lists the gaps as NSF,
NASA, DHS, Corps of Engineers, TVA, DFC and ARC (sec. 5, Scope).

Evidence used: USAspending API queried 2026-12-14 (`/references/toptier_agencies/`, `/agency/{code}/federal_account/`
for FY2025, `/federal_accounts/{code}/`, `/search/spending_by_award_count/` for FY2025) and the FY2027 Budget Appendix
(source ids `usaspending_api_agencies_2026_12_14`, `omb_appx_fy2027_*`). Dollar figures are FY2025 obligations from
the federal-account endpoint unless stated.

## 1. Agency-by-agency feasibility

| Gap | USAspending toptier code (download agency id) | Relevant federal accounts | File A/B | File C / award data | Expected program_map rows | Overlap risk | Effort |
|---|---|---|---|---|---|---|---|
| DFC | 077 (1522) | 077-4483 Corporate Capital Account ($413m obligated FY2025); 077-0110 Program Account ($642m, mostly subsidy and reestimates); 077-0410 Insurance of Debt Program Account ($37m); 077-0500 Equity Investment Account (new, created by P.L. 119-60); 077-0111 OIG; liquidating accounts 077-4103, 077-4340, 077-0401 | Yes (7 federal accounts in FY2025) | FY2025 award count: 125 loans, 396 contracts, 26 other, 8 grants. Loan face value from D2 `face_value_of_loan`; insurance and equity are not award types in USAspending | 4-6: CCA split by program activity (admin out; equity and insurance to an "equity / risk-insurance" archetype, mostly out of scope by geography); Program Account subsidy to credit archetype with award-level tech split; OIG and liquidating accounts out | Low with existing ledgers (no current DFC rows). Two conceptual risks: (1) most DFC support is overseas, so a domestic US industrial-policy ledger would need a geography flag rather than tech cells alone; (2) DFC's domestic DPA work under EO 14241 may be funded through DoD/DPA money already mapped in PM0163, so double counting is possible if both sides are mapped | Medium: one agencies.csv row, a new pm_* config block, an award_pulls row (loans 07/08) and a geography rule; account data hold subsidy cost, so exposure (DFC quarterly reports, $42.1bn at 2025-12-31) must stay a separate credit-volume measure |
| NSF | 049 (655) | 049-0100 Research and Related Activities ($7,463m); 049-0106 STEM Education ($1,286m); 049-0108 CHIPS for America (NSF) ($75m); 049-0551 MREFC ($337m); 049-0180 operations; others | Yes (9 accounts) | Rich grant data (23,143 grant awards in FY2025) with CFDA 47.0xx listings; TIP directorate (Regional Innovation Engines, 47.084) identifiable by listing | 5-8: R&RA by program activity (TIP directorate and Engines in; most science out), 049-0108 CHIPS to the CHIPS legislation flag, STEM and MREFC out or workforce archetype | Medium for CHIPS: legislation_rules tags CHIPS by account 013-0520 and NIST activities; NSF's CHIPS money arrives by appropriation to 049-0108 (and transfers), so a rule must avoid counting transfers twice if Commerce transfer lines are later pulled. Low for DOE overlap | Medium-high: R&RA program activities are broad, so a defensible tech split needs award-level classification (File C or D2) like the DOT accounts |
| TVA | not listed among USAspending toptier agencies (API 2026-12-14); budget account 455-4110 Tennessee Valley Authority Fund in the Budget Appendix | 455-4110 (public enterprise fund, financed by power revenues and bonds) | Not available from USAspending (no toptier agency, so no account download) | None in USAspending | n/a in the current pipeline; would need a separate ingest from the Budget Appendix schedule or TVA annual report/10-K (capital expenditure by generation type) | High conceptual risk: TVA spending is ratepayer-financed, not appropriated, so it is not comparable to the tracker's appropriated / obligated / outlaid stages | High relative to value; better as a separate state-owned-enterprise note than a ledger row |
| ARC | 309 (1416) | 309-0200 Appalachian Regional Development Programs ($190m) | Yes (1 account) | 605 grant awards in FY2025; POWER and INSPIRE initiatives identifiable from descriptions | 1-2 (out of scope by default, with energy-community / POWER awards picked out at award level) | Low; possible overlap only where EDA or DOE co-fund the same projects (co-funding shows as separate awards) | Low |
| DoD Office of Strategic Capital | 097, add federal account 097-0362 Defense Strategic Capital Credit Program (USAspending federal account id 7141) | 097-0362 (FY2025 BA $1,638m incl. $1,500m P.L. 119-21; FY2026 est. loan level $17,650m) | Yes once the account id is added to the DoD `federal_account_ids` filter | Award-count query for TAS 097-0362 returned zero awards for FY2025-26, so loan face values are not yet visible in award data | 1-2 (subsidy and administration; tech split from OSC announcements until D2 data appear) | Medium: P.L. 119-21 critical-minerals money is split between DPA (097-0360, already mapped) and OSC (097-0362) and should be mapped once | Low for account data; loan volumes would come from OSC releases or the Appendix, not USAspending |
| NASA | 080 (862) | Science, Space Technology, Aeronautics accounts | Yes | Yes (contracts dominate) | Probably 1 out-of-scope row; small hydrogen, battery and power-electronics R&D lines are not separable at account level | Low | Low to add as "out", high to classify |
| DHS | 070 (766) | FEMA BRIC and hazard mitigation (resilience), CISA | Yes | Yes | 1-3 if grid resilience is in scope; otherwise out | Medium with DOE grid-resilience (IIJA 40101) where projects are co-funded | Medium |
| Corps of Engineers - Civil Works | 096 (1205) | Construction, O&M (hydropower O&M at Corps dams) | Yes (large: $38.6bn obligated in FY2025 per toptier list) | Yes (contracts) | 1-2 (hydropower O&M share, otherwise out) | Low | Medium: hydropower lines are not separate program activities in all years |
| Other regional commissions | DRA 517, Denali 513, NBRC 573 | Single program accounts | Yes | Grants | 1 each, out by default | Low | Low |

## 2. Observations for the Atlas

- Two of the Atlas's public-finance institutions sit only partly inside the tracker: EXIM is pulled but mapped out at
  account level (PM0120, energy deals picked out at award level), and OSC (097-0362) is not pulled at all although
  DoD is. DFC is absent.
- Account data under FCRA record subsidy cost and reestimates, not principal or exposure. For DFC, EXIM, OSC and DOE
  EDF the Atlas keeps exposure (agency reports), subsidy (Budget Appendix) and obligations (tracker) as separate
  `financial_position_measures`; any tracker extension would need to keep that separation.
- TVA cannot be added through the existing USAspending pipeline.

## 3. Candidate next steps (research note only; not implemented)

1. Lowest effort: add 097-0362 to the DoD `federal_account_ids` and one program_map row; add ARC (309) as a single
   out-of-scope row with award-level picks.
2. DFC (077): add the agency with a geography flag and a loans award pull; treat exposure as a separate measure.
3. NSF (049): add with award-level classification of TIP / Engines and 049-0108 CHIPS; check CHIPS transfer handling.
4. TVA: document separately from TVA financial statements rather than through USAspending.

Unresolved: whether DFC domestic DPA transactions are funded through DFC or DoD accounts; whether OSC loans will be
reported as D2 loan awards; FY2026 File A/B availability for these agencies was not tested (only FY2025 queried).
