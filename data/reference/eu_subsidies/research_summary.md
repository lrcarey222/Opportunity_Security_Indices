# European Union (EU-level) subsidy-value ledger: summary (built 2026-12-02)

## Scope

This ledger covers support financed and decided at EU level: the EU budget, EU funds (including those financed from ETS revenues) and the EIB Group.

**Coverage.** Energy and critical-minerals industrial policy under the NEIS framework:
- RD&D;
- demonstration;
- capital grants;
- production payments;
- loans, guarantees and equity;
- demand-side support.

Fossil support is flagged `FOSSIL` in `notes`.

**Period.** Calendar years 2018-2025. Items dated 2026 are tagged `2026 item` in `notes`.

**Excluded:**
- National state aid approved under IPCEI or the Temporary Crisis and Transition Framework (TCTF). The national ledgers count it.
- Germany-funded Hydrogen Bank "auctions-as-a-service" top-ups.
- Announcements and ceilings: Social Climate Fund 2026-32, EU Battery Booster, InvestEU guarantee ceilings, CEF call budgets.

**Valuation (CEEPR RC-2026-10):**
- Grants count at payments where published (Modernisation Fund, JTF, cohesion, RRF), otherwise at award or commitment, marked "commitment" (CEF-E, LIFE, Innovation Fund).
- The Hydrogen Bank counts at amounts paid, which is 0 to end-2025.
- Loans, guarantees and equity are recorded at face value. Only their below-market element counts: see `eu_ratios.md`.

**Files:**
- `eu_awards.csv` (this folder).
- Build scripts in scratchpad `eu_tools/`: `build_eu.py` plus `blocks_eu*.py`, `totals_eu.py` and `rrf_overlap.py`.
- Downloaded data in `eu/dl/`.

## Row counts

**538 rows in total.**

| Count | Rows |
|---|---|
| By status | binding 451, awarded 39, cancelled 48 (withdrawn or terminated Innovation Fund and Hydrogen Bank awards, kept for reference and excluded from totals) |
| By instrument | grant 478, loan 42, production_payment 12, guarantee 5, equity 1 |
| `foreign_asset` = TRUE | 26 (Norway/Iceland Innovation Fund and Hydrogen Bank projects, EIB outside-EU energy 2023, TANAP) |
| Award-level rows | about 300: Innovation Fund 277, Hydrogen Bank 12, EIB battery 4, wind guarantees 5, TANAP 1, CEF named projects |
| Programme-year rows | the rest |

## Totals by block (face value or outturn, EUR million, cancelled rows excluded)

| Block | Rows | 2018-25 face/outturn | 2026 items | Basis |
|---|---|---|---|---|
| A Horizon 2020 SC3+SC4 / Horizon Europe Cluster 5 (excl. climate science) | 13 | 14,226 | 1,576 | Max EU grant by signature year (CORDIS). **Placeholder to be replaced by IEA EU_COMMISSION RD&D.** |
| B Innovation Fund regular calls (award level) | 277 | 10,479 | 2,138 | Max grant at grant-agreement start. Only EUR 331.8m actually paid to all IF projects by 30 Jun 2025 (ECA SR 11/2026). |
| C European Hydrogen Bank (pilot + 2nd auction) | 12 | 735 ceilings / **0 paid** | 0 | Production payment; count paid only |
| D CEF-Energy PCI grants | 32 | 6,699 | 650 | Award decisions (commitment) |
| E LIFE Clean Energy Transition | 5 | 369 | 87 | Selected EU contribution (commitment, partly approximate) |
| F Modernisation Fund | 5 | 20,700 | 0 | Disbursement decisions |
| G Just Transition Fund (energy share 16.4%) | 4 | 199 | 593 | Interim payments x energy share (estimate) |
| H ERDF/CF 2014-20 energy intervention fields | 83 | 23,473 | 0 | EU share of expenditure declared (outturn) |
| I RRF energy, 24 MS (excl. DEU/FRA/ITA) | 42 | 31,107 | 0 | Grants used x 26.7% energy share (estimate) |
| I RRF energy, DEU / FRA / ITA (overlap memo) | 17 | 7,154 / 10,395 / 13,013 | 0 | Same estimate; **overlaps national ledgers** |
| J EIB energy loans (EU), CRM 2025, outside-EU 2023 | 36 | 102,920 | 0 | Loan face value |
| K EIB wind counter-guarantees (InvestEU) | 5 | 2,500 | 0 | Guarantee face value (EUR 5bn bank portfolios) |
| L EIC Fund equity (estimate) + IF blending (paid) | 2 | 600 | 0 | Equity/venture-debt face value |
| M EIB battery loans (Northvolt x3, Verkor) | 4 | 1,584 | 0 | Loan face value |
| N TANAP gas pipeline (EIB, Turkey) | 1 | 932 | 0 | Loan face value |

**Grant-type totals, 2018-2025:**
- **EUR 76.1bn** at EU level excluding all RRF (A+B+D+E+F+G+H).
- **EUR 107.3bn** including RRF for the other 24 member states.
- **EUR 137.8bn** including the DEU/FRA/ITA RRF memo rows.

**Grant-type totals by year, excluding RRF (EUR m):**

| Block | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| A | 1,480 | 1,684 | 1,785 | 749 | 3,336 | 2,497 | 1,531 | 1,163 |
| B | 0 | 0 | 357 | 410 | 798 | 1,168 | 3,041 | 4,707 |
| D | 873 | 1,355 | 998 | 0 | 1,639 | 593 | 0 | 1,240 |
| E | 0 | 0 | 0 | 0 | 98 | 95 | 99 | 77 |
| F | 0 | 0 | 0 | 900 | 4,110 | 4,560 | 5,670 | 5,460 |
| G | 0 | 0 | 0 | 0 | 0 | 3 | 21 | 175 |
| H | 2,924 | 3,512 | 3,286 | 3,525 | 3,702 | 6,524 | 0* | 0* |

\* Cohesion 2021-27 not compiled (gap).

**Loans, guarantees and equity at face value: EUR 108.5bn**, of which EIB energy loans are EUR 100.3bn:

| Year | EUR m | Basis |
|---|---|---|
| 2018 | 5,361 | Table D |
| 2019 | 5,998 | Table D |
| 2020 | 6,431 | Table D |
| 2021 | 8,932 | Table D |
| 2022 | 10,420 | Table D |
| 2023 | 12,553 | Table D |
| 2024 | 17,733 | all regions |
| 2025 | 32,900 | EIB Group energy security, broader basis |

The 2018 Table D total is EUR 5,373m; the row sum is EUR 12m lower because a small heat line was not allocated.

**Illustrative subsidy value with the central ratios in `eu_ratios.md`.**
- Below-market element: about **EUR 7.8bn** with CEEPR's 40% portfolio proxy for the wind guarantees, or about **EUR 5.9bn** with fee-based wind guarantees.
- EU-level subsidy value, 2018-2025:
  - **about EUR 82-84bn** excluding RRF;
  - **about EUR 113-115bn** including the 24-MS RRF rows.
- These figures include the RD&D placeholder rows (EUR 14.2bn). Deduct them if IEA RD&D is added separately.

**Fossil (`FOSSIL` in notes), face value 2018-25: about EUR 5.5bn.**

| Item | EUR m | Instrument |
|---|---|---|
| EIB gas transmission/distribution and production | 2,180 | loans |
| TANAP | 932 | loan |
| ERDF/CF gas network fields 007/008 | 1,375 | grants |
| CEF gas PCIs (incl. Baltic Pipe EUR 215m, Chiren UGS ~EUR 78m, Gdansk FSRU, Bilciuresti, Depomures, IBS) | 666 | grants |
| RRF gas share | 324 | grants |

The Modernisation Fund's gas-fired heat/CHP share and gas CHP inside cohesion field 016 are not split (verify).

## RRF overlap with the DEU / FRA / ITA ledgers

CEEPR keeps RRF-financed programmes **national**. The `I RRF-DEU/FRA/ITA` rows therefore duplicate money that the national ledgers already count. The `I RRF` rows for the other 24 member states duplicate any future national ledgers for those countries. Drop them when adding EU and national totals.

The RRF estimate per country is: RRF grants used (Eurostat `gov_rrf_use`) x 26.7% (DG ENER: EUR 153.8bn energy-related of EUR 577bn RRF).

| Country | RRF grants used 2020-25 (EUR m) | Energy estimate (EUR m) |
|---|---|---|
| DEU | 26,840 | 7,154 |
| FRA | 38,997 | 10,395 |
| ITA | 48,821 | 13,013 |

Country energy shares differ from the EU average (verify). Italy's PNRR energy share is probably higher than 26.7% (Superbonus top-up, M2C2, REPowerEU M7).

**National-ledger rows that their notes mark as RRF-financed or co-financed** (generated by `eu_tools/rrf_overlap.py`):

- **DEU (8 programmes):**
  - IPCEI Hy2Infra (RRF co-financed, 31 rows, EUR 3.21bn);
  - IPCEI Hy2Tech (EUR 0.42bn), Hy2Use (EUR 0.12bn), Hy2Move (EUR 0.02bn);
  - alternative-drive buses (KTF 893 09, RRF co-financed; EUR 1.09bn paid 2020-25);
  - "Decarbonisation of industry (RRF)" (EUR 0.32bn, cancelled);
  - Klimaschutzverträge round 1, which is flagged in its notes but is not itself RRF-funded (verify).
  - DARP components not in the DEU ledger as separate rows include: hydrogen EUR ~3.3bn (IPCEI), climate-friendly mobility (EV Umweltbonus share, charging), and building renovation (BEG share).
- **FRA (7 programmes):**
  - MaPrimeRénov' 2021 (EUR 1.30bn paid);
  - Bonus écologique 2021 (EUR 1.02bn paid);
  - DECARB-IND / France Relance industry decarbonisation (EUR 0.57bn);
  - BCIAT (EUR 0.49bn);
  - C3IV (EUR 0.03bn);
  - AAP Résilience (EUR 0.02bn);
  - IPCEI Hy2Infra (France Relance co-funding).
- **ITA (44 programme rows tagged PNRR/REPowerEU),** largest first:
  - Superbonus 110% (State cost rows; the PNRR M2C3 I2.1 top-up is EUR 13.95bn);
  - M2C2 I2.1 smart grids EUR 3.61bn;
  - Transizione 5.0 (M7 I15) EUR 2.46bn;
  - biomethane EUR 2.24bn;
  - hydrogen in hard-to-abate sectors EUR 2.0bn (cancelled);
  - ERP efficiency instrument EUR 1.38bn;
  - agrivoltaics EUR 1.10bn;
  - IPCEI Hydrogen 1-2 EUR 0.89bn + 0.50bn;
  - energy communities EUR 0.80bn;
  - grid resilience EUR 0.56bn;
  - Tyrrhenian Link EUR 0.50bn;
  - hydrogen valleys EUR 0.50bn (EUR 0.40bn paid);
  - Linea Adriatica gas EUR 0.38bn (fossil);
  - hydrogen transport EUR 0.35bn;
  - hydrogen R&D EUR 0.30bn;
  - Green Transition Fund EUR 0.25bn;
  - EV charging EUR 0.14bn;
  - district heating EUR 0.12bn;
  - cross-border gas export EUR 0.05bn (fossil);
  - plus smaller items.

**Recommended treatment.** Follow CEEPR: count RRF money in the national ledgers. Report EU-level totals excluding the RRF rows. For the 24 member states without ledgers, decide later whether to add the `I RRF` rows.

**Other overlaps to note:**
1. Innovation Fund projects in DEU/FRA/ITA, such as ACC ACCEPT (FRA, EUR 200m), GeZero (DEU), DREAM (ITA) and TANGO (ITA): the DEU ledger records some as `eu_level` "not counted". There is no double count if national totals ignore `eu_level` rows.
2. EIB loans co-financing nationally aided projects (e.g. Verkor alongside Bpifrance/CDC) are separate money, not overlap.
3. Cohesion and JTF money is EU budget, but member states co-finance it at 15-50%. Only the EU share is recorded here.

## Gaps and caveats ("verify")

**RD&D**
- Programme-year totals only (block A), by design. Replace with the IEA EU_COMMISSION RD&D series.
- H2020 SC4 and HE Destination 5/6 include aviation and rail.

**Innovation Fund**
- Per-project payments are not published. Only the aggregate EUR 331.8m to 30 Jun 2025 is available (ECA).
- Award values come from a third-party compilation of CINEA factsheets (Mendeley dataset 4pfsvgjjxc, CC BY 4.0, retrieved 2026-09). Spot-check large awards against CINEA factsheets.
- 4 rows lack start dates.
- IF25 heat and hydrogen auction results (2026) are not valued: no amounts in the dataset.
- IF24 NZT rows starting in 2026 are tagged as 2026 items, although selection was in 2025.

**Hydrogen Bank**
- Zero paid assumes no production by end-2025. Verify with CINEA.

**CEF-E**
- These are award decisions, not payments. CEF-E payment outturn by year was not compiled; CINEA/FTS could give it.
- The 2018 second cut-off (~EUR 48m, the gap between the EUR 848m annual total and the EUR 800m Jan 2019 decision) is not listed.
- Cross-border renewables (CB RES) calls are not compiled.

**RRF**
- The energy share is a plan-level allocation applied to outturn.
- The Eurostat "grants used" series measures expenditure financed by RRF grants, not Commission payments. The Commission payment-by-date list sits behind the Scoreboard's Qlik app and was not accessed.
- RRF loans are excluded.
- 2026 (final payments) is not included.

**EIB**
- The basis changes in 2024 and 2025. Neither year has an EU-only Table D:
  - 2024 is EIB all regions;
  - 2025 is EIB Group energy security (it includes EIF, credit lines and building efficiency).
- Credit lines carrying renewables and efficiency, about EUR 13-19bn a year in total, are excluded for 2018-2023.
- Outside-EU energy is extracted for 2023 only.
- The InvestEU-backed share of EIB energy lending by year is not published. This matters if CEEPR's 40% is used.
- Individual EIB critical-raw-material loans are not listed; only the 2025 programme figure is. Pre-2025 critical-raw-material lending is a gap.
- Northvolt and Verkor signing dates and the Commerzbank amount need verifying.
- The TAP EU share of the 2018 gas row needs verifying.

**Modernisation Fund**
- 2023 is derived as a residual.
- These are disbursement decisions to member states, not payments to projects.
- The gas share is not split.

**Cohesion**
- 2014-20 only. The 2023 increment includes closure declarations.
- The 2021-27 ERDF/CF energy fields (EUR 41bn planned EU, of which EUR 35.6bn ERDF and EUR 5.6bn CF) have no outturn compiled.
- Kohesio project-level data were not used.

**JTF**
- Uses the energy share of planned allocations.
- Pre-financing (EUR 6.1bn in 2024) is excluded.

**Equity**
- The EIC Fund energy share (25%) is an assumption.
- EIB direct equity and EIF climate funds are not compiled.

**Not compiled at all**
- EU Battery Booster (2025, announced).
- EU-Catalyst (Breakthrough Energy) partnership.
- Global Gateway grants (NDICI) for energy abroad.
- European Defence/STEP reprogramming.
- Euratom.
- Demand-side EU-financed purchase incentives: none found beyond RRF national schemes and cohesion housing efficiency (field 014, stage = consumer).

## Sources

**Innovation Fund**
- CINEA project portfolio and factsheets, via the Mendeley IF project-level dataset (doi 10.17632/4pfsvgjjxc.1).
- ECA Special Report 11/2026 "Innovation Fund" (Annex II financial overview).

**Hydrogen Bank**
- Commission, IF23 grant signature news (7 Oct 2024).
- IF24 auction results slides (climate.ec.europa.eu).
- S&P Global (Catalina termination).

**RRF**
- Eurostat `gov_rrf_use` (update 10 Nov 2026).
- DG ENER RRF clean-energy page (EUR 153.8bn energy-related of EUR 577bn).

**EIB**
- "Financing and borrowing activities" 2020-2023, Table D.
- Lending Report 2024.
- EIB Group 2025 Key Figures Summary.
- EIB press releases: Northvolt 2018/2020/2024, Verkor project 20220713, wind package deals.

**CEF-E**
- energy.ec.europa.eu "Funding for PCIs".
- Commission/CINEA award news (Jan 2018, Jan 2019, Oct 2019, Oct 2020, Jan 2022, Dec 2022, Dec 2023, Jan 2025, Jan 2026).
- CINEA gas portfolio.

**Modernisation Fund**
- DG CLIMA page and disbursement news (2021-2026).

**Cohesion and JTF**
- Cohesion Open Data: `3kkx-ekfq` (2014-20 categorisation, planned vs implemented), `99js-gm52`, `pbbz-hmfu` (2021-27 payments), `hgyj-gyin` (2021-27 planned categorisation).

**LIFE CET**
- CINEA call results and newsletters.

**RD&D**
- CORDIS H2020 and HORIZON project CSV exports (downloaded 2026-12-02).

**Ratios**
- CEEPR RC-2026-10.
- Commission Reference Rate Communication 2008/C 14/02.
- InvestEU Regulation 2021/523.
