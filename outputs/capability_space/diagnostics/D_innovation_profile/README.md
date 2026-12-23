# D. Innovation profile (US-granted patents)

**What is shown.** Patent activity in an automotive/EV/battery/power-electronics/manufacturing CPC scope, 1976-2025:
- D1: patents by domain (grant year and US filing year).
- D2: inventor-country shares (USA, JPN, KOR, CHN, DEU, other, unknown). `D2_us_inventor_domain_composition.csv` gives each domain's share of all US-inventor patents.
- D3: product / process / equipment / materials / software types, **inferred from CPC**.
- D4: share of vehicle patents also classified in adjacent subclasses (H01M, H02M, H02K, B25J, B23K, G05B, B64*, H02J, H01L/H10*).
- D5: co-classification links by 5-year period: top links, links among in-scope subclasses, vehicle-to-adjacent links, and a 2021-25 heatmap.
- D6: citation flows. Left panel: what vehicle-subclass patents cite. Right panel: which in-scope non-vehicle patents cite vehicle subclasses.

**Sources and indicators.** USPTO PatentsView PVGPATDIS, release 2026-03-12 (`source_id` uspto_patentsview). Indicators: `uspto_pv.grants_frac` and `uspto_pv.grants_by_filing_year_frac`, plus the normalized tables patents_in_scope, cooccurrence_subclass_period5_in_scope and citation_flows_subclass_in_scope. Domains and type hints come from `data/capability_space/concordances/patents_cpc_scope.csv`.

**Method.** Country counts are fractional: each patent is split across its inventors' countries. Co-classification strength is n_ab / sqrt(n_a * n_b) and uses in-scope patents only. Citation flows are fractional US patent-to-patent citations, grouped by the citing patent's grant period. Vehicle set: B60G/K/L/R/T/W, B62D, F01N, F02B/D/F/M, F16H.

**Descriptive results.**
- Battery patents rose from about 1,080 (2000) to 7,220 (2025) and EV patents from about 430 to 5,180. Conventional-vehicle patents peaked near 18,000 in 2019 (17,800 in 2020) and were about 13,500 in 2025.
- Battery inventor shares: the US share fell from 43% (2005) to 24% (2025). KOR rose from 5% to 24% and CHN from 0.4% to 15%.
- The share of vehicle patents co-classified with H02J rose from 0.9% (2000) to 6.2% (2025). With H01M it rose from 0.5% to 4.7%.
- Computing (G06) accounted for 0.7% of citations made by vehicle-subclass patents in 2001-05 and 5.7% in 2021-25.

**Caveats.**
- These are US grants only. There is home bias, and foreign applicants file only selected inventions in the US.
- CPC current is applied retroactively (H01M50 from 2021, B64U from 2023, H10D from 2025), so early years use today's scheme.
- Filing years 2022-2025 and the 2021-25 citation period are incomplete (flagged in the CSVs).
- Y-section tags carry large citation shares. Users are limited to in-scope citing patents.

**What this does not show.**
- Patents are not capability. Much process and software know-how is never patented.
- Co-classification shows overlapping subject matter. It does not show knowledge spillovers.
- Citations, including examiner-added ones, are a noisy partial trace. They do not show who learned from whom.
- No trend implies causation or policy conclusions.
