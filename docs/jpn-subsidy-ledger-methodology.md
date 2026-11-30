# Japan subsidy ledger: methodology (draft, 2026-11-29)

Japanese national support for energy and critical-minerals industries at subsidy value, by NIPO technology x six-stage
cell and instrument, on the same method and engine as the Australian ledger
(`docs/aus-subsidy-ledger-methodology.md`; CEEPR RC-2026-10, Berit and Reese, November 2026). CEEPR does not cover
Japan, so there is no published figure to reproduce; the CEEPR-scope totals can be set beside its US, Europe, Canada and
Australia figures.

## 1. What is counted

Same rules as the Australian ledger: grants and tax benefits at full value when awarded (certification or grant
decision); loans, guarantees and equity at their below-market part only; production-contingent contracts at what has
been paid; announcements, conditional and cancelled awards excluded; national government only; 2024 USD (JPY at the
annual average rate, FRED AEXJPUS; USD, EUR and GBP JBIC amounts converted to JPY at the year's rates; BEA nonresidential
fixed investment deflator). Two choices specific to Japan:

- **METI economic-security certifications count at their maximum subsidy.** METI certifies each supply-assurance plan
  with a maximum subsidy and pays it from a NEDO-held fund as the plant is built. Certification is the binding award,
  so the maximum is the amount (CEEPR records grants at the award decision). Disbursement is much lower so far: the
  battery fund held JPY 957.8bn at 31 March 2025, about JPY 579bn committed but unpaid (verify).
- **Assets abroad are kept but flagged** (`foreign_asset`): JOGMEC stakes in LNG, oil, coal and mines, and JBIC loans
  to overseas projects. They matter for allied supply but are not support for production in Japan, so every total is
  split domestic / foreign and the CEEPR-scope figures are domestic only.

## 2. Sources

`data/reference/jpn_subsidies/awards_source.csv` (309 awards, researched 2026-11-29 from METI, NEDO, SII, JOGMEC, JBIC
and MOF publications; each row has its source URL and notes):

| Block | Rows | Notes |
|---|---|---|
| METI battery supply-assurance plans (Economic Security Promotion Act) | 47 | Maximum subsidy and certification date from METI's index table; 42 live plans sum to JPY 668.4bn (METI, March 2026: about JPY 671.1bn); 3 cancelled (Denka, Nissan, Resonac). METI's site blocked most plan PDFs, so investment and capacity are often blank |
| FY2021 supplementary battery programme (NRI secretariat, 2022) | 22 | Adoptees only; per-firm amounts never published, so the JPY 100bn budget (cap JPY 15bn a firm) is split evenly (low confidence) |
| Permanent magnets and critical minerals (same law; JOGMEC grants) | 17 | Magnet amounts partly from search snippets (verify) |
| GX supply-chain programme (FY2024-FY2025) | 22 | Selection ceilings: electrolysers and parts, fuel cells, perovskite (Sekisui JPY 157.3bn), wind nacelles, floating foundations, HVDC cable |
| Hard-to-abate process conversion (green steel) | 4 | Nippon Steel x3, JFE |
| Hydrogen and ammonia contracts for difference; hub grant | 8 | CfD amounts confidential; nothing paid through 2025 |
| Strategic Domestic Production tax credit | 1 | FY2024 use: 0 cases, JPY 0 |
| SII grid-battery and electrolyser deployment grants | 95 | Grant decisions FY2021 supplementary to FY2025 |
| JERA strategic buffer LNG | 1 | JPY 26.6bn |
| Green Innovation Fund themes | 10 | R&D budget ceilings (JPY 1.66tn), kept as R&D |
| JOGMEC equity and guarantees; JBIC loans and equity | 82 | Mostly assets abroad; JBIC list is a curated subset |

`scripts/utils/jp_config/classify_awards.py` writes `config/jpn_subsidies/awards.csv`: cells, archetype, CEEPR group,
policy record (`data/reference/industrial_policy/jpn` ids) and subsidy ratio, by first-match rules on programme,
technology and stage notes.

## 3. Subsidy ratios

| Instrument | Ratio | Basis |
|---|---|---|
| Grants, tax credits, paid contracts | 100% | CEEPR |
| JBIC loans and equity | 0% | MOF policy-cost analysis of FILP agencies (FY2021-FY2026): JBIC's main-account policy cost is 0.17-0.84% of the book, but each year's new lending lowers it, so the marginal subsidy is about zero. 0.2-0.8% is a sensitivity |
| JOGMEC equity | 20.7% | Ex-post loss of JPY 80.2bn on JPY 387.0bn across six gas equity deals (MOF briefing 2026-11-17; verify), as a proxy for the return forgone. JOGMEC is outside the policy-cost analysis |
| JOGMEC guarantees | 1% | Placeholder (verify) |
| DBJ, NEXI | 0% | DBJ's policy cost is negative in every year; NEXI premiums follow OECD minimums (no firm-level deals extracted) |

## 4. Results (2018-2025, 2024 USD)

| | Face value | Subsidy value |
|---|---|---|
| Domestic | USD 27.6bn | USD 24.8bn, of which R&D (Green Innovation Fund ceilings) USD 14.2bn |
| Domestic excluding R&D | | **USD 10.6bn** |
| Foreign assets | USD 28.7bn (JBIC loans 23.4, JOGMEC equity 3.3, guarantees 1.9) | USD 0.7bn (JOGMEC equity) |

Domestic subsidy excluding R&D by programme: battery supply-assurance plans USD 4.3bn; green-steel process conversion
USD 2.35bn; GX supply chain USD 1.8bn (perovskite USD 1.0bn); FY2021 battery programme USD 0.8bn; critical-mineral
grants USD 0.33bn; grid-battery deployment grants about USD 0.7bn; strategic buffer LNG USD 0.19bn; magnets USD 0.12bn.
By year: USD 0.9bn (2022), 2.5bn (2023), 4.75bn (2024), 2.4bn (2025). By technology: Batteries USD 6.0bn, Industrial
decarbonisation 2.35bn, Solar 1.1bn, Green Hydrogen 0.4bn.

**CEEPR scope (domestic manufacturing, R&D excluded):** batteries (cells and active materials) USD 4.3bn, battery
components and equipment (separators, binders, electrolyte, foils, dry rooms) USD 0.9bn, rare earths and magnets
USD 0.12bn, wind nacelles USD 15m. For scale, CEEPR's 2018-2025 battery figures are USD 23.2bn for the US and USD 11.5bn
for Europe; Japan's battery support is certified ceilings concentrated in 2023-2025, most of it not yet paid.

## 5. Limitations

- Certified maximums, not payments; GX supply-chain amounts are selection ceilings.
- Hydrogen CfD contract values are confidential; the tax credit has not yet been used.
- Not extracted: GX conversion awards outside steel (chemicals, paper, cement), DBJ and JFC firm-level loans (JFC
  two-step loans for designated projects carry a 1.4-2.6% policy cost), NEXI policies, the 2020-21 reshoring subsidy,
  prefectural support.
- Battery stage labels are inferred for plans whose summaries could not be downloaded; to fill them, save METI's
  `battery_N_x.pdf` plan summaries and rerun the source extraction (see the research notes in the session scratchpad).
- The JOGMEC equity ratio is an ex-post loss rate on gas deals, applied to all JOGMEC equity.

## 6. Run

```
python -I scripts/utils/jp_config/classify_awards.py data/reference/jpn_subsidies/awards_source.csv config/jpn_subsidies
Rscript scripts/52_build_country_subsidies.R --country jpn    # downloads FRED series to data/raw/jpn_subsidies when missing
```
