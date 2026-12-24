# C. Occupational profile of automotive manufacturing

**What is shown.**
- C1/C2: occupational composition by SOC major group and selected detailed occupations, OEWS May 2025: autos (3361-3363) vs advanced-manufacturing comparators and cross-industry.
- C3: engineering (SOC 17-2, 17-3), STEM (15-, 17-, 19-1/2/4), production (51-) and maintenance (49-) shares. ACS INDP 3570 (= NAICS 3361-3363) vs manufacturing industries, 2023-24.
- C4: location quotients of ACS occupations, autos vs all manufacturing.
- C5: employment-weighted O*NET 31.1 knowledge importance (IM) for six elements, plus job zone.
- C6: ACS 2005-2024 history, kept within OCC code windows. Windows are mapped via `acs_occ_soc.csv` and not spliced.
- C7/E: occupational relatedness. C8: for each capability, the auto share of each of its top-scored occupations (`C8_signature_occupations_auto_share.csv`), one row per occupation; no employment is summed to a capability.
- `capability_occupation_validation.csv`: validation of the scored concordance in `tables/capability_concordances_scored.csv`.

**Sources and indicators.** bls_oews `oews.employment`; acs_pums_ind_occ `acs_indocc.employment`; onet_db (Knowledge 2.C, Skills 2.A/2.B, Work Activities 4.A; IM scale; job zones).

**Method.** Profiles use `cs_industry_profiles`. Relatedness uses cosine similarity:
- `occupational_composition`: OEWS, 8 sectors, 128 common SOC broad groups.
- `occupational_composition_acs`: ACS 2023, 405 OCCP codes, 21 sectors.
- `onet_knowledge_profile`: ACS-weighted, 109 elements z-scored across sectors, 21 sectors.

Sector mappings are in `relatedness_sectors_<method>.csv`. ACS cannot represent batteries, motors_generators, semiconductors, industrial_machinery, hvac_commercial_machinery or general_machinery. ACS gives the three auto sectors one shared vector, so no within-auto pairs. Occupation scores per capability are the mean IM z-score over the capability's named O*NET elements, used only to rank each capability's signature occupations (top 15 kept; `mapping_quality = inferred`). They are a ranking heuristic, not a capability score, and are never added across capabilities.

**Descriptive results.**
- In INDP 3570, engineering is 12.0% (all manufacturing 9.4%), STEM 17.5% (15.9%) and production 42.8% (35.6%).
- Engineering share in 3570 rose from 8.1% (2005) to 12.2% (2024). Production fell from 52.3% to 41.9%. The 2017->2019 step spans a code break.
- OEWS production LQ vs cross-industry: 12.7 (336100), 11.2 (336300).
- Validation: curated SOC codes in the top 15, mean 41%. In the median capability, the median curated code sits at the 97th percentile of scores. 6 of 56 capabilities have no overlap (rebuilt 2026-12-23; CAP-PRO-010, mineral extraction, is new and is one of the 6; the 8 grid capabilities are left out).
- Transferability (C8): see the occupation-level table; most top-scored occupations have an auto share far below their share in production-specific occupations. Unpublished cells are left out, not set to 0.

Code lists and labels: `config/capability_space/technologies/auto/occupations.yml`. The grid pilot (`--technology=grid`) writes to `diagnostics/grid/C_occupational_profile`.

**Caveats.**
- OEWS cells are suppressed. O*NET coverage is 67% for 336400.
- OEWS-vs-ACS relatedness ranks rest on only 5 common sectors (rho 0.7 for auto_parts, 0.9 for auto_vehicles after the 2026-12-21 OEWS phase C refresh; -0.5 before), so they are unstable.
- STEM excludes most managers.

**What this does not show.**
- Employment is not capability. Occupational counts do not capture tacit, organizational or firm-specific capabilities.
- O*NET profiles are national occupation averages, not plant-level skills.
- Relatedness is potential overlap, not the feasibility of moving workers.
- Time series do not show causation.
- Nothing here supports a policy conclusion.
