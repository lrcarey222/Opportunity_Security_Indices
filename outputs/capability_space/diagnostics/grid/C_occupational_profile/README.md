# C. Occupational profile of grid equipment manufacturing (pilot 2)

Built by `Rscript scripts/capability_space/diag_occupations.R --technology=grid`. The code lists and labels are in `config/capability_space/technologies/grid/occupations.yml`. Same methods as the auto pilot (`../../C_occupational_profile/README.md`). Descriptive only.

**Coverage: read this first.** No occupational source isolates grid equipment.
- OEWS 335300 = NAICS 3353 (transformers, motors and generators, switchgear, relays and industrial controls). OEWS 335900 = NAICS 3359 (batteries, wire and cable, wiring devices, other). Both have detailed SOC (335900 since the 2026-12-21 phase C pull: 87 of 200 cells published).
- ACS has only INDP 3490 = NAICS 3351+3353+3359, which adds lighting. It is a **proxy**, flagged on every chart. Grid activities in other industries (electrical steel 331110, porcelain insulators 327110, test instruments 334515) are not covered.
- C8 uses NAICS 3353 only as the focal industry (`focal_share`). That misses the grid products in 3359.

**What is shown.**
- C1: SOC major groups by OEWS industry; 335300 and 335900 marked '>'.
- C2: selected detailed occupations in 335300 and 335900 vs comparators. Includes 17-2071, 17-2072, 17-3023, 51-2021 and 51-2028. Also 51-2092, which is suppressed in every industry shown.
- C3: engineering, STEM, production and maintenance shares, with INDP 3490 highlighted.
- C4 (`C4_grid_proxy_occupation_location_quotients.csv`): ACS location quotients, INDP 3490 vs all manufacturing. Columns are `emp_focal`, `share_focal` and `sample_n_focal`.
- C5: O*NET knowledge and job zone, weighted by employment.
- C6: ACS history 2005-2024 for INDP 3490, with autos, electronic components, instruments and all manufacturing as comparators.
- C7 / `../E_relatedness/`: occupational relatedness of `grid_equipment`, by three methods that are never combined. The all-pairs tables are the same as the auto run's; only `occupations_method_agreement.csv` and C7 are grid-specific.
- C8 (`C8_signature_occupations_focal_share.csv`): for the capabilities named in `grid_activities.yml`, the NAICS 3353 share of each top-scored occupation. One row per occupation; nothing is summed to a capability.
- `capability_occupation_validation.csv`: validation of the scored concordance, limited to grid capabilities.

**Descriptive results (2026-12-22 build).**
- OEWS May 2025: production is 49.9% of employment in 335300 and 50.9% in 335900 (LQ vs all industries 9.1 and 9.2). Architecture and engineering is 12.5% and 10.7%.
- 51-2028 (electrical, electronic and electromechanical assemblers, except coil winders) is 19.4% of 335300 employment and 15.7% of 335900. Coil winders (51-2021) are 3.0% and 0.6%. Electrical engineers (17-2071) are 3.4% and 1.6%.
- ACS 2023-24, INDP 3490 vs all manufacturing: engineering 12.9% vs 9.4%; STEM 18.5% vs 15.9%; production 34.9% vs 35.6%; maintenance 4.7% vs 4.5%.
- C4: the occupations most concentrated in INDP 3490 are electrical/electronic assemblers (LQ 14.1), electrical and electronics engineers (3.7), EE technicians (3.6) and electricians (3.4).
- C6, INDP 3490: engineering share 10.3% (2005) to 12.8% (2024); production 41.7% to 34.2%. The series crosses code breaks in 2010, 2012 and 2018, so compare within windows.
- Relatedness of grid_equipment:
  - OEWS: closest to electronic_components (0.80) and instruments_controls (0.79).
  - ACS: appliances (0.91), instruments (0.76), electronic components (0.73).
  - O*NET profiles: computers_datacenter (0.58), rail_equipment (0.57), instruments (0.56).
  - Rank agreement: rho 0.8 for OEWS vs each ACS method (only 5 common sectors); 0.47 for ACS vs O*NET (18 sectors).
- Validation: 34 of the 38 grid capabilities have scored occupations. The other 4 are manifestations with no O*NET elements: CAP-DES-003-grid-inverter, CAP-DES-011-sf6-free, CAP-PRO-007-transformer-core and CAP-PRO-012-goes. On average, 36% of curated SOC codes are in the top 15, and the median curated code sits at the 96th percentile. 5 capabilities have no overlap.
- C8: NAICS 3353 is 0.10% of all OEWS employment. Among top-scored occupations with published cells, its share ranges from 0.02% to 2.7% (electrical engineers). 234 of 421 occupation rows are NA because the 3353 cell is suppressed.

**What this does not show.** Employment is not capability. O*NET ratings are national occupation averages. Relatedness shows potential overlap, not whether workers can move. Nothing here supports a policy conclusion.
