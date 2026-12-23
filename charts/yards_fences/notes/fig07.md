# Figure 7: Strategic priorities versus actual tariff policy (a TARIFF alignment audit)

## Charts

- `fig07a_tariff_alignment` (version A, publication, two panels). Headline: *On a provisional test, US tariffs match the posture's tariff fence in only 12 of 46 assessed steps; 17 tax trusted partners and 15 exceed the low fence of the large yard.* (QC rewrite) Identical 9 technology rows x 6 stage columns. A: US strategic posture (yard fill + choice label; corner mark where a sensitive layer inside the step sits in another yard). B: provisional verdict from the audit's classification (colour + glyph), with the TRI the verdict test reads.
  Caption: Tariff alignment audit: US strategic posture and the provisional verdict on observed tariff restrictiveness, 46 assessed technology x stage steps.
  Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).
- `fig07b_tariff_alignment_appendix` (version B, appendix, 9 in wide, four panels). Headline: *Tariff alignment audit, full detail: posture, tariff restrictiveness on trusted and potentially coercive suppliers, and the provisional verdict.* A posture; B TRI on trusted partners; C TRI on potentially coercive suppliers (sequential scale capped at 50%, values printed; "none" = no imports from that group); D verdict.
- `fig07c_tariff_alignment_compact` (version C, compact standalone). Headline: *Tariff alignment audit: 12 of 46 assessed US supply-chain steps are aligned with the posture's tariff fence.* Verdict heatmap + a stacked count bar (12 / 17 / 15 / 2 with shares).
- `fig07d_tariff_exposure_by_yard` (version D, descriptive alternative, no verdict). Headline: *Without a verdict: trusted partners pay a median TRI of 12% in the medium yard and 1% in the large yard, but large-yard components and assembly pay 11%.* (QC rewrite; the old title read a stage-composition effect as a yard effect) One dot per step by yard, trusted and coercive panels, medians over producing steps (Deployment hollow and excluded), the two small-yard steps labelled by name.

All four: TRI = Aug 2026 observed (Census calculated duty) + AD/CVD in force 3 Nov 2026, 2024 import weights. Verdicts labelled PROVISIONAL on the chart.

## Finding

- Of 46 assessed US technology x stage steps (cells with traded goods and a posture), **12 (26%) are aligned**, **17 (37%) tax trusted partners** where the posture keeps the gate open to them (17 of the 22 Preserve / Catch Up / Partner / Accelerate cells), **15 (33%) carry a tariff fence above** the low fence that Watch (large yard) implies (15 of 22 Watch cells), and **2 (4%) fall below** (EV refining: Secure, rare-earth oxides and metals, coercive suppliers pay 3%; Batteries refining: Secure, coercive suppliers pay 43% but trusted partners 21%, so the Secure test fails on the trusted side).
- In 14 of the 15 "above" Watch cells trusted partners also pay 5% or more; only Grid extraction (trusted 0%, coercive 25%) is above because of tariffs on coercive suppliers alone. So the dominant misalignment in both categories is the same thing: broad tariffs that also fall on trusted partners (mostly Section 232 metals duties, per docs/us_trade_restrictiveness.md).
- Trade-weighted, with each HS6 code counted once (equal split across the producing-stage cells it sits in, Deployment excluded): 46% of assessed basket imports are in aligned cells, 46% in cells that tax trusted partners, 6.5% above, 1.1% below. The aligned share is large because fossil and mineral extraction/refining (big import values, near-zero tariffs) is aligned. The split is attribution-sensitive: assigning shared Assembly/Deployment codes to Deployment moves "taxes trusted partners" to 15% and "above" to 38%. Report cell counts as the headline; trade weights only with this caveat.
- Descriptive alternative (7d): without any recommended fence, large-yard steps are more open to trusted partners than medium-yard steps (median 1% vs 12%), as the framework would want, but that median is pulled down by 8 extraction/refining steps at 0-1%; the large-yard component and assembly steps carry a median of 11% on trusted partners (n = 4), close to the medium yard. Across all cells, potentially coercive suppliers face a higher TRI than trusted partners in 38 of the 43 cells where both are measured: the tariffs discriminate, but from a high base for partners too. Coercive suppliers pay medians of 35% (medium) and 27% (large). The two small-yard steps diverge: EV refining 4% trusted / 3% coercive (no tariff fence on the security step), Batteries refining 21% / 43%.
- Effect on the framework: **qualifies**. It supports the paper's claim that US tariffs are not consistently aligned with the strategic objectives, but the normative verdicts inherit OSI's rule that fence height follows the yard/choice, which the paper itself now relaxes; and tariffs are one fence type (EV refining's "missing" tariff fence may be covered by other tools). The descriptive view (7d) is the more defensible main-text claim: the US protects medium- and large-yard manufactured goods from trusted partners at similar levels, and leaves its one clear security step (EV refining) without a tariff fence.
- Strongest example: Wind (Partner refining; Preserve components and assembly): trusted partners pay 15-22% in every producing step the posture wants open to them.

## Method

- Audit: `outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` (explainer build, snapshot 2026-12-04, tri commit a9063f35). TRI values reproduce `tri_outputs/us_trade_restrictiveness_cells.rds` measure `collected_2026-08_adcvd` exactly (asserted).
- **Classification logic (unchanged, sourced, not copied):** `tri_posture_verdict()` in R/strategic_position/trade_restrictiveness.R, thresholds from config/us_trade_restrictiveness.yml (open 5, high 15):
  - Secure: "In line" if coercive TRI >= 15 and trusted TRI < 5; "No tariff fence" if coercive TRI < 5 (or missing); otherwise "Partial fence".
  - Watch: "In line" if all-supplier TRI < 5, else "Fence above recommendation".
  - Preserve, Catch Up, Partner, Accelerate: "In line" if trusted TRI < 5 (missing trusted = 0), else "Taxes trusted partners".
  - `tfe_verdict4()` (R/trade_fence_explainer/explainer_data.R) maps to four categories: In line -> Aligned; Taxes trusted partners; Fence above recommendation; No tariff fence + Partial fence -> Fence below recommendation / missing.
  - Only cells with traded goods (`in_basket`) get a verdict; cells with no posture are "Not assessed".
- **The assumption behind the verdict:** the recommended tariff fence is not an independent judgement; it is read off the strategic choice, which OSI derives from the yard (fence follows the yard: Secure = high fence on coercive suppliers, Compete choices = open gate for trusted, Watch = low fence for all; policy_design.R `ppd_read_check()` enforces it). The paper now separates yard placement from intervention intensity, so every verdict here is labelled PROVISIONAL and 7d gives the descriptive alternative.
- **Posture re-join (documented, not a rewrite):** the audit's posture columns come from the Nov 2026 explainer build. The canonical posture is the 2026-12-05 `strategic_position_tbl.rds`. `f67_current_audit()` keeps the audit's TRI values (one vintage) and its own verdict as `verdict4_audit`, joins the current USA posture, and re-runs the same two functions with the same thresholds. Both verdict sets are in figures/data/fig07a_tariff_alignment.csv (`verdict4`, `verdict4_audit`, `verdict_changed`).
- USA posture differences, audit build vs 2026-12-05 (data/processed/fig07_posture_diff_usa.csv), in assessed cells:
  - Batteries refining: compete / Catch Up / moderate / medium -> secure / Secure / high / small (verdict Taxes trusted partners -> Fence below / missing, "Partial fence").
  - Electric grid components: deploy / Watch / low / large -> compete / Preserve / moderate / medium (verdict Fence above -> Taxes trusted partners).
  - Catch Up -> Preserve, same yard and verdict test: Grid assembly, Nuclear components, Nuclear assembly, Gas assembly, Oil assembly.
  - Outside the audit's assessed cells: Recovery cells blank in the audit are `not_assessed` in the table (coding only); Geothermal deployment is now Watch / large (no traded-goods basket, so no verdict).
  - Net effect on counts: Aligned 12 -> 12, Taxes trusted 17 -> 17, Above 16 -> 15, Below 1 -> 2.
- Summary counts: cells with a verdict, 46 (= the audit's assessed set). Shares = count / 46.
- Trade weights: `tfe_dollar_weighted()` (the explainer's own function) on `tri_outputs/us_trade_restrictiveness_goods.rds` and the HS6 master basket, run for the current verdicts and the audit verdicts; with the audit verdicts it reproduces the explainer's 06_dollar_weighted_misalignment.csv to the dollar (asserted). Bases: gross, gross_no_deployment, dedup_equal_split (headline), dedup_deployment (sensitivity). Table in data/processed/fig07_dollar_weighted.csv.
- Threshold sensitivity (open line; high fixed at 15): 5% -> 12 / 17 / 15 / 2; 10% -> 16 / 13 / 15 / 2; 15% -> 25 / 8 / 11 / 2 (data/processed/fig07_threshold_sensitivity.csv).
- Dec 4 2026 statutory snapshot with the current posture gives the same counts as August observed (12 / 17 / 15 / 2); not plotted (no vintage mixing).
- 7d: one observation per producing step (Deployment excluded from medians, drawn hollow), unweighted medians; small yard (2 steps) labelled instead of a median.
- Code: R/fig06_tariff_exposure.R (shared prep `f67_*`), R/fig07_tariff_alignment.R (pure builders), scripts/lib_fig67.R, scripts/07_tariff_alignment.R.

## Caveats

- Verdicts are provisional: the recommended fence is derived from yard/choice by rule, not from a minimum-effective-intervention judgement.
- This is a TARIFF alignment audit, not an industrial-policy alignment assessment. Tariffs are one fence type: export controls, investment screening, procurement rules, cybersecurity requirements and bans can fence where TRI is low, and a "missing" tariff fence may be appropriate (EV refining).
- TRI is not a statutory rate, collected duty, consumer-price effect, effective rate of protection or pass-through.
- Thresholds 5% and 15% are audit config values; the taxes-trusted count falls from 17 to 13 at a 10% open line.
- Deployment cells repeat the Assembly basket (same goods), so 9 Deployment verdicts are not independent observations; cell counts include them as the audit does, trade-weighted totals do not double count.
- Watch "above" verdicts use all-supplier TRI, which mixes tariffs on coercive suppliers into a test the framework writes as "open to all"; 14 of 15 are also above 5% for trusted partners.
- The audit's own `verdict_reason` for "Partial fence" reads "Coercive suppliers pay X%, below the high band" even when the coercive TRI is above the high band and the failure is on the trusted side (Batteries refining, 43%). The chart footnote (†) states the correct reason; the function is not changed.
- Trade-weighted shares depend on how shared HS6 codes are attributed (see Finding).

## Discrepancies

- Posture vintage: the published explainer audit (Nov 2026) and this figure (2026-12-05 posture) differ in two verdicts (Batteries refining, Grid components); the explainer's 05b_verdict_summary.csv shows 12 / 17 / 16 / 1, this figure 12 / 17 / 15 / 2.
- Paper vs OSI: the paper treats fence height as separate from yard; OSI's audit derives the expected tariff fence from the yard. Recorded, not resolved.
- Grid: OSI places Grid refining and extraction in the large yard (Watch); a paper reading of "security-sensitive grid controls" would sit in a small yard at component/layer level, which this tech x stage audit cannot see (corner marks flag cells where a layer sits in another yard).
- Battery components vs deployment: components are Preserve (medium), deployment Accelerate (medium by OSI mapping); both tax trusted partners (7% and 9%).

## QC

- TRI columns asserted equal to the scripts/28 cells for all supplier groups (max abs diff ~5e-14, no NA mismatch).
- Dollar-weighted function reproduces the published explainer table with the audit verdicts (max abs diff < $1, asserted).
- Counts in headlines/captions computed from `f67_verdict_counts()`; with the audit posture they reproduce 05b_verdict_summary.csv (12 / 17 / 16 / 1).
- Panel values are `sprintf("%.0f")` of plotted columns in figures/data/fig07*.csv; spot-checked Solar deployment 39% (all suppliers, Watch), Gas assembly 33% (trusted, Preserve), Batteries refining 43% (coercive, Secure).
- Visual check of all four charts on both grounds at publication size (6.5 in; 7b at 9 in). 7a is 10.6 in tall: a full-page exhibit.
- PDFs: the Edge headless step timed out under contention from parallel figure runs; only fig07a (both grounds) and fig06a (white) PDFs were written on the last full run. PNG and SVG are complete; rerun `scripts/07_tariff_alignment.R` (and 06) without YF_SKIP_PDF when the machine is idle.

## Status

- 7a, 7c: Requires targeted validation (provisional normative verdict; needs sign-off on the fence-follows-yard assumption and thresholds).
- 7b: Requires targeted validation (appendix).
- 7d: Requires targeted validation; recommended over 7a/7c as the main-text claim if the paper wants to avoid the normative verdict.

## Placement

Section 4: How far is this from what the United States already does? 7a (or 7d) in the main text as a complement to Figure 6; 7c as a compact standalone; 7b in the analytical appendix.

## QC review

Independent reviewer, 2026-12-09. Own one-off R re-implemented the verdict rule from the docs text, not by sourcing tri_posture_verdict(). It was applied to the audit TRI joined to the USA rows of the canonical 2026-12-05 strategic_position_tbl.rds (66 rows, no duplicate keys).

Checked:
- Counts: Aligned 12, Taxes trusted 17, Above 15, Below/missing 2, of 46. These match figures/data/fig07a with zero cell-level verdict mismatches. 17 of the 22 gate-choice cells and 15 of the 22 Watch cells are misaligned. 14 of the 15 "above" cells also charge trusted partners at least 5%; the exception is Grid extraction (trusted 0, coercive 25, all 12.4). Below: EV refining (coercive 2.9) and Batteries refining (trusted 21.3, coercive 42.9).
- Posture diff: 7 assessed cells changed (Batteries refining, Grid components, and Catch Up -> Preserve for Grid assembly, Nuclear components, Nuclear assembly, Gas assembly and Oil assembly). Recovery recoding and Geothermal deployment are outside the assessed set. All are as documented. The published audit reproduces 12/17/16/1 (05b_verdict_summary.csv).
- Coercive > trusted in 38 of 43 cells where both are measured. 7d: large yard n = 15 producing steps, median trusted 1.1%, median coercive 27.0%, 7 of 15 at 5% or more. 11 of the 15 are extraction or refining, and 8 of those 11 are at 0-1.1%. Large-yard components and assembly (n = 4) have a median of 10.5%. Medium yard n = 20, median 12.0% trusted and 35.4% coercive. All Watch cells are large yard (now asserted in the script).
- Audit copies: the repo and tri-worktree copies agree on every TRI and verdict field.
- Definitions spot-checked in the source: tri_posture_verdict() (Watch tests tri_all; gate choices treat missing trusted TRI as 0) and the tfe_verdict4() mapping as described.
- Methodology: "none" (no imports from a group) stays missing, not 0. Choice and yard are ordinal and drawn as categories. There is one tariff vintage. Deployment repeats the Assembly basket; it is counted in cell counts as the audit does, which the notes disclose, and kept out of trade-weighted totals and 7d medians.

Changed:
- 7a headline. It was "US tariffs line up with the strategic posture in only 12 of 46 ...; most misalignment taxes trusted partners or fences large-yard goods", a normative claim with no qualifier. It is now "On a provisional test, US tariffs match the posture's tariff fence in only 12 of 46 assessed steps; 17 tax trusted partners and 15 exceed the low fence of the large yard".
- 7d headline. It was "large-yard steps are more open to trusted partners (median 1% vs 12%), but 7 of 15 still exceed 5%; coercive ... 27% / 35%" (four lines). That read a stage-composition effect as a yard effect. It is now "trusted partners pay a median TRI of 12% in the medium yard and 1% in the large yard, but large-yard components and assembly pay 11%".
- 7b panels B/C: cells with no traded goods were labelled "n/a", which contradicts the footnote ("n/a = no posture, – = no traded goods"). They now read "–" (R/fig07_tariff_alignment.R, f07_panel_tri).
- PDFs: same as Figure 6. The scripts' 60 s Edge timeout failed under contention, so the missing PDFs were printed from the final SVGs with the same recipe and a longer timeout.

Not changed / open: 7a is a full-page exhibit (10.6 in). The audit's verdict_reason text for "Partial fence" is wrong for Batteries refining; the footnote corrects it and the shared function is untouched. Trade-weighted shares are attribution-sensitive, so cell counts are recommended.
