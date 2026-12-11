# Figure 6: Tariff exposure among trusted and potentially coercive suppliers

## Charts

- `fig06a_trusted_vs_coercive` (version A). Headline: *US tariffs also fall on trusted partners: they face 7-41% tariff restrictiveness in each of 11 clean-energy steps where the US posture keeps the gate open to them.* (QC rewrite; was "...the partners needed to diversify supply ... in 11 key steps") Dumbbell, one row per technology x stage step: TRI on trusted partners (teal) and on potentially coercive suppliers (rose), direct % labels, the audit's 5% "open gate" line, the step's US choice and yard (shape + colour), and the trusted share of 2024 imports in a right-hand column.
  Caption: Tariff restrictiveness on US imports from trusted partners and from potentially coercive suppliers, in 11 supply-chain steps where the US strategic choice relies on partners or open access (Aug 2026 observed + AD/CVD).
  Source: NEIS Center analysis of US Census imports and calculated duties (via Trade War Tracker, M. Waugh), Federal Register AD/CVD orders, and the OSI strategic position table (USA, 2026-12-05).
- `fig06b_trusted_china_nonaligned` (version B). Headline: *China faces the most restrictive US tariffs in 9 of 11 steps, but trusted partners pay more than non-aligned suppliers in 3.* Same rows; dots for trusted partners, China and non-aligned suppliers, with the three values in labelled columns on the right.
  Caption: Tariff restrictiveness on US imports from trusted partners, China and non-aligned suppliers in the same 11 steps (Aug 2026 observed + AD/CVD).
  Source: as 6a.

## Finding

- In all 11 steps the trusted-partner TRI is above the audit's 5% open line (7.2% to 41.3%). Potentially coercive suppliers pay more in 10 of 11 (median ratio 2.5x): US tariffs do discriminate against adversaries, but they are not confined to them. Exceptions: Electric grid refining (trusted 41.3% vs coercive 41.9%, effectively no discrimination) and Wind refining (trusted 19.7% vs coercive 16.4%, trusted pay more).
- 6b: China pays the highest TRI of the three groups in 9 of 11 steps. Trusted partners pay more than non-aligned suppliers in 3 steps (grid refining 41% vs 12%, wind assembly 22% vs 17%, wind components 15% vs 13%) and about the same in grid assembly (12% vs 12%); so in several steps being in the trusted network buys no tariff advantage over non-aligned suppliers.
- Why it matters: these are steps where the 2026-12-05 US posture wants trusted supply open (Preserve, Partner; Watch = open to all; Secure in batteries refining = closed to coercive, open to trusted). The protection structure therefore works against the stated objective of building diversified allied capacity in those steps, which is the paper's Section 4 argument. It does not show that every tariff on partners is unjustified (e.g. trade remedies, national-security metals duties set for other reasons).
- Effect on the framework: **reinforces** the paper's argument that current US fences are not set by yard/objective; **qualifies** it in that the trusted-partner TRI is mostly an artefact of broad measures (Section 232 metals duties carry 81-99% of the trusted-partner TRI squared in Wind, Solar and Grid assembly and Batteries refining, per the explainer's 07_why_allies_pay.csv), not of tariffs aimed at partners.
- Strongest example: Wind assembly, a Preserve / medium-yard step where trusted partners supply 30% of 2024 imports and pay a 21.8% TRI (34.0% at the Dec 4 2026 statutory snapshot), with 99% of that from Section 232.

## Method

- Input: `outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` (explainer build; build_info: data month 2026-08, snapshot 2026-12-04, tri commit a9063f35, open 5 / high 15). TRI columns `tri_trusted`, `tri_coercive`, `tri_china`, `tri_nonaligned` = scripts/28 headline measure `collected_2026-08_adcvd`: Census calculated duty for August 2026 + AD/CVD deposits in force 3 Nov 2026 (all-others / country-wide rates, line cap 100%), 2024 import weights, Waugh TRI (uniform tariff with the same welfare cost).
- Tariff vintage: **Aug 2026 observed + AD/CVD only**. The `*_dec4` statutory snapshot columns are not plotted (no mixing); they are quoted as a sensitivity in caveats.
- Supplier groups: the posture engine's `sp_coercive_pairs()` rule (docs/us_trade_restrictiveness.md): coercive = China, Hong Kong, Macao, Russia and the China-leaning UN-voting bloc; trusted = the US-leaning bloc (OSI trusted network); non-aligned = the rest (Mexico, Taiwan, India among them). China is a subset of coercive in 6a.
- Posture: USA rows of the canonical `posture_outputs/strategic_position_tbl.rds` (2026-12-05 rebuild) joined on tech x stage (see notes/fig07.md for the diff against the audit's posture).
- Row rule (fixed before plotting, `F06_ROWS` in R/fig06_tariff_exposure.R): the SPEC's ten candidate steps (Batteries refining/components/assembly, Solar components/assembly, Wind components/assembly, Grid refining/assembly, Nuclear components) plus Wind refining, the only other Partner-choice step with non-thin imports. Deployment cells are excluded because they are scored on the same HS6 basket as Assembly (would repeat a row). Rows sorted by trusted TRI. No row selected or dropped on its value.
- Trusted share of 2024 imports (6a right column) = `w_total` Trusted / All suppliers from `tri_outputs/us_trade_restrictiveness_cells.rds` for the same measure.
- Code: R/fig06_tariff_exposure.R (pure), scripts/lib_fig67.R (shared IO for 6 and 7), scripts/06_partner_tariff_exposure.R.

## Caveats

- TRI is a welfare-equivalent uniform tariff; it is not a statutory rate, collected duties, a consumer-price effect, an effective rate of protection or pass-through.
- Fixed 2024 import weights: goods already priced out of trade by 2025-26 tariffs keep their 2024 weight; lines with no Aug 2026 trade take their partner's HS8/HS6 rate.
- AD/CVD at all-others / country-wide deposit rates; company-specific rates and circumvention rulings are not seen.
- Most trusted-partner TRI in several steps comes from Section 232 metals duties (a national-security instrument applied to all origins); readers should not infer the tariffs target partners.
- Non-aligned is a heterogeneous residual (includes USMCA partner Mexico, whose qualifying goods enter duty-free) and must not be read as coercive or as partners.
- The coercive group can pay more than China alone (Solar assembly: coercive 63.7% vs China 44.0%) because it includes other bloc members subject to AD/CVD; values are not additive across panels.
- Dec 4 2026 statutory snapshot raises trusted values in four of the 11 rows (Solar components 8.3 -> 12.0%, Solar assembly 18.5 -> 27.6%, Wind assembly 21.8 -> 34.0%, Grid assembly 12.1 -> 18.6%); the observed August values are the conservative choice.

## Discrepancies

- Posture: Batteries refining is Secure / small yard in the 2026-12-05 posture but Catch Up / medium yard in the audit build (Nov 2026). The chart shows the current posture; TRI values are unchanged.
- SPEC lists Battery refining as a partnership/diversification candidate; in the current OSI posture it is a Secure (small yard) step, i.e. a security rationale with an open gate for trusted producers. Kept, labelled Secure.
- Grid refining and Solar components are Watch (large yard) in OSI: the rationale is affordable access (open to all), not partnership specifically.

## QC

- `scripts/lib_fig67.R` asserts that the audit's `tri_all/trusted/coercive/china/nonaligned` equal the scripts/28 TRI cells (`collected_2026-08_adcvd`) for every cell (max abs diff < 1e-6, no NA mismatch); the run passes.
- Every % label is `sprintf("%.0f%%", value)` of the plotted column in figures/data/fig06a_*.csv / fig06b_*.csv; the 11 rows were checked by hand against 05_yards_fences_audit.csv (e.g. Wind assembly 21.78 / 42.48, Solar assembly 18.50 / 63.67, Grid refining 41.28 / 41.92).
- Headline counts (7-41%, 10 of 11, 9 of 11, 3) are computed in the script from the plotted table, not typed.
- Visual check of both grounds at 6.5 in: no overlaps; close pairs (grid refining 41/42) labelled on opposite sides.
- PDFs: Edge headless timed out under contention from parallel runs; only fig06a (white) PDF was written. PNG/SVG complete; rerun scripts/06 without YF_SKIP_PDF when idle.

## Status

Requires targeted validation (Section 232 attribution per row and the Dec 4 sensitivity should be confirmed by the trade team before publication; the numbers themselves reproduce the published explainer).

## Placement

Section 4: How far is this from what the United States already does? 6a in the main text; 6b as a companion or appendix panel.

## QC review

Independent reviewer, 2026-12-09. Own one-off R (not the builder's functions) re-read the audit CSV, the canonical posture rds and the scripts/28 TRI cells and recomputed every number.

Checked:
- Audit input: the repo copy of 05_yards_fences_audit.csv and the tri-worktree copy (later commit, extra pb/ph columns, same build_info) agree on every TRI column, verdict4, choice and yard for all 54 cells. Same vintage.
- All 11 plotted rows, trusted/coercive/China/non-aligned values, and the trusted import shares (17-83%) match figures/data/fig06a/b CSVs.
- Headline counts reproduce: trusted 7.2-41.3%; coercive > trusted in 10 of 11; median coercive/trusted ratio 2.45; China highest of the three groups in 9 of 11; trusted > non-aligned in 3 (grid refining, wind assembly, wind components).
- Section 232 shares (audit_s232_tri_sq_share_trusted in 07_why_allies_pay.csv): Wind assembly 0.988, Solar assembly 0.952, Batteries refining 0.950, Grid assembly 0.814. Matches "81-99%". Dec 4 values for the four rows match the *_dec4 columns. Not plotted, so no vintage mixing.
- Definitions spot-checked against source: tri_posture_verdict() in R/strategic_position/trade_restrictiveness.R (missing trusted TRI set to 0 for gate choices; Secure test thresholds) and the TRI measure name collected_2026-08_adcvd in the scripts/28 cells.
- Selection honesty: the rows are the SPEC's ten candidates plus Wind refining. Leaving out other open-gate clean-energy steps does not flatter the claim. EV components (12%), EV assembly (14%), grid components (20%) and solar refining (20%) also tax trusted partners. Trusted TRI under 5% occurs mainly in fossil and mineral extraction and refining. The old note said "Rows: steps whose US choice wants trusted supply open", which read as an exhaustive set.
- Visual: both grounds of 6a and 6b at 6.5 in. No clipping or overlaps. Labels are at least 7 pt. Colours follow YF_GROUP. Shape and column-header redundancy is present. Blue-ground contrast is fine.

Changed:
- 6a headline. It was "US tariffs also fall on the partners needed to diversify supply ... in 11 key steps". "Needed to diversify supply" is not shown by the data, and two rows are Watch (open to all) rather than partnership. It is now "US tariffs also fall on trusted partners: they face 7-41% tariff restrictiveness in each of 11 clean-energy steps where the US posture keeps the gate open to them".
- Note on both charts: states the actual row rule and the range for the open-gate clean-energy steps not shown (computed in the script, with an assertion).
- PDFs: the scripts' Edge step times out at 60 s under machine contention (168 Edge processes). Missing PDFs were printed from the final SVGs with the same Edge recipe and a longer timeout, using a one-off outside the repo. The meta JSON `files` lists only the PDFs that existed at render time.

Not changed (left for the author): whether to cite August observed or Dec 4 statutory. Also the coercive > China anomaly (Solar assembly 64% vs 44%), whose drivers have not been identified.
