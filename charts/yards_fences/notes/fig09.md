# Figure 9 - Industrial capabilities evolve over time (exploratory)

Script: `scripts/09_competitiveness_history.R`; pure functions: `R/fig09_capabilities_history.R`.

## Charts

| id | version | headline | status |
|---|---|---|---|
| `fig09a_export_share_history` | A | Export leadership in clean-energy equipment changed hands within two decades | Exploratory or follow-up research |
| `fig09b_top_exporters` | B | Japan topped all four products in 1995, two of them narrowly; China tops all four in 2024 | Exploratory or follow-up research |

**9A caption.** Share of world exports of four products, 1995-2024, for the same five economies in every panel (US,
China, Japan, Korea, Germany); panels have their own y scales. Japan supplied about a third of world exports of solar
cells and modules and over half of rechargeable-battery exports around 2000; by 2024 China held roughly half of both and
Japan about 4%. The US share fell sharply in solar (13% in 1995 to 3%) and fell in transformers (2.3% to 0.6%) and
static converters (10% to 6%); in batteries it was roughly flat (5.6% to 4.6%).

**9B caption.** The three largest exporters of each product in 1995, 2005, 2015 and 2024, with today's OSI supplier
group as a coloured square (US / trusted partner / China / non-aligned; no "other potentially coercive" economy enters
any top three).

Source note (both): Harvard Growth Lab, Atlas of Economic Complexity (HS92, 1995-2024); NEIS analysis.

## Finding

- Japan's export share peaked at 39% in solar cells/modules (2003) and 62% in Li-ion/other rechargeable batteries
  (1997) and fell to about 4% in both by 2024. China rose from 3% and 2% (1995) to 47% and 55% (2024). Japan was the
  largest exporter of all four products in 1995; China is the largest exporter of all four in 2024.
- Leadership also moved among trusted partners: Korea went from ~3% to a 17% peak around 2010 in large transformers and is
  #2 in 2024 (10%), level with Türkiye; Hungary is the #2 battery exporter in 2024 (6%); Vietnam and Malaysia are #2
  and #3 in solar exports in 2024.
- Why it matters: positions that looked secure (Japanese solar and batteries, US solar peaking at 22% in 1998)
  eroded within 10-15 years, so yard and fence assessments built on a single year's trade should be revisited.
- Framework effect: **reinforces** the paper's "reassess over time" argument, with a qualification. The series shows
  that export leadership is not permanent; it does not show that it can be rebuilt by policy, and the most durable
  change in the data is one-directional (towards China) rather than a churn that a lagging country can expect to
  benefit from. The strongest example is batteries (Japan 62% -> 4%, China 2% -> 55%).

## Method

- Inputs (logged with size, mtime and md5 in `data/inputs_used/fig09.csv`):
  - `raw/hs92_country_product_year_6.csv` - Atlas of Economic Complexity HS92 6-digit country x product x year,
    Harvard Dataverse doi:10.7910/DVN/T4CHWJ V18 (released 2026-04-22), 1995-2024, reconciled exporter/importer values in
    current USD. Rows for the four codes are cached in `data/processed/fig09_atlas_extract.rds`, keyed on file size + mtime.
  - `raw/hs92_product_year_6.csv` - Atlas world totals, used only for QC.
  - `processed/coalition_tbl.rds` - canonical coalition table (posture run c1bbb369, 2026-12-05) for supplier groups.
  - `repo/data/reference/energy_hs6_master.csv` - OSI basket note on HS 8541.40 (PV share of HS2022 successors).
  - `raw/comtrade_energy_trade.csv` - Comtrade reporter exports of narrow HS2022/HS2012 codes, coverage QC only.
- Products (HS92 codes, chosen because their definition is continuous 1995-2024 in the Atlas HS92 panel):
  8541.40 photosensitive semiconductor devices incl. PV cells and modules; 8507.80 other accumulators (Li-ion, which
  became 8507.60 in HS2012, plus NiMH etc.); 8504.23 liquid-dielectric transformers > 10 MVA; 8504.40 static converters.
- Share of world exports = exporter's value / sum of all Atlas exporters' values for that HS6 x year (Hong Kong and
  other hubs included in the world total). Ratio of same-year current dollars; no deflator needed for a share.
- Chart A: five fixed economies, every year; a missing Atlas row for a focus economy would be zero, but QC confirms none
  is missing. Chart B: top 3 by share in four snapshot years. Supplier group: US; China; coalition `tier` core/partner =
  trusted; otherwise `bloc == "China-leaning"` = other potentially coercive; else non-aligned. Applied to every year.
- No RCA, production share or real-value series was built: RCA would need a second (total-exports) denominator that adds
  little for the message, and no consistent 1995-2024 production series exists in the repo. The task's suggested
  `atlas_cache/atlas_cells.rds` (Chart of the Day) and the root SITC3 Comtrade rds were not needed: the raw Atlas HS92
  file is the same source at full 6-digit detail, and SITC3 has no clean code for PV, Li-ion or large transformers.

## Caveats

- Exports measure where goods ship from, not engineering capability, firm ownership or learning. Foreign-owned plants
  count for the host economy (Korean-owned battery plants in Hungary/Poland, Chinese-owned solar plants in Southeast
  Asia); that ownership context is not measured by these data.
- HS92 codes are broader than the technologies: 8541.40 includes LEDs and photodiodes (PV was 76% of its HS2022
  successors' world exports in 2023 per the OSI basket note); 8507.80 includes NiMH and other accumulators (in the
  1990s NiMH was probably a large part of Japan's share; not separable in HS92); 8504.40 is general-purpose power electronics.
- Value shares are not volume or capacity shares; module prices fell steeply after 2010, so value shares can move
  without volumes moving.
- Re-exports are not removed. Hong Kong's share is small (at most 5.6% in static converters, 4.4% in batteries, 3.4% in solar, 0.3% in transformers).
- 1995 world markets were small (batteries $1.7bn, PV $3.1bn, large transformers $1.0bn vs $104bn, $66bn, $8.8bn in
  2024), so early shares rest on small bases; large transformers are lumpy, project-driven trade (Japan's 1997-98 spike).
- Wind is not shown: HS92 has no wind-turbine code (8502.31 exists from HS1996 and maps back into 8502.30).
- Supplier groups are today's classification applied retroactively. Taiwan is outside the 64-economy network in the
  canonical coalition table (tier none, bloc Nonaligned) and is shown as non-aligned; Vietnam is a network partner
  with a China-leaning UN-vote bloc and is shown as trusted, per the tier rule.

## Discrepancies

- Spec's proposed headline "Today's industrial leaders were not always competitive" is supported for China (all four
  products) and Korea (transformers), but the US is the opposite case: it was a top-3 exporter of solar (1995, 2005)
  and static converters (every snapshot) and is no longer a leader in solar. The data show leadership shifting mostly
  towards China, which is a less comforting lesson than generic churn. The US did lead one product, static converters,
  in 1996-2001 before China overtook it in 2002.
- Taiwan's OSI classification (outside the trusted network) may differ from how the paper treats Taiwan; recorded,
  not changed.
- Coverage QC: 2024 Comtrade reporter exports of Li-ion 8507.60 equal 104% of Atlas world 8507.80 (reporter vs
  reconciled values differ by a few percent); narrow PV 8541.42-43 equal 67% of Atlas 8541.40.

## QC

- World totals: sum of Atlas country rows vs Atlas product-year file, max abs relative difference 0
  (`data/processed/fig09_world_totals_check.csv`).
- Computed shares vs the Atlas `global_market_share` column: max abs difference 0.00005 pp.
- Every focus economy has an Atlas row for every product-year (0 missing).
- Headline/caption numbers (JPN peaks 38.5% 2003 / 62.3% 1997; CHN 2024 47.0% / 55.2%; US 1995 vs 2024 shares) are
  computed in the script from the plotted table and printed at run time; 9B labels are drawn directly from
  `figures/data/fig09b_top_exporters.csv`. The script `stopifnot()`s the first three checks.
- Both grounds inspected at 6.5 in: no clipped or overlapping labels; body text >= 7 pt.

## Status

Exploratory or follow-up research (both charts).

## Placement

9A: section on reassessing yards over time (main-text candidate if the paper wants a historical exhibit). 9B: appendix
or companion table to 9A.

## QC review

Independent reviewer, 2026-12-09.

Checked:
- Re-derived every share from the raw Atlas HS92 file (`raw/hs92_country_product_year_6.csv`) with a separate
  data.table one-off, not the builder's functions. All 600 rows of `figures/data/fig09a_export_share_history.csv`
  match (max abs difference 5e-14 pp; no focus-economy rows missing). All 16 top-3 cells in 9B match the independent
  ranking and shares. Notes and meta numbers confirmed: JPN peaks 38.5% (2003) and 62.3% (1997); CHN 2024 47.0% and
  55.2%; US solar 12.6% in 1995, 22.2% peak in 1998, 3.1% in 2024; US 1995/2024 2.3%/0.6% (transformers),
  10.1%/6.2% (converters), 5.6%/4.6% (batteries); Korea transformers 3.3% in 1995, 16.8% peak in 2010, 9.9% in 2024;
  1995/2024 world totals.
- Supplier groups: checked against `coalition_tbl.rds` (tier/bloc): TWN none/Nonaligned is shown as non-aligned;
  VNM partner/China-leaning is shown as trusted; TUR and MYS are partners. The rule in `fig09_group()` matches the table.
- Methodology: export shares only, labelled as such; production vs trade and capability caveats are present; no
  ordinal or quadrant devices; one vintage (Atlas V18); groups are today's classification applied to past years (disclosed).
- Visual: inspected white and blue PNGs for both charts at 6.5 in. No clipping or overlaps; text >= 7 pt.

Changed:
- 9B headline overclaimed. "Japan led all four products in 1995" rests on leads of 0.09 pp (static converters) and
  0.44 pp (transformers), which are within reconciliation noise and were hidden because both labels read "12%".
  New headline: "Japan topped all four products in 1995, two of them narrowly; China tops all four in 2024". Cells
  where whole-percent rounding would tie now show one decimal (1995 converters, 2015 batteries, 2015 converters,
  2024 transformers). This changes `R/fig09_capabilities_history.R::fig09_plot_leaders` (labels only).
- 9B meta finding was wrong. It said Japan led batteries in 2005 (China did, at 38% vs 30%) and named Thailand and
  Poland as new top-three exporters (neither is in any top-three snapshot cell). Rewritten from the plotted table.
- 9B note now says that the snapshot years hide intermediate leaders (US static converters 1996-2001; Korea
  transformers 2007-12 and 2014). Without this, the four snapshots overstate a simple Japan-to-China story. The
  Findings and Discrepancies sections above now say the same.
- Corrected the Hong Kong re-export maximum in Caveats (batteries peak at 4.4%, not within 0-3.7%).
- Final render run without YF_SKIP_PDF.

Not changed (residual):
- In 9B the US (blue) and trusted (teal) squares are close in hue. Country names carry the identity, so colour is
  redundant, but a colourblind reader cannot tell the groups apart from the square alone.
- Blue-ground PDFs depend on the shared Edge step; several other figures also lack them.
- Choosing 8504.23 and 8504.40 as the "grid" products is reasonable, but neither is clean-energy-specific. Wind is
  absent and cannot be added from HS92.
