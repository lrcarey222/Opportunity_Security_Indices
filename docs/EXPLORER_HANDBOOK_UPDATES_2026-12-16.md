# Explorer updates from the Handbook review (2026-12-16)

Branch `feat/explorer-handbook-updates`, code commit `e1df2b32`. The data was rebuilt on a copy of the shipped
`deployhml` processed data (config `data/processed/config_eu.yml`). The user chose to ship these score-moving
changes while external review round 1 (`aib_qc_2027_round1`, opened 2026-12-15) is still open.

Source of the review items:
`osi-worktrees/handbook/outputs/handbook_research_pack/quality_control/EXPLORER_UPDATE_REVIEW.md`.

**Review-fix round 2 (2026-12-16, afternoon; uncommitted).** An independent review found 26 defects (engine F1-F4,
sector F1-F7, policy text F1-F7, public F1-F4, outputs F1-F4). What changed:
- Engine: the electrolyser Market Share index ranks the EU bloc once (one rank-pool entity, broadcast to members),
  with a regression test that fails on the old pooled ranking. With the shipped ETP 2026 file this moves no value:
  ETP names three entities and the US holds the smallest share, so it stays at index 0 (decision 17). The USGS fill
  labels U.S. nickel and cobalt "(estimated)", as MCS 2026 notes them, and names the edition from the file. scripts/10
  and 20 were rerun: only those two explanation strings changed; `index_outputs.rds` is content-identical, so
  scripts/26, 27 and 91 were not rerun.
- Sector: the battery-basket caveat names its measures (Atlas about 30%, Comtrade about 3%); `share_now` says it reads
  wafers at Solar Components, while the index reads cells; the capacity-share card says ramping plants are excluded;
  the posture picker offers the CIM capacity shares only at steps that have them (new `cells` field, tested against
  the real bundle); `pickVar` maps the retired `manufacturing.share_2035` links of the stale Country bundle to
  `share_2030`; the Y&F map gains `mfg_etp` (latent until scripts/89 passes, see Yards & Fences); Country raw rows
  can override the source per cell (`source_by_cell`: Green Hydrogen Market Share cites IEA ETP, from the next
  scripts/88 run). scripts/87 was re-exported (only `sector-meta`, now `sector-meta.72443529`, changed: caveat and
  definition text).
- Policy text: GGRF status restated as dated court facts; the EXIM note names EXIM; `US-DOD-REE-MAGNETS` carries the
  DPA caveat (the coverage test now reads the Atlas `program_authority` list); memo caveats cite their own statutory
  sources (`STAT-EXIM-635F`, `STAT-DPA-HR1520`) and print "DoW (DPA Title III awards; OSC lending rests on 10 U.S.C.
  149 ...)"; the brief's CIM source names the Global 2026 capacity edition; GH Assembly world-supply shares cite IEA
  ETP 2026 (`share_sources`); the USA brief restores the "no earlier score" hedge and rewords the electrolyser note.
- Public: `.gitignore` now ignores `data/reference/handbook/bnef_capacity_updates.csv` (and the handbook BRIEF and
  _work files), as on feat/handbook-research-pack; the GCIM manifest licence records the published CC BY 4.0
  "Investment Data" terms (capacity coverage still to confirm, item 12); provenance consumers fixed and
  `docs/source_register.csv` regenerated.
- **The 9 country briefs are rebuilt to facts, lint and verify plan only, not republished.** Their claims files
  changed (source keys), so each needs an independent verifier's sign-off before scripts/92 publishes it: USA has
  11 sentences, 13 claims and 1 word-count warning to verify (`data/processed/briefs/USA.todo.json`; the 18-page
  preview passes), the other 8 have only their 2 date items. The shipped briefs still carry the old GGRF wording
  until then (item 20).
- **Brief verification (2026-12-16, evening; supersedes the bullet above for 8 briefs).** Independent verifiers
  passed all items of AUS, CAN, DEU, FRA, GBR, IND, JPN and KOR (2 claims and 2 sentences each, the 16 December
  2026 data-release date). Each was signed with `carry_verify.py` from its
  `data/processed/briefs/<ISO3>.verdicts.json` and republished by scripts/92 with 0 FAIL: AUS 17, CAN 17, DEU 17,
  FRA 18, GBR 17, IND 16, JPN 18 and KOR 18 pages.
  - **USA is held, not republished.** Its verifier passed 12 of 13 claims and 9 of 11 sentences and cleared the
    word-count warning, but found 3 issues (`USA.verdicts.json`):
    - c362 and s6.99: the battery-basket "about 30% of world exports" is the Atlas of Economic Complexity share,
      not UN Comtrade (Comtrade gives about 14%, 2022-2024). The caveat needs an Atlas entry in
      `data_caveats.USA.batteries_components_basket.src`.
    - s6.105: 45X "was last changed in the IRA years" is false. P.L. 119-21 (4 July 2025) amended section 45X.
  - The shipped USA brief is still the 13:22 build (`memo-USA.63a9ac88.pdf`, 18 pages).
  - Note: the working-tree `dashboard/country-memos/USA/brief.verify.json` reads `status: pass` (16:47, the
    rebuild session's own check). This is not an independent sign-off. Re-sign it from the fixed brief's verdicts
    before any USA publish.
  - The Quad memo was rebuilt with the same inputs (34 pages, 0 FAIL; `memo-QUAD.4d5ee4dd.json`).
    `npm run check:memos`: 0 problems.
  - Review data was rebuilt with the same flags. Release **`rel-2e9e50d22ea8`** supersedes `rel-0e79310742a2`; the
    memos manifest changed, the posture and AIB inputs did not.
    - Bundle QC: pass 31, warn 8, fail 0. Choice reproduction: 14122 of 14124.
    - Golden cases: pass 35, fail 0.
    - The 22 case snapshots read only posture and AIB files, which are unchanged, so they change only
      `data_release`. The rapid-fire set stays `43e2b8e95a1d`.
  - Hashed-reference check: 1,332 references, 0 dangling, 0 orphans.
  - Vitest (`--maxWorkers=2`): country memo-brief, profile and views tests and the partnerships memo tests, 4 files,
    43 passed.
- The memos that carry the time-limited-authority caveat were republished: USA_JPN 40, USA_KOR 34, USA_AUS 30,
  USA_CAN 30, USA_DEU 28, USA_IND 28, USA_EUU 33, SC-SOLAR 20 (was 19), SC-BATTERIES 27, SC-CRITMIN 28 and QUAD 34
  pages (the Quad last). Their caveat now cites sources `STAT-EXIM-635F` and `STAT-DPA-HR1520`. JPN_KOR, KOR_AUS
  and KOR_CAN carry no caveat and were not rebuilt. `npm run check:memos`: 0 problems.
- Review data rebuilt (`--built-at 2026-12-16T00:00:00Z --app-commit e1df2b32`): release **`rel-0e79310742a2`**
  supersedes `rel-0ad0ca7ff70a`. Bundle QC pass 31, warn 8, fail 0; choice reproduction 14122 of 14124; golden
  cases pass 35, fail 0. The 22 case snapshots and the rapid-fire set (`43e2b8e95a1d`) change only `data_release`.
  Hashed-reference check: 1,332 references, 0 dangling, 0 orphans. No golden case was reset or approved.
- Tests: R testthat on the 19 affected files: 198 tests, 1,721 expectations, 0 failed, 2 skipped (raw files not
  staged). Dashboard vitest, full suite (`--maxWorkers=2`): 208 files, 2,578 passed, 1 failed (the known sector
  budget test), 1 skipped; the typecheck is clean.

**Final state (after the fix round of 2026-12-16).** The rebuild below was followed by a fix round, uncommitted on
top of `e1df2b32`. Every number in this sheet is the final one unless it is marked as superseded (round 2 above
supersedes it where they differ).
- scripts/13 now sources `R/utils/schema.R` (no `R_PROFILE_USER` shim). A clean run reproduces
  `major_supplier_shares_tbl`, `coalition_tbl` and `eu_stage_weights_tbl` exactly.
- The S13 duplicate-row defect in `critical_minerals_production_tbl` is fixed (432 duplicate rows -> 0), with a
  regression test. `index_outputs.rds` is content-identical before and after, so scripts/26, 27 and 91 were not
  rerun and the posture bundle stands.
- The Sector page ladder shows plant capacity (`manufacturing.capacity_now`) again at Solar Components/Assembly
  and Batteries Assembly. A tie-break in `familyVar()` had switched it to `share_now` (see (b), Sector bundle).
- The 30 Policy Strength explorer slices are back to their committed files (no diff).
- The sector bundle was re-exported (only `sector-meta` changed: the WEO licence note) and the review data was
  rebuilt: release **`rel-0ad0ca7ff70a`**, which supersedes `rel-126f0e72e8ce`.
- Licence wording (sheet item 16) is only partly fixed: the dictionary's licence field cannot say
  "non-commercial" yet.
- Tests:
  - R testthat: 19 files (coalition, market share, critical minerals, USGS fill and reserves, sector facts,
    chunks and dictionary, source register and labels, country brief and policy, institution caveats, QC
    golden). 193 tests, 1,675 expectations, 0 failed, 2 skipped (raw files not staged).
  - Dashboard vitest (full suite): 2,577 passed, 1 failed, 1 skipped across 208 files. The one failure is the
    sector budget test, which predates this work and does not run in CI.
  - The typecheck is clean.

## (a) What changed and why

| Item | Change | Why |
|---|---|---|
| **S01** | `major_supplier_shares` measure `iea_manufacturing_capacity` now comes from GCIM 2025 operating capacity for each economy and product: battery cells, PV modules and nacelles, all at Assembly. It replaces the IEA ETP 2024 midstream extract, which is archived in the source register. EUU is kept as an aggregate that is not tested. | ETP 2024 held 2023 capacity for a few regions. GCIM covers every economy (Korea, Japan and the UK now have rows). |
| **S02** | Legacy FD/EO "Market Share" reads current GCIM capacity by product (2025). On the Sector page, `manufacturing.share_2035` (the ETP 2024 pipeline) becomes `manufacturing.share_2030` (the GCIM pipeline to 2030). | The old "announced 2035" figure was really the June-2024 pipeline. |
| **S03** | Green Hydrogen Assembly world supply structure now uses IEA ETP 2026 p.345: CHN 0.60, Europe 0.16, USA 0.10 (2024 data; CC BY 4.0; `ai_extracted`). It ships as `manufacturing.share_etp`. | ETP 2024 had CHN 0.41 and USA 0.19. |
| **S08** | EV Assembly uses GCIM ZEV capacity for each country. GEVO rows stay as region-level context only. | GEVO copied one region's value to every member (USA/CAN/MEX shared North America's). |
| **S13** | US nickel and cobalt mine output (USGS MCS 2026) fills the cells where EI reports 0. Graphite and manganese stay true zeros, and withheld (`W`) stays NA. | Missing is not zero. The spec is `data/reference/usgs_mine_production_fill.csv`. |
| **I05** | Battery-components basket caveat on the Sector page and posture notes. The Preserve posture itself is a NEIS decision (sheet item 2). | Capacity data contradicts the HS 850790 export signal. |
| **P02 / I03** | Dated caveats on Policy cards, the USA brief programme lines and memo financing lanes: the EXIM charter ends 2026-12-31, and DPA Title III has no P.L. number. No IPS score change, no `records.yml` edit and no scripts/44 rebuild, because of the version lock. | It is time-critical before January. |
| **P03** | Caveat in the USA brief that GGRF obligations were terminated. | USD 19.98bn read as current support. |
| **I06** | Methods, Methodology and posture notes now say values are "BNEF-derived" instead of claiming BNEF "never ships". | The old licence wording was inaccurate. |
| **I07** | Country About and the sector contract no longer call the ETP 2024 pipeline "announced 2035 shares". | Wrong label. |
| **I13** | The source register adds IEA ETP 2026, the Institutional Atlas and the Evidence Base. It fills the IEA licences, states the CIM edition and archives the ETP 2024 midstream extract. | The register had gaps and blank licences. |

## (b) Change report (deployhml shipped data -> explorerup rebuild)

### Posture and choice

- `strategic_position_tbl` has 14,454 cells, the same set as before. **0 cells change** `strategic_choice`,
  `strategic_posture`, `deploy_priority`, the engine/fence/gate/build posture or `choice_prize`. The pipeline QC
  drift check agrees: 0 of 14,454 cells change choice against deployhml, and 0 of 14,124 against the shipped
  posture bundle.
- **The engine moved at one node only, Green Hydrogen Assembly.** Across its 219 cells, the world and coercive
  top share went from 0.41 to 0.60 (CHN) and the US/trusted share from 0.19 to 0.10. `large_yard_n` went from 3
  to 2. Test 2 coercion changed from "no" to "unknown" in 164 cells. Test 5 proportionality changed from pass to
  fail in 42 cells. The `t3_*` and home-share fields changed for CHN, IND, USA and VNM: IND and VNM home share
  went from 0 to NA and capability from "none" to "unknown". **All 214 assessed economies at this node are
  `not_assessed`, so no choice moves.**
- The pipeline QC flags one large input move: CHN Green Hydrogen Assembly share +0.19, `not_assessed` before and
  after.

### CP and need

- No competitive-position or need column moved: CP score, contender percentile, production position, the
  manufacturing-capacity family and need are all unchanged.
  - **S01 barely touches CP.** The CP manufacturing family already reads GCIM (the #383 remap). For example, USA
    Batteries Assembly `cp_manufacturing_capacity` stays at 0.824.
  - **S13 does not reach CP.** USA Batteries Extraction `cp_production_position` stays at 0.446. The fill moves
    only the legacy ES Production index (USA Nickel 0 to 0.27, USA Cobalt 0 to 0.21).
  - **The S13 duplicate-row fix moved no score.** `critical_minerals_production_build_weighted()` now completes
    economies per series, not per explanation. `critical_minerals_production_tbl` went from 5,082 to 4,866 rows,
    and the only rows removed are the 216 spurious 2025 Nickel/Cobalt `raw` rows of 0 (one per economy and
    mineral; QC counted all 432 rows in duplicated pairs). No row was added or changed. USA keeps its USGS raw
    values (Nickel 10 kt, Cobalt 0.3 kt), and their explanation names USGS MCS 2026. After scripts/10 and 20 were
    rerun, this was the only top-level processed table whose content changed. All 19 elements of
    `index_outputs.rds` are content-identical, as are both ES contribution CSVs and `allied_strategic.csv`.
- Legacy layers did move:
  - `strategic_index_legacy` in 4,408 cells (409 of them NA flips).
  - `legacy_eo_opportunity` in 889 cells at the Batteries, EV, Green Hydrogen, Solar and Wind manufacturing
    stages.
  - `legacy_quadrant` in 255 cells, for example 147 `insufficient_data -> watch` and 83
    `insufficient_data -> partner`.
- FD Market Share is newly filled at EV Assembly (about 215 countries) and Clean Tech Midstream Assembly (78). It
  drops to NA at Batteries Components, Green Hydrogen Components and Heat Pumps. The ES index lost 32 rows
  (11,837 to 11,805).
- Trade/production QC flags: `export_exceeds_production` went from 28 to 46 and `trade_driven_position` from 288
  to 295. The new flags sit at Solar/Wind Components and Assembly, Batteries Assembly, and 9 at Batteries
  Components, where capacity now sits at Assembly. This matches the intended capacity move.

### Coalition and AIB

- The coalition gate held. `coalition_tbl` tiers, network nodes and routes are identical (240 rows), and
  `eu_stage_weights_tbl` is byte-identical. The AIB was not rerun, and the shipped AIB bundle (`df7e93be`) stands.
- Pipeline QC compared the shipped AIB bundle with the AIB run outputs: 0 node classes change. The compact drift
  (3 minimum-coalition changes and 1 compact set) is the known Managed AIB-C04 load effect from the round-1
  re-export, not this change.

### Sector bundle (scripts/87)

- Variables: `manufacturing.share_2035` was removed, and `manufacturing.share_2030` and `manufacturing.share_etp`
  were added (76 -> 77 vars). Most of the raw JSON diff is var-index renumbering.
- Facts obs went from 107,272 to 107,451:
  - `share_now` +98/-35
  - `share_2030` +110
  - `capacity_now` +45
  - `share_etp` +3
  - `share_2035` -35
- Meta summary: 38 concentration rows changed (for example, top-1 share 0.816 to 0.661 on one capacity row).
  The IEA ETP source entry now cites ETP 2026 with the issue "Europe in the IEA text, shown as the EU" (sheet
  item 9).
- The series, monthly and capacity series counts are unchanged.
- Validation: 176 PASS, 4 WARN, 0 FAIL.
- **Fix-round re-export.** Only `sector-meta` changed. The new file is `sector-meta.59b9ac02`; `sector-facts.01de391e`,
  `sector-series.edcb2ccb` and the other 16 chunks are byte-identical to the first rebuild. Two fields changed,
  both on the `iea_weo` source: its attribution now ends "CC BY-NC-SA 4.0", and it gains an issues note
  (non-commercial use, share-alike). The minerals fix changes no shipped value. The only trace it leaves in the
  manifest is the validation row "excluded from critical_minerals_production_tbl <Mineral> Production", which
  goes from n 864 to 648. Validation is still 176 PASS, 4 WARN, 0 FAIL.
- **Capacity ladder (dashboard code fix).** `familyVar()` (`dashboard/src/sector/derive/cells.ts`) picks a
  family's lead measure. GCIM made `manufacturing.share_now` country-level, so it tied with
  `manufacturing.capacity_now` and won on dictionary order. The chain ladder then mixed bases: Solar Refining
  showed plant capacity, while Solar Components and Assembly and Batteries Assembly showed the operational share
  (CHN 98.2 / 84.4 / 84.2). A share (`world_basis: one`) now ranks after a measured quantity of the same family,
  so the ladder reads plant capacity at every stage again: Solar CHN 97.3 / 97.8 / 81.6, Batteries Assembly CHN
  79.9. Only ties change; `trade.atlas_share` already lost its ties on order. The Appendix B concentration
  headline moves from [11, 62] to **[13, 64]**. This is intended: the GCIM rows add Wind Assembly (nacelles, CHN
  74%) and EV Assembly (zero-emission vehicles, CHN 69%) capacity rows, both with one holder at 50% or more. The
  test expectation was updated with that rationale.

### Yards & Fences

- Unchanged. scripts/89 fails validation ("every component evidence scope has records") with the **same FAIL on
  the shipped deployhml inputs** as on the new ones, so the failure predates this change and nothing was
  written. The shipped Y&F data stands.
- **Latent change that lands on the next scripts/89 run (review sector F1).** The metric map now points
  `mfg_capacity` at `manufacturing.share_now` 2025 and `mfg_pipeline` at `share_2030`, which exist only at Solar
  Refining/Components/Assembly and the Batteries, Wind and EV Assembly cells. Round 2 added
  `mfg_etp` (`manufacturing.share_etp` 2024) to the measures and to `engine_measure_priority.stage`
  (`[mfg_capacity, mfg_etp, exports]`), so Green Hydrogen Components and Assembly keep stage concentration evidence.
  The per-cell engine-measure switches on the next run: Batteries and Wind Components move from capacity to exports
  (no GCIM product there); Solar Refining and EV Assembly move from exports to capacity; Green Hydrogen reads ETP.
  A check-only run for USA built the evidence without error and failed only on the pre-existing check.

### Policy module and Policy Strength (scripts/46)

- The content is unchanged. `policy-module.json` differs only in `created` and its source stamps: the
  posture-core hash, and the compacts file, which now names the shipped round-1 AIB file `compacts.82f3bb30`.
- The 30 Policy Strength explorer slices had been renamed under a new hash, though their only difference was
  `created`. **They are restored** to the committed files, together with `explorer/index.json`, so there is no
  diff. `policy-module.json` keeps its new `sources.posture_core` (`posture-core.7bb42823`), `posture_created` and
  `created`. It also keeps `sources.compacts`: the committed file named `compacts.c6f7b059.json`, which no longer
  exists, so the new pointer to the shipped `compacts.82f3bb30.json` is a fix.
- Reference check over `dashboard/public/data`: 1,332 hashed file names are referenced, with 0 dangling references
  and 0 orphans (no hashed file is unreferenced).
- The run reported 19 countries, 1,254 cells, 619 AIB role placements and 247 choice mismatches, the same
  counts as the shipped run.

### Documents

- **Country briefs.** (Superseded by round 2: rebuilt to the verify plan, awaiting an independent verifier.) All 9
  were republished (USA last). The pypdf page counts are AUS 17, CAN 17, DEU 17,
  FRA 18, GBR 17, IND 16, JPN 18, KOR 18 and USA 18 (USA's limit is 18).
- **Partnership memos.** All 14 were republished. They read the explorerup processed data, the scripts/93
  development-partnerships rerun and the shipped AIB run (`aibre/data/ax/aib`, stamp `df7e93be`). The AIB basis
  check found 0 differing roles in 235.

## (c) Golden cases and review snapshots

- **Golden cases: none reset.** All 35 golden cases pass against the new bundles in `run-bundle-qc.mjs` (pass
  35, fail 0, missing 0). They also pass at pipeline level: posture 28 pass / 3 n/a, AIB 3 pass / 1 n/a. The
  S13 cases at risk (GC_004, GC_008, GC_010, GC_024, GC_025) stayed in range. `config/qc/golden_cases.yml` was not
  edited, and nothing was approved.
- **Review data** was rebuilt with `build-review-data.mjs --built-at 2026-12-16T00:00:00Z --app-commit e1df2b32`,
  twice: once after the rebuild and again after the fix round.
  - The data release moves from `rel-d266f4404c5c` (committed) to **`rel-0ad0ca7ff70a`** (final). The
    intermediate `rel-126f0e72e8ce` is superseded. It differs from the final release only in the sector
    `bundle_id` and the review files' hashes; every review file carries the same content.
  - Bundle QC (final): pass 31, warn 8, fail 0, info 5. Choice-rule reproduction is 14,122 of 14,124. Golden
    cases: pass 35, fail 0, missing 0.
  - Pipeline QC (`scripts/qc/run_data_qc.R`, final processed tables):
    - `schema_theme_key_unique` on `critical_minerals_production_tbl` is back to 0.
    - Golden cases pass 28 / not applicable 3 against both the pipeline table and the posture bundle, and 3 / 1
      against the shipped AIB bundle.
    - The worktree's own `outputs/aib` is a stale 2026-12-12 copy and fails GC_029 to GC_031. That copy predates the
      round-1 AIB re-export, and the fix round did not touch it. The earlier verify run passed these cases because
      it used `aibre/data/ax/aib`.
  - The 13 case snapshot hashes below are the final ones: the fix round changed none of them. Between the two
    builds only `data_release` changed, on all 22 cases.
- **Case snapshot hashes changed mid-round for 13 of 22 cases.** The only content change in every one of them is
  the date in the `brief.time_horizon.note` ("Data rebuilt 2026-12-14" -> "2026-12-16"). No posture, choice,
  context or reveal field changed.

  | Case | Cell | Old sha | New sha |
  |---|---|---|---|
  | CASE_001 | KOR Batteries Components | f62d99d2be8c | 62ab41389ba8 |
  | CASE_002 | JPN EV Refining | 967ef6425e05 | dfab22ae2044 |
  | CASE_003 | AUS Batteries Extraction | 7af9d00cb40d | 83e7ee780ca5 |
  | CASE_004 | USA Batteries Refining | 58a5b5f7d301 | 8cbc227dab29 |
  | CASE_005 | IND Solar Components | ba2ccfb290b3 | 8b1d034186f6 |
  | CASE_006 | CHN Solar Components | d7738aeb732e | 36a74ffe4ecb |
  | CASE_007 | DEU Solar Assembly | 85e9ecb681eb | fd6f75b54044 |
  | CASE_008 | JPN Electric Grid Assembly | ccea3e0d419a | b3e5ac77ffb3 |
  | CASE_009 | KOR Nuclear Refining | a10332e5ce37 | e9836094925c |
  | CASE_010 | BEL Oil Extraction | a5c937e4a57b | 0218fd2fc266 |
  | CASE_011 | IND Batteries Extraction | c18a4d4e7805 | 6d2b3b9e4eeb |
  | CASE_012 | USA Nuclear Deployment | 023d3137f906 | 066c07af5a38 |
  | CASE_013 | DEU Electric Grid Components | 59cc9db9382f | 230582cf1928 |

  CASE_014 to CASE_020, CASE_022 and CASE_023 are unchanged.
- **Rapid fire.** The text and truth of all 29 statements are unchanged. The set sha moves from `916d951b` to
  `43e2b8e9`, and 17 statement shas change, only because each statement carries bundle-file stamps (new
  posture-core and detail hashes).
- Framework scenarios, method cards and robustness changed only in their stamps.
- An answer recorded before this release keeps its old `case_snapshot_sha256` and `data_release`. Since the
  substance is identical, NEIS can treat answers before and after the release as comparable.

## (d) NEIS decision sheet

Each decision gives options and a **recommended default**. A default applies if NEIS does not answer by the
close of round 1.

1. **S04: basis for the Test 5 domestic cost premium.**
   - Options:
     - (a) Keep ETP 2024 relative costs (2023).
     - (b) Switch to the ETP 2026 cost gaps, using the IEA Figure 7.19 data file and not chart reads.
     - (c) Use tariff-inclusive price premiums instead of cost premiums.
   - Effect: (b) likely flips Wind Assembly (US, EU, probably KOR) and Green Hydrogen Assembly (US 28.8%, KOR
     29.1%, just under the 30% bar). These cases are knife-edge.
   - **Default: (a) for round 1. Obtain the Figure 7.19 data file, then decide between (b) and (c) for round 2.**
2. **S05 / I05: the Batteries Components basket (HS 850790 accumulator parts).**
   - Options:
     - (a) Keep the basket with the caveat that now ships.
     - (b) Drop 850790, or down-weight it to the share of it that is cell-relevant.
     - (c) Replace the export signal at Components with capacity for cathode, anode and cells.
   - Effect: (b) or (c) could move US Preserve to Catch Up, change the USA brief's "beyond the goal" claim, and
     move the trusted world share for every importer. GC_007, GC_014 and GC_022 would need re-approval.
   - **Default: (a) now. Take (b) as a scoped proposal to round 2 with a full rerun.**
3. **P01: map Institutional Atlas programme status to IPS durability.**
   - Options:
     - (a) No mapping.
     - (b) Rescinded or funding-exhausted programmes score as not live.
     - (c) Also down-weight legacy-only and unknown status.
   - Effect: US Electric Grid Refining (65.5) could drop toward the 60 bar. It needs a records version bump.
   - **Default: (b) in the next IPS records version (0.10.x), with NEIS sign-off per programme.**
4. **I04 / P06: the 103 Atlas v0.2 IPS mapping corrections** (36 unsupported, 34 reclassified, across 70 US
   mappings).
   - Options:
     - (a) Apply all of them.
     - (b) NEIS triage in six batches, then release 0.10.1.
     - (c) Defer.
   - **Default: (b).** Neither main nor PR #420 applies them today.
5. **S07: base year for manganese demand.**
   - Options: (a) keep the IEA base year (the 63% manganese-to-Wind link); (b) use a 2030 or 2035 scenario year.
   - **Default: (a)**, documented as a year choice and not a bug.
6. **S11: HS 2812.90 (mostly NF3) in the Wind, Solar and Grid Refining baskets.**
   - Options: (a) keep it; (b) drop it from those baskets; (c) keep it only in a semiconductors/gases basket.
   - Effect: it inflates Korea's Refining export position (Korea RCA 9).
   - **Default: (b) at the next basket rebuild, with the Korea Refining CP checked.**
7. **I01 / I02: agreements crosswalk and FORGE coverage credit.**
   - Options:
     - (a) Build a crosswalk between the Atlas and the agreements layer with one status vocabulary, and lower
       "high" confidence where the two sources disagree (UK, UAE, Cook Islands, IPEF).
     - (b) Also credit FORGE (the MSP successor), the G7 Critical Minerals Action Plan and the Canada joint
       action plan as coverage.
   - **Default: (a) now. Do (b) only once a primary source for FORGE is found**, because the Atlas record is
     AI-extracted and partly circular. Until then, Canada's Batteries/EV "none / weak" gaps carry a caveat.
8. **P04: USDA credit-reform re-estimates** (USD 2.33bn counted as rural clean-energy support, R20).
   - Options: (a) exclude re-estimates from support totals; (b) show them separately as "credit-reform
     re-estimates".
   - **Default: (a) in the federal spending tracker, with a footnote.** The Explorer's own figures are already
     right. Fix P05 (the Atlas fiscal attribution) before any Atlas money reaches the Explorer.
9. **Europe vs EU for the ETP 2026 electrolyser shares.**
   - The Sector bundle files ETP "Europe" (0.16) as the EU, with an issue note, and the legacy Market Share gives
     each EU member the bloc share. **Correction (round 2):** the posture-core division and `trusted_share` drop the
     EUU row as an aggregate (`R/strategic_position/supply_structure.R`), so the engine does not credit the EU: it
     counts the United States (0.10) as the only allied holder of electrolyser systems. The USA brief now says
     Europe is larger in the IEA source and not placed economy by economy. Option (b) or (c) would let the division
     count Europe.
   - Options: (a) keep it as the EU with the note; (b) add a separate "Europe" aggregate that the EU trust set
     does not use; (c) scale it by the EU share of European electrolyser capacity.
   - **Default: (a) for round 1, and verify against p.345 (item e2). If NEIS prefers strictness, choose (b).**
10. **S13: extend the mine fill beyond the US** (for example BRA nickel and TUR cobalt, where USGS reports output
    and EI gives 0).
    - Options: (a) US only, as shipped; (b) every economy where USGS reports positive mine output and EI gives 0.
    - **Default: (b).** The duplicate-row defect is fixed (item e4), so this is no longer blocked. It moves legacy
      ES only; CP does not read it.
11. **The GCIM capacity definition: "current operational" vs ramping capacity.**
    - Options: (a) operating capacity at year end, as shipped; (b) include capacity that is ramping or under
      commissioning.
    - **Default: (a).** State the definition on the Sector page.
12. **GCIM licence for widening per-economy shares.** The GCIM redistribution terms are blank in the register.
    Per-economy values already ship through `manufacturing.capacity_now`, and this change widens them to every
    economy.
    - Options: (a) confirm the terms with the GCIM owner before the merge; (b) ship, and confirm afterwards.
    - **Default: (a).** Record the answer in the source register.
    - Round 2 recorded the published basis: cleaninvestmentmonitor.org terms and conditions (last modified
      8 September 2023) license the "Investment Data" under CC BY 4.0. The capacity fields are covered only on the
      reading that they are part of it, so `redistribution` stays unset. Once confirmed, set it to `open` and change
      the dictionary `cim` attribution to "Source: Rhodium Group and MIT CEEPR, Clean Investment Monitor (2026
      Global CIM), CC BY 4.0; shares computed by NEIS." (review public F3, deferred with this item).
13. **Re-export the stale core (scripts/85) and country (scripts/88) bundles?** They were last exported on
    2026-10-30/31.
    - Options: (a) leave them stale until round 1 closes; (b) re-export now, which ships six weeks of unrelated
      drift mid-round.
    - **Default: (a).**
    - Cost of (a), named in round 2: the stale Country data carry 30 `sector_link` URLs to the removed
      `manufacturing.share_2035` (8 drivers files; CHN, IND, USA, VNM) and still show ETP 2024 "2035 (announced)" and
      EU regional figures, while the committed Country About text describes GCIM 2025 shares. Round 2 makes the links
      open `share_2030` (`RETIRED_VAR_ALIAS` in `sector/derive/explore.ts`) and adds a sentence to the About text
      saying the Country figures may still be the earlier IEA ones until the next export.
14. **Measure-id rename.** `major_supplier_shares` still calls the GCIM-sourced measure
    `iea_manufacturing_capacity`.
    - Options: (a) keep the id and document the source in the provenance; (b) rename it to
      `manufacturing_capacity` across `coalition.yml`, R and tests.
    - Effect: (b) changes coalition config and the AIB checkpoint inputs, which forces an AIB rerun.
    - **Default: (a) until the next AIB rerun, then (b).**
15. **Golden re-approvals.** No golden case failed, so none was reset to draft and none needs re-approval for this
    release.
    - Options: (a) NEIS confirms that the existing approvals carry over to release `rel-0e79310742a2` (round 2;
      was `rel-0ad0ca7ff70a`); (b)
      re-stamp the approvals against the new release id.
    - **Default: (a).** Only NEIS or the user may fill in `approved`.
16. **Licence vocabulary for non-commercial sources** (pipeline QC `prov_licence_conflict` 7,
    `prov_licence_self_conflict` 4).
    - The sector dictionary's `licence` field allows only `open` or `attribution`. It is enforced in
      `SECTOR_LICENCES` (`R/dashboard/sector/sector_dictionary.R`), `sector_check.R` and `LICENCES`
      (`dashboard/src/sector/contract.ts`), and the Sources download shows it.
    - Four of the conflicts were already on main (`c17f5b37`), and all of them are the WEO/NZE mislabel. The raw
      manifest and the sources' own notes record WEO 2025 as CC BY-NC-SA 4.0 and NZE 2021 as CC BY-NC-SA 3.0 IGO,
      but the field says `attribution` for `iea_weo`, `iea_weo_pathways`, `iea_weo_regions` and `iea_nze2021`.
      The fix round added the missing CC BY-NC-SA 4.0 note to `iea_weo`, the one WEO source that lacked it. That
      raises the self-conflict check from 3 to 4, because it now states what the field cannot say.
    - The three new conflicts are not WEO/NZE. `e1df2b32` gave the manifest entries `iea_clean_tech_guide`,
      `iea_cleantech_midstream` (archived) and `iea_pams` the placeholder licence "IEA terms of use (check)". QC
      classes that as restricted, while the dictionary's `iea_ctg` and `iea_pams` say `attribution`. The fix round
      could not confirm either licence (the IEA site returns 403 to automated requests).
    - Options:
      - (a) Add a `non-commercial` licence class across R, the contract and the Sources download, and set the
        four WEO/NZE sources to it.
      - (b) Keep `attribution`, with the licence stated in the attribution and issues text.
    - For CTG and PAMS: confirm on the IEA dataset pages. If CC BY 4.0, record that in the manifest. If the IEA
      terms restrict redistribution, decide whether the TRL means and PAMS titles can keep shipping.
    - **Default: (a) before the next public release, and confirm CTG/PAMS by hand.**
17. **The electrolyser Market Share index has three entities** (review engine F1).
    - ETP 2026 names China (0.60), Europe (0.16) and the United States (0.10). Ranked once each (round 2 fix), the US
      takes index 0, China 1 and every EU member 0.5; other economies have no row. Legacy ES at USA Green Hydrogen
      Assembly goes 0.5 -> 0 and the US becomes the top legacy-SI economy there (0.615). No posture value moves.
    - Options: (a) keep the three-entity rank; (b) treat roster economies ETP does not name as holding less than the
      smallest named entity, so the US ranks third of every economy (an assumption about the 14% residual); (c) drop
      electrolyser Market Share from the legacy ES and EO, as before ETP 2024 was used.
    - **Default: (a) for round 1, flagged in the legacy layer; (c) at the next legacy rebuild.**
18. **Manufacturing-pair fill for Batteries Components** (review engine F2).
    - With one GCIM product per stage, Batteries Components, Green Hydrogen Components and Heat Pumps Assembly and
      Components lost Market Share. Mean legacy ES at Batteries Components falls 0.389 -> 0.290 and the number of
      economies whose top legacy-SI cell is Batteries Components goes 1 -> 22: the pathology the 2026-10-27 pair copy
      fixed. The posture engine does not read it; `strategic_index_legacy` (diagnostics) and the stale Country SI do.
    - Options: (a) no pair copy, as shipped; (b) a flagged pair copy of the battery-cell share onto Components;
      (c) drop Market Share from the legacy ES at both battery manufacturing stages. Decide separately whether the
      Green Hydrogen Components and Heat Pumps gaps need the same treatment (ETP 2026 has heat-pump shares).
    - **Default: (b)**, plus a top-pick-sector count check in scripts/20.
19. **One product per cell across the Explorer** (review engine F3 / sector F5).
    - The index's Market Share (and the Country page) reads solar cells at Solar Components and wind blades at Wind
      Components; the Sector page's `share_now` reads wafers at Solar Components and has nothing at Wind Components
      (USA: cells about 1%, wafers about 0.006%). Round 2 labels both sides; it does not pick a product.
    - Options: (a) keep the split, labelled; (b) the Sector page reads cells at Solar Components and adds blades at
      Wind Components (needs a scripts/87 re-export; restores Wind Components data); (c) the index reads wafers.
    - **Default: (b).**
20. **Brief verification and republication** (review outputs F1, F2, F4; policy text F1, F2, F5).
    - The fixes change the 9 briefs' claims files, so each needs an independent verifier's sign-off before
      scripts/92 republishes it. The plans are in `data/processed/briefs/<ISO3>.todo.json`.
    - **Default: verify and republish before the merge**, USA last (18-page preview passes).
    - **Status 2026-12-16 evening: 8 of 9 done.** AUS, CAN, DEU, FRA, GBR, IND, JPN and KOR passed and were
      republished (16-18 pages, 0 FAIL; release `rel-2e9e50d22ea8`).
    - **USA is held.** Its verifier found 3 issues: c362/s6.99, the battery-basket 30% is the Atlas share, not
      Comtrade; s6.105, 45X was amended by P.L. 119-21.
    - The text needs fixing, then a re-plan, re-verify and publish (keep it within 18 pages).

## (e) Follow-ups

1. **EXIM and DPA re-check on 2027-01-02.** If the EXIM charter is reauthorized or DPA Title III gets a P.L.
   number, invert the caveats (`dashboard/src/content/policyCaveats.ts`, `config/country_brief.yml`,
   `config/partnership_memos.yml`) and republish the USA brief and the memos.
2. **ETP 2026 electrolyser values** (CHN 0.60, Europe 0.16, USA 0.10; `ai_extracted`). Check them against ETP
   2026 p.345 before they are called source-checked.
3. **The core (85) and country (88) bundles** stay stale by decision (sheet item 13). Re-export them after round 1
   closes.
4. **Fixed: duplicate raw rows in `critical_minerals_production_tbl` (S13).**
   - What QC found: `schema_theme_key_unique` went from 0 to 432 rows.
   - Cause: `critical_minerals_production_build_weighted()` grouped by `explanation` before
     `tidyr::complete(Country = ...)`. The USGS-filled rows carry their own explanation, so each economy got a
     second 2025 Nickel/Cobalt `raw` row of 0.
   - Fix: completion is now per series, with `explanation` taken out of the group. Added economies take the
     series' prevailing explanation through `critical_minerals_production_modal()`, and filled rows keep their USGS
     explanation. `explicit = FALSE` keeps a withheld USGS value NA, as `build_table()` already did.
   - Regression test: `tests/testthat/test-usgs-mine-production-fill.R`, "the demand-weighted theme keeps one raw
     row per economy, mineral, year and variable". It fails on the old code (7 failures).
   - Rerun: QC is back to 0, `index_outputs.rds` is content-identical, and the sector facts are unchanged.
5. **Done: sector vitest expectations** in `src/sector/__tests__/real.sector.test.ts`.
   - The capacity-ladder change was a tie-break bug, so it was fixed in `familyVar()` and not re-pinned. Solar
     reads 97.3 / 97.8 / 81.6 and Batteries Assembly 79.9, as before.
   - Appendix B concentration `[11, 62]` -> `[13, 64]` is the intended GCIM change. The expectation was updated
     with a comment: the new Wind Assembly and EV Assembly capacity rows.
   - The sector budget failure (87 MB vs 32.5 MiB) predates this change, and CI does not run it.
6. **scripts/89 (Yards & Fences) fails validation on the shipped inputs too.** The cause is missing evidence
   scopes for battery, grid, solar, wind, EV and nuclear midstream components. Fix it separately.
7. **Fixed: scripts/13 now sources `R/utils/schema.R`.** It needed `require_columns` for
   `investment_read_gcim_sheet`. A run without the `R_PROFILE_USER` shim reproduces the rebuild's
   `major_supplier_shares_tbl`, `coalition_tbl` and `eu_stage_weights_tbl` exactly.
8. **Licence wording: partly done; see sheet item 16.** `iea_weo` now states CC BY-NC-SA 4.0. The 4 pre-existing
   WEO/NZE conflicts need a `non-commercial` licence class. The 3 new conflicts (IEA CTG, PAMS and the archived ETP
   2024 extract against "IEA terms of use (check)") need the IEA dataset-page licences confirmed.
9. **After the merge,** republish Pages the usual way (PowerShell with the `VITE_REVIEW_*` env vars, then
   `assemble_pages.py`).
10. **Verify and republish the 9 briefs** (sheet item 20); then rerun `build-review-data.mjs` and
    `run-bundle-qc.mjs`, and the Quad memo (it reads the members' briefs).
    - **Mostly done (2026-12-16 evening).**
      - 8 briefs were republished: AUS 17, CAN 17, DEU 17, FRA 18, GBR 17, IND 16, JPN 18 and KOR 18 pages.
      - Quad was rebuilt (34 pages).
      - Review data release `rel-2e9e50d22ea8`. Bundle QC: pass 31, warn 8, fail 0. Golden cases: 35 pass.
      - Re-checked at 18:20 (no inputs changed since the 17:43 build): the review rebuild reproduces
        `rel-2e9e50d22ea8` byte for byte. Hashed references: 0 dangling. `check:memos`: 0 problems. Vitest: 43
        passed.
    - **What remains: USA** (held on 3 verifier issues; see the brief-verification bullet at the top). After the USA
      brief is fixed and published, rebuild Quad and the review data again.
11. **Brief source tag for the Batteries Components share.** `cells.batteries-components.share` (0.301) in
    `brief.facts.json` is tagged `comtrade_matrix`, but the value is the Harvard Atlas export share
    (`atlas_export_share`, 2024). It is not printed in any brief today. The tag comes from the facts builder's default
    share source, so the fix is a `share_sources` entry (or a measure-aware default) in `config/country_brief.yml`,
    which would re-plan every brief that cites a share. Flagged by the USA verifier, round 3.
12. **GTA NIPO editions disagree in the brief appendix.** `gta_nipo` says "October 2026 extract (as of 5 October
    2026)", while `neis_ips` says its records were screened from the "December 2026 extract (as of 23 November 2026)".
    Make the two entries agree. This is pre-existing and was flagged by the USA verifier, round 3.
