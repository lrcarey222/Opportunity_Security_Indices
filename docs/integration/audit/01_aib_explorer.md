# Audit 1: AIB Explorer and the strategic position engine

Scope: what this module says about US batteries, which files carry it, what reads those files, and what is missing or wrong for connecting it to the Capability, Atlas and Portfolio Allocation (PAM) modules.

Read on 2026-12-22 in `osi-worktrees/neisint` at commit eed175df. Nothing in the module was changed. Paths are relative to that folder unless a full path is given. Statements marked *(inferred)* were not checked directly.

## Main points

1. The current release is the posture run of 16 December 2026 (commit e1df2b32, release id `rel-9872ea79c1a0`). No newer posture exists on any branch.
2. US Batteries | Refining is Secure and its allied-supply status is **gap**, not "covered". The PAM memo quotes the 2 December release, which said "covered".
3. That old "covered" was an artefact of missing data. The allied capacity number was blank, and the code labels a blank as "covered". No input on allied anode supply changed between the releases.
4. Two US cells are still labelled "covered" in the current release, Batteries | Extraction and Electric Vehicles | Extraction. Both are blank underneath.
5. The capacity test for refining covers graphite and lithium only, worldwide and not US-available. It has nothing on cathode, although cathode is most of the cell's PAM stages.
6. The Explorer has one choice per cell and per layer. It cannot tell NMC from LFP cells, or pCAM from NMC or LFP cathode.
7. The PAM battery chain does not read the Explorer. It carries typed-in choices, and two of the seven differ from the Explorer.

## 1. Where US battery results live

### Current, tracked and readable

| File | Holds | Release stamp |
|---|---|---|
| `dashboard/country-memos/USA/brief.facts.json` | 3,800+ US facts as `{v, d, src, m}`; battery cells under `cells.batteries-<stage>.*` | `meta.posture_created` 2026-12-16T14:41:38Z, `meta.git_commit` e1df2b32, `meta.aib_created` 2026-12-15T13:13:12Z |
| `dashboard/public/data/posture/posture-detail-USA.6c3467ab.json` | all 66 US cells, with layers and partner fields | posture `manifest.json`, schema `osi-posture` v3 |
| `dashboard/public/data/posture/posture-core.7bb42823.json` | all economies, choices and scores; AIB division by node | same |
| `dashboard/public/data/aib/compacts.82f3bb30.json` | AIB nodes, compacts, division of labour | aib `manifest.json`, schema `osi-aib` v3, created 2026-12-15T13:13:12Z, commit df7e93be |
| `dashboard/public/data/sector/sector-facts.01de391e.osb` | trade, capacity, investment and IEA minerals by country | sector `manifest.json`, 2026-12-16T21:40:38Z |
| `dashboard/public/data/review/manifest.json` | the combined release id `rel-9872ea79c1a0` | built 2026-12-16 |
| `diagnostics/strategic_position/partner_recs_review.csv` | **the only tracked copy of `partner_trusted_capacity`** (11 review countries) | last committed 2026-12-11; US rows 71 and 72 match the 16 December results |
| `diagnostics/strategic_position/aib_division_matrix.csv` | allied shares by technology and stage | 2026-12-16 |

Full engine tables (`data/processed/outputs/*.rds`) are git-ignored, so the choices can be read from the repository but not rebuilt from it.

### Detecting drift

- Compare `meta.posture_created` and `meta.git_commit` in the facts file with `created` and `git_commit` in the posture manifest, and `meta.aib_created` with `created` in the AIB manifest. All three match today.
- The release id is `rel-` plus the first 12 hex digits of a SHA-256 over the stamps of six bundles (`dashboard/src/review/release.ts:45`). One changed bundle changes the id.
- `dashboard/scripts/check-memo-basis.mjs` (`npm run check:memos`) checks that memos quote the current posture. `R/qc/qc_drift.R` compares two posture releases cell by cell (`qc_drift_cells`) and checks stamps (`qc_release_alignment`, line 284).
- File names carry a hash of the content. For posture files the hash excludes the line ending written after it (`scripts/91_export_posture_data.R:71-75`), so strip the trailing CRLF before checking. Checked: core and US detail both match once stripped. The AIB and `.osb` names match the file as it stands.
- `aib_created` describes the shipped AIB bundle, **not** the AIB run behind the partner fields. See fault 3.

### The `.osb` format

An `.osb` file is gzip over a simple binary layout: bytes 0-3 `OSB1`, bytes 4-7 the header length (uint32, little-endian), a JSON header padded to 8 bytes, then typed arrays on 8-byte offsets. The encoder and decoder are in `R/dashboard/dash_osb.R`. To read one, gunzip it and call `dash_osb_decode(bytes)$objects`; `scripts/83_build_expert_review_memos.R:64` has a working `read_osb()`. The chunk list is in each `manifest.json`. Tested on the core, sector-meta and sector-facts chunks.

Sector facts are coded with zero-based integers. The codes are decoded with `dims$items`, `dims$geo` and `dict$vars` in the sector-meta chunk.

**No strategic choice, need score or partner status is stored in an `.osb` file.** Those are in the posture JSON only.

## 2. Current US battery cells

From `brief.facts.json` and the matching posture detail. `cp` is the contender percentile the choice rule uses.

| Stage | Choice | Need | Prize | cp | US share | Partners | Allied-supply status |
|---|---|---|---|---|---|---|---|
| Extraction | Partner | .806 | .590 | .375 | .011 | AUS, CAN | covered (blank, see 4) |
| Refining | Secure | .498 | .674 | .312 | .005 | KOR, FIN, JPN | gap |
| Components | Preserve | .062 | .661 | .921 | .301 | none | not assessed |
| Assembly | Preserve | .723 | .871 | .921 | .046 | none | not assessed |
| Deployment | Medium | .639 | | | | | not assessed |
| Recovery | Catch Up | .890 | .671 | not measured | | none | not assessed |

Status is produced only for Partner cells and for Secure cells with a foreign delivery route (`scripts/26_build_strategic_position.R`, lines 657-780).

Layers inside the cells:

| Cell | Layer | Choice | US share | Largest coercive supplier's share |
|---|---|---|---|---|
| Refining | `bess-anode` | Secure, high fence | .006 | .944 (China, IEA graphite) |
| Refining | `li-chemicals` | Secure, high fence | .004 | .737 (China, IEA lithium) |
| Refining | `bess-cathode` | Catch Up, medium fence | .037 (exports) | .244 (exports) |
| Assembly | `bess-cells` | Preserve | | |
| Assembly | `bess-enclosure` | Preserve | | |
| Assembly | `bess-comms`, `bess-control` | Secure | | |

Layers have their own choice and supply shares but take their need score from the cell. They have no partner list or allied-supply status.

### Tracked quantities a physical comparison could use

The sector-facts chunk holds IEA refined supply by country (`production.refining`, thousand tonnes, base case; 2030 onward are projections):

| | 2025 | 2030 | 2035 |
|---|---|---|---|
| Graphite: China | 2,139 | 3,026 | 4,014 |
| Graphite: Japan | 68.5 | 149 | 163 |
| Graphite: United States | 13.1 | 14.7 | 15.3 |
| Graphite: Korea | 5.2 | 10.4 | 11.1 |
| Graphite: Germany | 4.8 | 9.6 | 10.2 |
| Lithium: China | 235 | 369 | 374 |
| Lithium: Chile | 52.1 | 56.6 | 58.4 |
| Lithium: Argentina | 15.7 | 51.4 | 54.1 |
| Lithium: Australia | 6.4 | 16.3 | 25.9 |
| Lithium: United States | 1.4 | 19.1 | 19.7 |

These are gross output for all uses, not supply available to US buyers. The scope of the graphite series (battery grade or wider) is not stated in the bundle. The same chunk has US cell capacity of 487 GWh in 2025 (`manufacturing.capacity_now`), for all chemistries together.

## 3. AIB evidence for battery steps

Node ids are in `compacts.82f3bb30.json`. HS codes are **not** in that file; they come from `config/aib_taxonomy_dictionary.yml` and `data/reference/electro_industrial_hs6_dictionary.csv`. The compact is `SC-BATTERIES`.

Class is the AIB's own verdict. The gap is the share of allied demand still unmet if China stops exporting, after the reallocation the model allows. Hosts are where it would add capacity.

| Node id | HS6 | Stage | Class | Gap | Hosts | Workstream |
|---|---|---|---|---|---|---|
| `lithium-minerals` | 253090 | Extraction | Low intervention | .092 | CHL, ARG, BRA | none |
| `natural-graphite` | 250410 | Extraction | Build | .337 | MDG, MOZ, IDN | AIB-C33 |
| `cobalt-ores` | 260500 | Extraction | Insufficient data | | | none |
| `lithium-chemicals` | 283691, 282520, 280519 | Refining | Build | .315 | ARG, FRA, CHL | AIB-C26 |
| `cathode-materials-and-precursors` | 284190, 284290, 285390 | Refining | Build | .568 | JPN, KOR | AIB-C12 |
| `synthetic-graphite-anode-grade` | 380110 | Refining | Build | .514 | IDN, JPN | AIB-C22 |
| `battery-materials-foil-electrolyte` | 282690, 741011 | Refining | Build | .282 | MYS, KOR, TWN | AIB-C23 |
| `nickel-intermediates-and-chemicals` | 750110, 750120, 282540, 283324 | Refining | Low intervention | .009 | | none |
| `cobalt-intermediates-and-chemicals` | 810520, 282200, 283329 | Refining | Build | .210 | COD, FIN | AIB-C28 |
| `manganese-dioxide-emd` | 282010 | Refining | Build | .351 | ESP, GRC, JPN | AIB-C34 |
| `accumulator-parts-and-separators` | 850790 | Components | Build | .379 | KOR, JPN, DEU | AIB-C14 |
| `li-ion-cells-and-packs` | 850760 | Assembly | Build | .692 | USA | AIB-C02 |
| `other-accumulators` | 850720, 850730, 850750, 850780 | Assembly | Build | .275 | JPN, VNM, USA | AIB-C13 |
| `battery-recycling-feed` | 854913, 854914, 854919 | Recovery | Low intervention | 0 | | none |

`SC-BATTERIES` gives these core roles: USA and COD resource suppliers, JPN and IDN processing anchors, KOR specialised technology supplier, DEU demand anchor. The division by node is in `strategic.compacts[].division`.

### Allied capability by country

The AIB position share is the larger of a country's share of world exports and its share of world production (`R/aib/aib_strategic.R:853`). Production shares, where there are any, are in brackets.

| Node | Leading allied positions | China |
|---|---|---|
| Cathode and precursor | KOR .364 (.033), JPN .078, USA .049 (.049), DEU .032 | .919 (production) |
| Synthetic graphite | IDN .146 (.014), JPN .055 (.030), USA .050 (.006), KOR .044 (.002) | .944 (production) |
| Natural graphite | MDG .121 (.039), IDN .115, DEU .053, BRA .046 | .804 (production) |
| Lithium chemicals | CHL .520 (.163), ARG .126 (.049), FRA .052, KOR .045 | .737 (production) |
| Foil and electrolyte | TWN .248, JPN .119, MYS .108, KOR .086 | .224 |
| Separators and parts | KOR .158, DEU .060, JPN .059, POL .038 | .378 |
| Cells and packs | USA .064, HUN .043, JPN .038, KOR .036 | .842 |

An export share overstates capability where most output is used at home. Korea has 36% of world cathode exports but 3% of production. None of these is a tonnage available to the United States.

## 4. The graphite and refining disagreement

The PAM memo says AIB Explorer finds allied supply covers US need in battery materials refining, while PAM finds graphite 35% covered (130 kt of 370 kt of 2035 demand).

### What each release said

| Posture release | US Batteries, Refining | Allied capacity used |
|---|---|---|
| 31 Oct and 26 Nov | Catch Up, no status | not applicable |
| **2 Dec** (0c79f765) | Secure, **covered** | **blank** |
| **11 Dec** (5ea6f5b1) | Secure, **gap** | **.0174** |
| 14 Dec, two runs | Secure, gap | unchanged |
| **16 Dec** (e1df2b32), current | Secure, gap | .0174 |

### Why it changed

The status is "gap" if there is no credible partner, only one, or if their combined share of world supply is known and below .30. Otherwise it is "covered" (`R/strategic_position/partner_recs.R:227-243`). A blank capacity therefore reads as "covered".

On 2 December the capacity was blank, because the IEA lists only the top producers and an unlisted economy was treated as unknown. Commit bdad0da0 (PR #415, NEIS decisions of 10 December) added the rule that a listing covering at least 90% of the world counts as complete, so an unlisted economy holds zero (`config/strategic_position.yml:350`). The capacity then became a number:

- Japan graphite .0302 x .534 + Korea graphite .0023 x .534 = .0174. Finland and Canada count as zero.
- The weights come from the two minerals above the 10% battery-demand threshold: graphite (.534) and lithium (.466).

The formula reproduces the published figure. The code default for a blank was not changed.

### What the test does and does not measure

- **Capacity** covers graphite and lithium only. Cobalt, nickel, manganese, cathode, foil and electrolyte are not in it.
- **Which partners are named** comes from a different measure: AIB position averaged over seven nodes, weighted by trade. Nickel has a weight of .377 and synthetic graphite .060. So KOR, FIN and JPN are chosen mostly on nickel and cobalt, although the cell is Secure because of graphite.
- It measures share of **world** supply. PAM measures tonnes available against **US** demand. The two could disagree even with perfect data.
- The brief describes the field as "whether allied supply covers" the cell (`R/dashboard/country/country_brief.R:366`), which claims more than the test shows.

With the current release the two tools agree in direction: both show too little allied graphite. They still measure different things.

One more difference will surface when the two are joined. PAM expects US graphite output of 12% of 2035 demand, about 44 kt. The IEA projection already in the Explorer has 15.3 kt.

### How many "covered" labels are only missing data

| | Cells with a status | Covered | Covered with blank capacity |
|---|---|---|---|
| United States, 16 Dec | 5 | 2 | **2** (Batteries and EV Extraction) |
| United States, 2 Dec | | 4 | 4 |
| All economies, 16 Dec | | 736 | **153** |
| All economies, 2 Dec | | 788 | 203 |

The 153 are Batteries Extraction (57), Electric Vehicles Extraction (57) and Batteries Recovery (39).

For US Batteries Extraction, the engine's own lower and upper bounds on Australia (.084 to .092) and Canada (.011 to .052) add up to .095 to .144. Both ends are below .30, so the cell would be a gap if the bounds were used. `aib_division_matrix.csv` already lists the same cell as `insufficient_allied_capacity`, because it counts the same blanks as zero.

## 5. What reads these results

| Reader | Reads | Note |
|---|---|---|
| `scripts/56_build_portfolio_pilot_us.R:29`, `R/portfolio/pm_pilot.R` | `brief.facts.json` | cites source id `EV-REPO-BRIEF-USA-20261202` (`pm_pilot.R:26`) although the file is now the 16 December one |
| `config/portfolio/evidence_register.csv:3` | describes `brief.facts.json` | still says 2 December, commit 0c79f765, AIB run 2026-11-26 |
| `scripts/61_build_portfolio_battery_chain.R:129-136` | **nothing** | choices are typed in |
| PAM memo | choices and the "covered" sentence | states data of 2 December |
| `scripts/46` (policy module) | posture core and compacts | own bundle, `/lab/policy-module` |
| `scripts/83`, `92`, `93`, `41` | posture and AIB bundles | expert memos, country briefs, development partnerships, partnership memos |
| `R/expert_memos/erm_data.R`, `R/partnerships/pm_profile.R` | posture bundle | |
| `dashboard/src/posture/{store,contract,detail}.ts`, `dashboard/src/review/qc/*` | posture bundle | the contract accepts schema version 3 only; unknown extra fields are tolerated |
| Capability module | node ids only (`R/capability_space/cs_ontology.R:87-91`) | does not read choices |

`aib_posture` is a label in PAM. Within `R/portfolio` it appears only in the schema (`pm_data.R:16`) and the pilot reader (`pm_pilot.R:24`), so correcting it would not change the optimiser's results *(inferred from the search, not run)*.

### Places a feedback file could be read without touching scores

The engine (`scripts/26`) reads only `config/` and processed data, so nothing placed under `dashboard/public/data` can alter a score. Existing places that already work this way:

- A separate folder under `dashboard/public/data/` with its own manifest and loader, as `policy-module`, `chart-of-day` and `agreements` do.
- `dashboard/src/posture/detail.ts` and `CellDrawer.tsx`, which show optional fields per cell.
- `/lab/policy-module` (`scripts/46`, `R/policy_module/pmod.R`, `config/policy_module/aib_tech_crosswalk.csv`).
- `diagnostics/strategic_position/`, tracked review tables.
- `config/review` cases and `dashboard/public/data/review/rapid_fire.json`, the expert review queue.
- An added section of the brief facts, written by `scripts/92`.

`dashboard/scripts/check-budget.mjs` limits bundle size. A changed bundle also changes the release id, which round-1 expert reviews are recorded against.

## 6. Matching PAM stages to Explorer ids

| PAM stage | Explorer cell and layer | AIB node | Fit |
|---|---|---|---|
| US_LI_CHEM | Refining, `li-chemicals` | `lithium-chemicals` | broader: node adds lithium metal; cell adds everything else |
| US_PCAM | Refining, `bess-cathode` | `cathode-materials-and-precursors` | broader: separable only at HS 285390 |
| US_CAM_NMC | Refining, `bess-cathode` | same | broader: separable only at HS 284190 |
| US_CAM_LFP | Refining, `bess-cathode` | same | broader: separable only at HS 284290 |
| US_GRAPHITE | Refining, `bess-anode` | `synthetic-graphite-anode-grade`; `natural-graphite` is Extraction | partial: HS 380110 is wider than anode material, and purified natural graphite is not separated from ore and flake |
| US_CELLS_NMC | Assembly, `bess-cells` | `li-ion-cells-and-packs` | broader: no chemistry split, cells and packs together |
| US_CELLS_LFP | Assembly, `bess-cells` | same | broader: same |
| Mining | Extraction | `lithium-minerals`, `natural-graphite`, `cobalt-ores` | broader: seven-mineral basket shared with EVs |
| Electrolyte, foils | Refining, no layer | `battery-materials-foil-electrolyte` | partial: LiPF6 and copper foil only |
| Separators | Components | `accumulator-parts-and-separators` | broader: includes lead-acid parts |
| Packs | Assembly, `bess-enclosure`, `bess-control`, `bess-comms` | `li-ion-cells-and-packs` | partial |
| Recycling | Recovery | `battery-recycling-feed` | broader: feedstock and scrap, not recovered output |

The nickel, cobalt and manganese chemical nodes have no PAM stage.

### Where PAM's typed-in labels differ from the Explorer

| PAM stage | PAM label (`scripts/61`) | Explorer, 16 Dec | PAM memo, Exhibit 1 |
|---|---|---|---|
| US_LI_CHEM | partner | **Secure** (layer) | Secure |
| US_CELLS_LFP | catch_up | **Preserve** (layer) | Preserve |
| US_CAM_NMC, US_CAM_LFP, US_GRAPHITE | stage Components | stage **Refining** | |

The memo exhibit agrees with the Explorer; the script does not. The memo also gives "Separators, electrolyte, foils" one choice, Preserve. In the Explorer separators are in Components (Preserve), but electrolyte and foil are in Refining (Secure).

## 7. Faults that matter for the integration

1. **Blank capacity reads as "covered".** `partner_recs.R:243`. It affects both US "covered" cells and 153 cells overall.
2. **The capacity number is not published.** `partner_trusted_capacity` is not in the bundle or the brief, so a reader cannot tell a real "covered" from a blank one. Only `partner_recs_review.csv` shows it. The bundle also has a second field, `partner_gap`, which is true only when there is no credible partner at all (`partner_recs.R:198`). For US refining it is `false` while `partner_aib_status` is `gap`, so a reader must use `partner_aib_status`.
3. **Partners and the AIB page come from different runs.** The posture release's partner fields were built from an AIB run of 30 October on 2024 trade. The shipped AIB bundle is the 15 December run on 2025-26 trade. Recomputing from the October run reproduces the published shares exactly (Korea .0685). The shipped run would give .0634. The same four partners stay above the 2% floor, but the ranking and status were not rerun. The brief's `aib_created` stamp points to the shipped run, not the one behind its partners.
4. **"Holds 7% of allied supply" is mislabelled.** The number is a share of world exports or production, not of allied supply (`partner_reason`).
5. **PAM labels are typed in and two are wrong** (section 6), and its evidence register cites the superseded release.
6. **Status exists only at cell level.** One Refining status covers seven AIB nodes and five PAM stages.
7. **One stage, two evidence bases.** Layer shares are IEA production for anode and lithium but export shares for cathode (US .037, China .244). By production, the AIB puts China's cathode share at .919. The Catch Up on cathode therefore rests on a measure that probably understates dependence *(inferred; the choice was not rerun on production shares)*.

## 8. Not established

- Whether the current expert review round (`aib_qc_2027_round1`) requires the release to stay fixed.
- Whether the IEA refined graphite series is battery grade only. The Capability module's notes say the source does not define it.
- Any figure for allied anode, cathode or cell tonnage actually available to US buyers. This module has none.
- How the uncommitted battery files in the `capspace` working copy use Explorer ids. Only the header of `cs_minerals.R` was read; it says no AIB node id is attached to its mineral data.
