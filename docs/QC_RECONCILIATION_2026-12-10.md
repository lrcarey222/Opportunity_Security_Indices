# QC reconciliation, 10 December 2026

Current-state check of the AIB Explorer QC against **main e57d75fb**, the shipped release **rel-966a771163d2**
(posture 2026-12-02 at 0c79f765) and the deployed GitHub Pages copy (e351e24, built from main c1bbb369).
Since the November QC (21 Nov, release rel-9c8f1877b5c6) 34 PRs have merged to main (#367 to #405).

How it was checked: a clean worktree of main; `run-bundle-qc.mjs` on the shipped bundles; `run_data_qc.R`,
`run_sensitivity.R` and `build_case_audit.R --all-posture-cases` on the processed outputs of the 2 Dec posture run
(`osi-worktrees/rebuild/data/rb/processed`); the full dashboard test suite and the R QC unit tests; a check of every
shipped memo and brief against the posture bundle; and an end-to-end reviewer run on an exact copy of the deployed site.
Run outputs: `osi-worktrees/recon/qc/results`, logs and scripts in `osi-worktrees/logs/recon`.

## 1. Results at a glance

| Check | Result |
|---|---|
| Bundle QC (JavaScript, shipped data) | 31 pass, 8 warn, **0 fail**; identical to the results committed on main |
| Choice reproduction | 14,122 of 14,124 shipped choices reproduced (2 rounding cases on a threshold) |
| Golden cases | 35 of 35 pass on the shipped bundles; **2 fail** on the newer AIB pipeline run (GC_029, GC_030; issue 5) |
| Pipeline data QC (R) | **0 fail**, 30 warn, 145 info |
| Dashboard tests | 1,966 of 1,966 pass (9 UI tests time out under full-suite load and pass alone) |
| R QC unit tests | all pass (golden, report, sensitivity, trade-production) |
| Sensitivity, shipped posture cells (14,124) | 7,626 stable, 434 sensitive, **949 fragile**, 5,115 not testable (Nov: 7,748 / 434 / 843) |
| Sensitivity, pipeline cells (14,454) | 7,435 stable, 632 sensitive, **942 fragile**, 5,445 not testable (Nov: 836 fragile) |
| Sensitivity, AIB nodes (77) | 34 stable, 14 sensitive, **26 fragile**, 3 not testable |
| Memos and briefs | Only the USA brief is on the current posture; 12 of 309 stated decisions disagree with the bundle (issue 1) |
| Reviewer workflow (deployed build) | Profile, blind case review, submit, packet, admin import, adjudication and CSV export all work; one verdict defect (issue 3) |
| Firebase intake (live, today) | Send and identical re-send 204; changed body, test id on the live node, unknown campaign and both reads refused (401); real submission refused while the campaign is draft (401) |

## 2. November findings: what is fixed, what is open

| # | November finding | Status on main (10 Dec) |
|---|---|---|
| 1 | Published posture differs from main; CP volatile | **Fixed** for posture: Pages posture = main (0c79f765), 14,122/14,124 reproduced. Pages lags main for other bundles (issue 2) |
| 2 | Need-floor artifact in threshold sensitivity | **Fixed**: `R/qc/qc_sensitivity.R` recomputes uncapped need per spec |
| 3 | Knife-edges (prize 0.59 cap, CP exactly 0.75, Grid Assembly uniform prize) | **Open**: 434 cells at prize 0.59; Grid Assembly prize 0.607 for every economy; 15 cells at CP 0.75 (IND EV/Assembly, IND Solar/Refining still Preserve by the inclusive rule); 715 trace steps on a threshold. DEU Solar/Assembly moved off (CP 0.779) |
| 4 | Entrepots and zero-production Secure | **Partly fixed**: SGP Grid Components CP 0.741, now Catch Up. **Open**: BEL Oil/Extraction Secure with share 0 (it is review case CASE_010); 57 entrepot-signature cells |
| 5 | Trade vs production basis | **Open**: USA Batteries/Components share 0.301 unchanged; 285 trade-driven positions, 28 exports above production |
| 6 | Shared baskets (JPN EV vs Batteries Refining) | **Fixed**: both Secure now |
| 7 | Five "trusted partner" definitions | **Fixed**: one 64-economy trusted network (PR #373) |
| 8 | Implausible compact cores; zero-gain rank-1 host | **Open**: USA "Resource supplier" in SC-BATTERIES, SGP in SC-SEMIS core, THA "Resource supplier, rare-earth ore" in SC-MAGNETS; 1 zero-gain rank-1 host (BQ-AIB-HOST-01) |
| 9 | TS fallback deployment threshold 0.67 | **Open** (latent; BQ-POST-FALLBACK-01) |
| 10 | HS 281290 (NF3) in three cabling sub-sectors at Refining | **Open** (`data/reference/energy_hs6_master.csv` rows for Wind, Solar and Grid cabling) |
| 11 | IEA licence drift | **Partly fixed**: text says CC BY-NC-SA, but the licence *field* still reads "attribution" for iea_weo, iea_weo_pathways, iea_weo_regions, iea_nze2021 (7 conflicts); 46 raw inputs have no licence, 29 no vintage |
| 12 | AIB methodology doc drift (57 vs 59 economies, 78 vs 77 nodes) | **Flagged, not fixed**: a notice at the top of `docs/aib_methodology.md`; the body still says 57 and 78 |
| R1 | AIB bundle not traceable to processed outputs | **Open, changed**: the 2 Dec pipeline AIB run would change 11 node classes versus the shipped 26 Nov bundle (issue 5) |
| R2 | Trade benchmark shares stack; China share vs top supplier | **Open**: 35 nodes over 1; 490 + 700 China-share inconsistencies; 7,971 mirror-vs-reported trade gaps |
| R3 | china_50 flips AIB BUILD nodes | **Open**: 25 of 26 fragile AIB nodes flip under china_50 (issue 7) |
| R4 | Batteries Recovery Catch Up anchored on scrap exports; US$113bn self-trade | Not re-checked in this pass |
| UX | CASE_021 key reuse; method-card examples; sector-chain lead stage; KNOWN_WORDING | CASE_021 decision pending with the owner; others not re-checked |

## 3. Issue register (priority order)

Priority: **P1** must be settled before the review round opens or anything is sent outside NEIS; **P2** before
publication of results; **P3** housekeeping. Owners are roles: *Memo pipeline* (briefs, partnership and compact
memos), *Explorer engineering* (dashboard, review tool, Pages), *AIB modelling*, *Posture method*, *Data*
(raw inputs, baskets, licences), *QC owner* (review campaign, golden cases), *NEIS lead* (decisions).

| ID | P | Issue | Evidence | Owner | Proposed remedy |
|---|---|---|---|---|---|
| 1 | P1 | **Shipped briefs and memos predate the current posture.** Only the USA brief (9 Dec) is current. AUS, CAN, FRA, DEU, IND, JPN, KOR and GBR briefs are from 26 Nov; the 10 pair memos, 3 compact memos and the Quad memo from 18 Nov; 22 European briefs from 14 Oct (`stale:true`) | 12 of 309 stated decisions disagree (for example KOR and GBR Batteries/Refining "Catch Up", bundle Secure; CAN, DEU, GBR Grid Components "Watch", bundle Catch Up or Preserve; IND Batteries/Components "Catch Up", bundle Partner). Figure 1 counts differ in 6 of 9 briefs. DEU and JPN "value" figures wrong 7 of 7 (pre-1 Dec percentile prize). Quad family counts differ. 4 of 912 need codes wrong. SC-CRITMIN is not in the bundle; 8 SC-SOLAR members are missing from `compactRoles`. PDFs match their markdown | Memo pipeline | Rebuild the 8 briefs (scripts/92) and all partnership, compact and group memos (34, 35, 36) on posture 0c79f765; regenerate PDFs; add a build check that each memo records its posture commit and that it equals the shipped one; republish. Either rebuild or withdraw the 22 stale October briefs |
| 2 | P1 | **Deployed site lags main.** Pages (e351e24) has no rapid fire (404), not the USA brief and policy updates (#397, #403), not the IPS sign-off (#404), not the round-1 setup or the Firebase sink | `curl` of the deployed review data; Pages repo log | Explorer engineering | After the round-1 PR merges: rebuild Pages from main with `VITE_REVIEW_SINK=http`, `VITE_REVIEW_HTTP_FORMAT=firebase`, the database URL; rerun the live intake check from a browser on the Pages origin |
| 3 | P1 | **Fixed in PR #408 (2026-12-10).** **Verdict statement can contradict the blind answer.** A reviewer whose blind choice was Secure, against the Explorer's Preserve, could pick "Matches my prior assessment" (`verdict_code same_same` with `prior_differs: true`) | End-to-end run on the deployed build; `flow.ts` `verdictErrorsV2` has no consistency check | Explorer engineering | Offer only the "same prior" statements when the blind choice equals the shipped choice, and only the "different prior" statements otherwise; add a test; flag any such rows in exports |
| 4 | P1 | **The data-release id misses bundles reviewers see.** Policy strength and the policy module are not in `RELEASE_BUNDLES`; the country stamp did not change when the USA brief changed | `release.ts` RELEASE_BUNDLES; country manifest `created`/`git_commit` unchanged across #397/#403 | Explorer engineering | Add a policy-strength stamp and a content hash of the country memo files to the release; rebuild review data |
| 5 | P1 | **Corrected 2026-12-15: not a real difference.** The "2 Dec" AIB outputs compared here were a copy of an October run (94-node taxonomy, 57-economy scope, no #415 fix), so the 11 node changes and the GC_029/GC_030 failures below were artifacts. A full re-run on main (PR #426, docs/AIB_REEXPORT_2026-12-15.md) changes no node class; one Managed Interdependence role (India in AIB-C04) moves on a solver time limit. Original entry: **Pending AIB re-export changes review subjects.** The 2 Dec AIB pipeline run differs from the shipped 26 Nov bundle in 11 node classes: graphite-electrodes BUILD to COORDINATE (GC_030 fails), rare-earth magnets exposure 0.650 outside its golden band (GC_029) | `pipeline_golden_case_status.csv`; release alignment warning | AIB modelling + QC owner | Decide before the round opens: freeze the 26 Nov AIB bundle for round 1 (document it), or re-export now and re-approve GC_029/GC_030, re-check the cases and rapid-fire statements that touch those nodes, and rebuild review data |
| 6 | P1 | **Round-1 campaign branch not on main.** `feat/review-round1-setup` (rapid fire first, wording fixes, Firebase intake) is uncommitted and two review-code commits behind main (#402: `revealingFacts.ts`, `manifest.ts`, `CaseReviewView.tsx`). Review data on main and the branch are both rel-966a771163d2 (in sync with the current release) | git status; manifests | QC owner | Commit, merge main, rebuild review data, open the PR |
| 7 | P1 | **Owner decisions still open**: 20 draft golden cases; CASE_021 reframing; Deployment-case options; RMI IT/legal sign-off on holding answers in Google's cloud; delete the Firebase test record | Earlier session; QC_FIREBASE.md section 9 | NEIS lead | Decide; then set the campaign `status: active` with dates, regenerate and publish the rules |
| 8 | P2 | **Fragile, high-consequence recommendations.** 440 fragile action cells (Partner 233, Catch Up 150, Preserve 57; no Secure). US: 10 fragile non-Watch cells: Preserve on Grid, Gas, Nuclear and Oil Components/Assembly flip to Watch at prize +; Accelerate on Batteries and Gas Deployment flip to Watch on the deployment specs; Nuclear Refining Catch Up flips to Partner; Wind Refining Partner flips to Catch Up. AIB: 23 BUILD nodes are fragile, and all 23 flip to LOW INTERVENTION or COORDINATE when China's role is halved (china_50), among them integrated circuits, power semiconductors, rare-earth metals, gallium-germanium-indium, transformers, switchgear and solar cells | `qc_sensitivity_bundle.csv`; `logs/recon/fragile_high.txt` | Posture method + AIB modelling | Show a "close call" marker on these in the Explorer, briefs and memos; never headline one without the condition that flips it; give the US list to reviewers as optional red-team items |
| 9 | P2 | **Knife-edges** (finding 3) | 434 at prize 0.59; Grid Assembly uniform prize; 15 at CP 0.75 | Posture method | Treat values within the borderline band as "close call" in the display; review the market-only cap and the uniform Grid Assembly prize |
| 10 | P2 | **Trade data warnings** (R2, finding 5) | 35 stacked-share nodes; 1,190 China-share inconsistencies; 7,971 mirror gaps; 57 entrepot signatures; 28 exports above production | Data | Separate Comtrade and Atlas bases before summing; use one basis for china_share and top supplier; add entrepot handling beyond HKG/MAC |
| 11 | P2 | **Compact cores and zero-gain host** (finding 8) | compacts bundle `strategic.compacts`; BQ-AIB-HOST-01 | AIB modelling | Require domestic production evidence for "Resource supplier"; exclude rank-1 hosts with zero simulated gain |
| 12 | P2 | **BEL Oil/Extraction Secure with zero share** | posture cell; review case CASE_010 | Posture method | Keep as a review case; add a rule that Secure needs some home capability or a named partner route |
| 13 | P2 | **Provenance gaps**: AIB files (3 of 4) and all memo files carry no git commit; 13 memos have no claim-level provenance | BQ-PROV-AIB-01, BQ-PROV-MEMO-01, BQ-MEMO-01 | Memo pipeline + AIB modelling | Stamp git commit and posture commit into every exported file |
| 14 | P3 | **HS 281290 in cabling sub-sectors** (finding 10) | `energy_hs6_master.csv` | Data | Move it to its chemical sub-sector or exclude it |
| 15 | P3 | **Licence fields** (finding 11) | 7 dictionary conflicts; 46 raw inputs without a licence; 29 without a vintage | Data | Set the licence field to CC BY-NC-SA 4.0 for the IEA sources; fill the manifest gaps |
| 16 | P3 | **AIB methodology doc** (finding 12) | `docs/aib_methodology.md` | AIB modelling | Correct the body text (59 economies, 77 nodes, v3) and drop the notice |
| 17 | P3 | **Latent fallback threshold** (finding 9) | `posture/contract.ts` DEFAULT_THRESHOLDS.deployment 0.67 | Explorer engineering | Set it to 0.6 |
| 18 | P3 | **Reserves Inf/NaN and FDI stage vocabulary** | 1,714 Inf/NaN in reserves_tbl; 1,042 cm_fdi rows outside the stage vocabulary | Data | Guard the division; map FDI stages to the six-stage taxonomy |
| 19 | P3 | **Test-suite load timeouts** | 9 UI tests time out in the full run, pass alone | Explorer engineering | Raise those tests' timeouts or run the UI project with fewer workers |

## 5. NEIS golden-case decisions (2026-12-10): diagnoses and fix plan

All 20 draft golden cases are approved on rel-966a771163d2 (branch `feat/golden-approvals-2026-12-10`). Where NEIS
disagreed with the pinned result, `neis_target` in `config/qc/golden_cases.yml` records its answer. Diagnoses, from
the 2 Dec posture run (`osi-worktrees/rebuild/data/rb/processed`):

| Case | NEIS | Today | Cause | Proposed fix |
|---|---|---|---|---|
| GC_008 JPN battery minerals | Partner | Partner | none | Pinned to Partner (was Partner or Watch) |
| GC_010 IDN battery mining | investigate | Watch, world share 0 | Each mineral's demand is split between Batteries and EVs (`mineral_demand_share`) and minerals under 10% of a tech's demand drop out (`mineral_min_demand_share: 0.1`). Batteries/Extraction therefore keeps only graphite (18%) and lithium (16%): nickel (5%), cobalt (7%) and manganese (4%) fall out. Indonesia is not on the IEA top-producer lists for graphite or lithium, and one unlisted mineral makes the whole cell's home share missing (`anyNA` in `sp_supply_aggregate`). Under EVs, the same minerals keep nickel (Indonesia 62.7% of mining): home share 15.6%, self-supplied, need 0.60 | One mineral basket for battery minerals: weight minerals by their combined Batteries + EV demand, so both cells share inputs (November finding 6); treat a country absent from a top-producer list that covers 90% or more of the world as 0, not unknown (`home_share_lo`) |
| GC_024 / GC_025 AUS battery vs EV minerals | Preserve (both) | Watch / Preserve | The same basket split: Batteries/Extraction is lithium-heavy (Australia 34% of lithium mining), so its home share is 16%, the self-supply guard fires, need falls to 0.115 and the cell is Watch. The EV basket gives 8.3% (missing on one mineral), no guard, need 0.738, Preserve | The shared basket above; then confirm both reach Preserve |
| GC_011 BEL crude oil | fix | Secure (systemic resilience) | Zero production (home share 0.00005); the Netherlands is 98.4% of imports, which is Rotterdam transit. The systemic-resilience route counts a hub as a supplier | Count a route only on a measured producer: a top supplier with no measured production of that product (an entrepot signature, 57 cells flagged) is skipped, or re-attributed to the origin where mirror data allow |
| GC_026 IND solar cells | Catch Up or Preserve | Partner | Need 0.851, position 0.720 (under the 0.75 top-quarter bar), capability central estimate unknown and lower bound none, so the capability floor blocks Catch Up | Use the central capability estimate when the lower bound is "none" only for lack of data; or count manufacturing capacity (GCIM cells) in capability |
| GC_027 IND solar refining | Catch Up | Preserve | Position exactly 0.750 passes the inclusive top-quarter test before the large yard (6 signals). Note: prize 0.576 is under the 0.6 bar, so Catch Up needs the prize to change too: a strict bar alone gives Watch | Make the bar strict (or add a borderline band) and review the home-market prize; NEIS to confirm Catch Up given the prize |
| GC_031 polysilicon (AIB) | do we have production data? | LOW INTERVENTION | Yes: GCIM Solar / Polysilicon is a production proxy (`config/aib_taxonomy_dictionary.yml`). It only limits who can supply (physical divergence 0.87, "trade exposure understates physical concentration"); exposure is still measured on trade, where China is 11.7% of allied demand | Measure exposure on production where the physical data are complete and diverge from trade by more than a set amount (polysilicon would very likely become BUILD) |

Each fix changes the posture or AIB run, so it needs the canonical rerun (scripts 26, 91, 84), golden re-approval,
and a review-data rebuild; the review campaign's cases and rapid-fire statements on those subjects must be re-checked.

Review case decisions: CASE_012 keeps all six options; CASE_021 is re-posed as a sorting task under CASE_024
(QC_UX_REVIEW.md, "UX choices that need NEIS judgment", items 2 and 6).

## 4. Not covered in this pass

Batteries Recovery "Catch Up" on scrap exports, the US$113bn self-trade, method-card example leaks, the
sector-chain lead stage and reviewer-facing wording (November items R4 and UX) were not re-checked. Dollar figures and
prose claims in memos were not checked. The deployed-site run used local storage (the deployed build has no live
intake); the Firebase intake was checked live with the test sender, not yet from a browser on the Pages origin.
