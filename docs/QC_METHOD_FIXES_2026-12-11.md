# Method fixes from the NEIS golden-case decisions of 2026-12-10: change report

On 2026-12-10 NEIS approved the 20 draft golden cases and gave its own answer, or a question, on six of them
(`neis_target` in `config/qc/golden_cases.yml`; diagnoses in `docs/QC_RECONCILIATION_2026-12-10.md` section 5).
This report covers the five method fixes, what each changes, and what NEIS still has to decide.

**Release.** Data release `rel-52b840f35853` (was `rel-966a771163d2`). The posture bundle was rebuilt with scripts 26,
27 and 91 on the processed outputs of the 2 Dec run (`osi-worktrees/rebuild/data/rb/processed`, `config_rb.yml`).
The AIB bundle was rebuilt from the run behind the shipped 26 Nov bundle (`xreview/.../aib_current64`). Script 32 ran
`--from-checkpoint`, so the trade and investment models were reused (0 numeric differences from the shipped run), then
33 and 84 ran. So the AIB changes below are this fix only, not the 2 Dec AIB drift (reconciliation issue 5, still open).
Bundle QC: 0 failures, golden 35 of 35. Review data rebuilt: 23 cases, 29 rapid-fire statements, none false.

## 1. Results against the NEIS targets

| Case | NEIS | Before | After | Status |
|---|---|---|---|---|
| GC_024 AUS Batteries/Extraction | Preserve | Watch (need 0.115) | **Preserve** (need 0.738) | Target reached; re-approved |
| GC_025 AUS EV/Extraction | Preserve | Preserve | Preserve | Unchanged; passes |
| GC_010 IDN Batteries/Extraction | investigate | Watch, home share missing | Watch, home share **0.145** (nickel), need 0.596 | Question answered; draft, pending NEIS |
| GC_026 IND Solar/Components | Catch Up or Preserve | Partner | **Preserve** | Target reached; re-approved |
| GC_027 IND Solar/Refining | Catch Up | Preserve | **Watch** | Not reached; see question 2 |
| GC_011 BEL Oil/Extraction | not Secure | Secure | **Secure** (need 0.929) | Not reached; see question 1 |
| GC_031 polysilicon (AIB) | investigate | LOW INTERVENTION | **BUILD** | Question answered; draft, pending NEIS |

## 2. The five fixes

1. **Shared battery-mineral basket and near-complete listings** (`strategic_posture.mineral_shared_baskets`,
   `supply_listing_complete_share: 0.9`; `sp_shared_mineral_baskets()`, `sp_supply_structure(complete_share_min =)`).
   Batteries and EV Extraction now read one basket: the union of their minerals, each weighted by combined Batteries + EV
   demand. Under the old split, Batteries kept only graphite (18% of its demand) and lithium (16%). A listing that
   covers 90% or more of world output counts an economy it does not list as 0, not unknown. Indonesia gets its nickel
   (home share 0.145; the self-supply guard now fires, so need is 0.60). Australia's two cells read the same inputs,
   and both are Preserve.
2. **Transit hubs** (`strategic_posture.entrepot`, `R/strategic_position/entrepot.R`). The test applies at Extraction,
   where a production listing covers 90% of the world. If a country's largest supplier (25% or more of its imports)
   is on none of the cell's production listings, it is treated as a hub. Its share is re-attributed to the hub's own
   import origins (one step, 2024 mirror data). Result: 205 importer-cells (184 re-attributed, 21 unresolved where the
   hub records no imports of the cell). Every hub is listed in `diagnostics/strategic_position/entrepot_reattribution.csv`.
   For Belgium crude, the Netherlands (97.8%) is replaced by the Dutch origins: need 0.963 → 0.929. Belgium stays
   Secure (question 1).
3. **Central capability floor** (`decision_framework.capability_floor_basis: central`, column `t3_capability_mid`). The
   Preserve floor now reads a central capability estimate. An unanswered learning attribute scores 0.5 instead of 0;
   position and leap stay at their lower bound. Solar cells have all three learning attributes `Unknown`, so India,
   Thailand and Vietnam solar cells (positions 0.948, 0.810, 0.879) go Partner → Preserve. Catch Up is not open to
   them: their prize is capped at 0.59.
4. **Strict position bar** (`decision_framework.cp_preserve_strict: true`). A percentile of exactly 0.750 is no longer
   top quarter. This changes 8 cells, all of them sitting exactly on 0.750. The posture bundle carries
   `meta.thresholds.cp_strict`, and the Explorer, the review QC rule port and the sensitivity read it.
5. **AIB exposure on production** (`supply_constraint.exposure_on_production_divergence: 0.25`). This applies under
   the production-constrained mode, to supply-removal shocks only (not the diversification cap). A node with complete
   physical data that diverge from trade by 0.25 or more is classified on the larger of two figures: its trade
   exposure, or the shocked economies' share of world production. 13 nodes are classified on production. Only
   polysilicon changes headline class: China holds 97% of production and supplies 11.2% of allied traded demand. It
   becomes BUILD on a gap of 11.0% against the 10% bar, a close call. The bundle keeps `exposure` on trade and adds
   `classificationExposure` and `exposureBasis`.

## 3. Posture changes (`diagnostics/neis_fixes_2026-12-11/posture_cell_changes.csv`)

14,454 cells; **17 choices change**. Totals before → after: Secure 228 → 228, Preserve 116 → 112, Catch Up 364 → 372,
Partner 1,467 → 1,462, Accelerate 514 → 514, Watch 6,548 → 6,549, not assessed 4,887 → 4,887.

| Transition | Cells |
|---|---|
| Preserve → Catch Up | 6 |
| Partner → Preserve | 3 |
| Preserve → Watch | 2 |
| Partner → Catch Up | 1 |
| Partner → Watch | 1 |
| Secure → Watch | 1 |
| Watch → Catch Up | 1 |
| Watch → Preserve | 1 |
| Watch → Secure | 1 |

By stage: Components 5, Assembly 4, Extraction 4, Refining 3, Recovery 1. By technology: Solar 5, Batteries 4,
Nuclear 3, Gas 2, Oil 2, Electric Vehicles 1.

| Cell | Before → after | Cause |
|---|---|---|
| CHN Nuclear/Refining | Preserve → Catch Up | strict bar (position 0.750) |
| FRA Solar/Assembly | Preserve → Catch Up | strict bar |
| IND EV/Assembly | Preserve → Catch Up | strict bar |
| IND Oil/Assembly | Preserve → Catch Up | strict bar |
| JPN Nuclear/Components (GC_015) | Preserve → Catch Up | strict bar |
| KOR Nuclear/Assembly | Preserve → Catch Up | strict bar |
| IND Solar/Refining (GC_027) | Preserve → Watch | strict bar; then the large yard (6 signals) |
| ARE Oil/Extraction | Preserve → Watch | strict bar |
| IND, THA, VNM Solar/Components (GC_026) | Partner → Preserve | central capability floor |
| AUS Batteries/Extraction (GC_024) | Watch → Preserve | shared basket: self-supply guard off, need 0.115 → 0.738 |
| CHL Batteries/Components, Recovery | Partner → Catch Up, Watch → Catch Up | shared basket: Chile's lithium now anchors the adjacent-stage pathway |
| BHS Batteries/Refining | Partner → Watch | need 0.679 → 0.669 (under 0.67): previously unlisted economies now enter the ranking |
| COG Gas/Extraction | Secure → Watch | hub: Spain (100% of imports, counted coercive) re-attributed to Algeria and others; coercive share 100% → 19% |
| ROU Gas/Extraction | Watch → Secure (coercive chokepoint) | hub: Bulgaria (98.6%) re-attributed to its origins; coercive share 0% → 64% |

Need values move in 523 producing cells: Batteries and EV Extraction and Refining, and Coal, Gas, Oil and Nuclear
Extraction. Most moves are small. **Sensitive layers: 16 change** (`posture_layer_changes.csv`): the six strict-bar
nuclear and solar layers (CHN LEU and HALEU, JPN fuel fabrication, IND polysilicon, FRA PV modules); the eight PV cell
and next-generation layers of FRA, IND, THA and VNM (Catch Up → Preserve); and BHS's three battery-refining layers
(Partner → Watch).

## 4. AIB changes (`diagnostics/neis_fixes_2026-12-11/aib_node_class_changes.csv`)

- **Headline (Decoupling): 1 node.** Polysilicon goes from LOW INTERVENTION to BUILD.
- **Sensitivity classes.**
  - `china_50`: six nodes move toward intervention. Cobalt intermediates, electric cars, rare-earth metals, solar
    cells and wind blades go to BUILD; polysilicon goes to MANAGE SPECIALIZATION. This cuts the "china_50 flips BUILD
    to LOW" fragility that reconciliation item R3 recorded.
  - Polysilicon's conservative, release and growth variants change as well.
  - Managed Interdependence: unchanged.
- **Strategic spine.** Seven node x scenario statuses change: polysilicon under Decoupling, and the six `china_50`
  (partial) rows. Compacts, workstreams and roles otherwise keep their structure.

## 5. Golden cases, review cases and rapid fire

- **Golden** (`config/qc/golden_cases.yml`, release `rel-52b840f35853`):
  - Re-approved on their NEIS target: GC_024 and GC_026.
  - Re-pinned as drafts pending NEIS re-approval, each rationale saying why:
    - GC_010 and GC_031 answer the NEIS questions.
    - GC_011 and GC_027 miss their target (questions below).
    - GC_015 (JPN nuclear components, Catch Up on the strict bar), GC_008 (position 0.00 → 0.05) and GC_019 (need
      0.434 → 0.498) move as side effects; their choice is unchanged except GC_015.
- **Review cases whose answer changes:**
  - CASE_003 (AUS battery mining): Watch → Preserve.
  - CASE_005 (IND solar cells): Partner → Preserve.
  - CASE_016 (polysilicon): LOW INTERVENTION → BUILD.
- **Review cases whose facts or reasoning change:** CASE_002 (JPN EV refining), CASE_004 (USA battery refining),
  CASE_010 (BEL crude: the largest supplier is no longer the Netherlands, and the transit-hub warning is gone),
  CASE_011 (IND battery minerals) and CASE_022 (solar chain).
- **All 23 cases:** their brief carries the new release.
- **Rapid fire:** all 29 statements still hold. RF_013, RF_026, RF_029 (50 → 51 of 74 products need new capacity) and
  RF_030 change their basis figures. None is false.
- **Method cards:** MC_014 (trade hubs) is rewritten. The card on the three Secure routes no longer quotes the
  Netherlands as Belgium's supplier. The brief's `transit_hubs` assumption is updated.

## 6. Questions for NEIS

1. **Belgium crude (GC_011).** The hub fix works: Belgium's crude is now read as American (25%), Norwegian, Kazakh, Iraqi and other
   supply, not Dutch. But the systemic-resilience route does not read who ships the crude. It reads four things:
   - essentiality;
   - import dependence (0.90);
   - rebuild time;
   - trusted world supply (29%).

   On those four tests, 34 non-producing crude importers are Secure, Germany, France, Japan and Korea among them. Making
   Belgium alone "not Secure" would need a rule about crude oil and systemic resilience, not about hubs. Should the
   resilience route change for crude oil (for example, require a material coercive share of imports), or is Secure
   acceptable for Belgium alongside the other crude importers?
2. **India solar refining (GC_027).** The strict bar removes Preserve, and the large yard then gives Watch. Catch Up
   needs a high prize, and the prize is 0.576, under 0.6 (a home-market lift of a world node prize of 0.20). Should
   the home-market prize for this node change, or is Watch acceptable?
3. **Draft re-approvals:** GC_008, GC_010, GC_011, GC_015, GC_019, GC_027 and GC_031.
4. **Review campaign:** three case answers change (CASE_003, CASE_005, CASE_016). The campaign is still a draft, so the
   rebuild is allowed. If reviewers have already been briefed on these cases, they need the new snapshots.

## 7. Limits and follow-ups

- Hub re-attribution is one step and uses 2024 mirror data. The supplier shares of the 184 re-attributed cells are
  base-year and are not blended with current trade.
- 21 hubs are unresolved: the hub records no imports of the cell, mostly Wind and Nuclear Extraction.
- The shared basket applies at Extraction only. Batteries and EV Refining still split their minerals: QC finding 6
  noted JPN EV vs Batteries Refining.
- The pipeline-layer QC (`scripts/qc/run_data_qc.R`, `run_sensitivity.R`) was not rerun. The briefs and memos rebuilt
  by PR #411 predate these changes.
- The 2 Dec AIB pipeline drift (11 node classes; reconciliation issue 5) is not included here.
