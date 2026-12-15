# AIB bundle re-exported from a full run on main (2026-12-15)

NEIS decided on 2026-12-14 to re-export the AIB bundle from a newer model run for round 1 of the expert review
(campaign `aib_qc_2027_round1`), rather than freeze the shipped one. This note covers QC reconciliation issue 5
(`docs/QC_RECONCILIATION_2026-12-10.md`) and finding R1, "AIB bundle not traceable to processed outputs".

## 1. Which run

The reconciliation compared the bundle with `osi-worktrees/rebuild/data/rb/processed/outputs/aib`, which it called
"the 2 Dec pipeline run". That directory is a copy made on 2 December of a much older run. Its logs show the October
paper data, the old 94-node master taxonomy and a 57-economy demand scope, and it predates the #415
production-exposure fix. It fails both requirements: the 64-economy trusted network and current main code. The
GC_029 and GC_030 failures in `pipeline_golden_case_status.csv`, and the "11 node classes" difference, came from
that stale copy.

The bundle that was on main (created 2026-12-11, commit c0b44e28, PR #415) came from a 64-economy run. Its script 31
dates from 2026-11-25. Script 32 was re-run with `--from-checkpoint`, so its trade model and investment results
were still the 25 November checkpoints.

This PR therefore re-runs the whole chain, with no checkpoints, on main df7e93be:

| Step | Command (inputs) | Time |
|---|---|---|
| 31 | `--raw-dir <stamps>/data/raw --processed-dir <run>/processed --dyads current_dyads.csv` | 11 min |
| 32 | `--out-dir <run>/aib` (64-economy demand scope, 204 partners, 77 nodes, headline hold / production_constrained) | 141 min |
| 33 | `--partner-dir <run>/processed --dip <stamps>/data/raw/imf_dip.csv` | 0.4 min |
| 84 | `--trade-period "2025–26"` and the shipped trade note | 1 min |

The inputs match the shipped run's: the same raw directory, the same current-trade dyads (md5 287755b4) and the
same partner tables. The exception is `policy_outputs.rds`, taken from the 2 December posture rebuild. It made no
difference: every table in `aib_inputs.rds` is identical to the shipped run's. The run directory is git-excluded:
`osi-worktrees/aibre/data/ax` holds the config, the chain script, the logs and a copy of the previous bundle.

## 2. What changes against the shipped bundle

- **Node classes: none.** BUILD 51, COORDINATE 1, MANAGE SPECIALIZATION 1, LOW INTERVENTION 21, INSUFFICIENT DATA 3,
  as before. No node value (exposure, coverage, dividend, residual, shares, diversion) moves by more than 0.0005.
- **Decoupling compacts, network, investment flows, Baseline scenario, strategic compacts, workstreams, Strategic
  AIB Roles, compact roles and theses: identical.** 34 of the 37 output tables of scripts 32 and 33 are
  byte-identical, including the trade stress test, partnerships, frontier, investment, emergent network, node
  classification, compact country roles and division of labour.
- **One compact, Managed Interdependence only: AIB-C04** (power electronics, static converters and inverters, power
  semiconductors). India becomes a *Specialized supplier* (specialized suppliers JPN, MEX, VNM become IND, JPN, MEX,
  VNM). India was already a coalition member, as Demand anchor and Bridge partner. The coalition, its size, coverage,
  lost supply and critical dependencies (CHN) are unchanged. The compact's role list gains one row (India,
  Specialized supplier). SC-SEMIS's Managed coalition keeps the same ten members, with
  India now listed first.
  - Cause: the inputs are identical, so the cause is the solve. India's share of the anchors' optimized supply in this
    compact sits at the role floor (`compacts.role_min_share`). The Managed compacts are solved with a wall-clock
    GLPK time limit (`solver_time_limit`), and under a different machine load the solver returns another of the
    equally good flow allocations. This run took 141 minutes against the shipped run's 85. It is a reproducibility
    gap, not a method change. Pinning the tie-break (for example, minimise deviation from observed flows after the
    time limit) would close it.

## 3. QC

| Check | Result |
|---|---|
| Bundle QC (`run-bundle-qc.mjs`) | 31 pass, 8 warn, 0 fail; choice reproduction 14,122 of 14,124; AIB robustness 37 stable, 15 sensitive, 22 fragile, 3 not testable |
| Golden cases on the bundles | 35 pass, 0 fail |
| Pipeline QC (`scripts/qc/run_data_qc.R` on this run) | 0 fail; AIB drift pipeline to bundle: 0 node classes change; golden vs pipeline outputs/aib: 3 pass (GC_029 exposure 0.625, residual 0.623; GC_030 BUILD, existing 0.728, dividend 0.004, residual 0.268; GC_031 BUILD, exposure 0.112), 1 not applicable |

**Golden cases:** none move, so there are no new drafts. GC_029 and GC_030 pass on both the bundle and the
pipeline. GC_031 is still the #415 draft that awaits NEIS re-approval (unchanged here).

## 4. Review data (`build-review-data.mjs`)

- Data release: rel-22bf11067f0a (AIB stamp 2026-12-15).
- **No review case changes facts or answers.** CASE_014 (magnets), CASE_015 (graphite electrodes), CASE_016
  (polysilicon), CASE_017 (cells and packs, Managed), CASE_018 to CASE_020 (compacts) and CASE_022 and CASE_023
  (sector chains) change only the AIB evidence date (2026-12-11 to 2026-12-14) and the bundle file names they hash.
  No case reads compact AIB-C04 under Managed Interdependence.
- **Rapid fire:** all 29 statements still hold; none became false. Robustness, method cards and framework scenarios
  are unchanged.

## 5. Memos and briefs

The memo scripts (34, 35, 36, 92, 93) read eleven AIB outputs. Nine are byte-identical to the shipped run's. The
other two differ only in this run's Managed AIB-C04 and SC-SEMIS rows, which no memo or brief cites:
`aib_compact_country_roles.csv`, the file behind `pm_aib_basis()`, is identical, and `aib_strategic_compacts.csv`
differs only in the order of SC-SEMIS's Managed coalition. So the memo content does not depend on this re-export.
The memos are rebuilt once, on the 14 December posture, by PR #425, which is merged into this branch;
`npm run check:memos` and `brief.test.ts` are run on the result.
