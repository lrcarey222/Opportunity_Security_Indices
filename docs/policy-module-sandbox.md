# Policy against strategy: pilot AIB Explorer module (sandbox)

A pilot policy module for the AIB Explorer, kept as a sandbox for review at **`/lab/policy-module`**. It has no tab and
no link from the Explorer. It asks one question: **is industrial policy where the strategy says it should be?**

## What it shows

- **By country**: one country across the 11 technologies and six stages. Each box reads the cell's policy against
  the chosen goal (gap, or the policy level). Below it: the largest gaps, and a panel that reads a picked cell against
  all four goals, with its AIB roles and the policies doing the most there.
- **By sector**: one technology across the 19 countries (all six stages, or one), ordered by gap, by policy level or
  by name.
- **Methodology, step by step**: one cell in eight steps.
  1. Context.
  2. The need profile.
  3. The records that reach the cell.
  4. One policy's 100-point score.
  5. Contributions and constraint coverage.
  6. Strength.
  7. Support intensity.
  8. The gap to each goal.

  Steps 1-7 load the cell's country bundle from the policy-strength lab.

## Measures and goals

The **measure** is policy strength (need-weighted coverage of the cell's constraints) or support intensity (how
much active support reaches the cell, whatever its fit). Both come from the policy-strength module (methodology 0.10.0,
`docs/industrial-policy-strength-methodology.md`).

Each **goal lens** turns another module's goal into a required level on the same 0-100 scale
(`config/policy_module/goal_lenses.yml`):

| Lens | Source | Required level |
|---|---|---|
| Strategic need | Country module: the node's need (supply-chain need, or deployment need at Deployment & Use) | 60 when need >= 0.67, 35 when >= 0.40, else 15 |
| Country choice | Country module: the node's choice | Secure, Catch Up, Accelerate 70; Preserve 45; Partner 30; Watch 15 |
| Competitiveness | Policy-strength module: position x intent of the AIB choice (producing stages) | leader 25, contender 45, lagging 70, absent 85, declining 15, x 1.0 or 0.3 |
| AIB role | AIB module: the country's roles in candidate compacts | build roles 60 at the node's stage; technology / development roles 40; demand anchor 50 at Deployment & Use |

Gap = max(0, required - measured). Classes: large gap (>= 30), partial gap (>= 10), roughly meets, beyond the goal
(20 or more above), goal asks little (required <= 25), no goal for this cell.

AIB compacts are built on finer technologies (cells and packs, magnets, transformers, and so on).
`config/policy_module/aib_tech_crosswalk.csv` places them on the 11 headline technologies. Semiconductors, power
electronics, heat pumps and controls have no headline technology and are left out. Strategic compacts (SC-*) are not
used yet.

## Build

```
OPSI_IPS_PROCESSED_DIR=<ipstrength>/data/processed/industrial_policy Rscript scripts/46_build_policy_module.R
```

This reads `<set>/cell_scores.csv` from scripts/44 and the set bundles in
`dashboard/public/data/policy-strength/`. It also reads the posture core and the AIB compacts that ship with the
dashboard (through their manifests). It writes `dashboard/public/data/policy-module/policy-module.json` (about
1.2 MB). The pure join is in `R/policy_module/pmod.R`. Tests: `tests/testthat/test-policy-module.R` and
`dashboard/src/policyModule/policyModule.test.tsx`.

## For review

- **Required levels:** these are normative starting points, especially choice -> level and role -> level.
- **Crosswalk:** whether magnets and rare earths belong on both EVs and Wind, and whether motors belong on EVs.
- **Demand anchors:** whether they should ask for deployment policy, or for nothing.
- **Comparison with the Country module:** the Country module already has its own policy-alignment read, from
  PAMS / NIPO percentiles. The panel shows it beside the new reading, so the two can be compared.
- **Coverage:** 19 countries (the G20 members; no EU-level set). The policy records are drafts, and many facts are
  marked "verify".

## In the Explorer's Country and Sector pages (2026-12-04)

scripts/46 also writes small slices to `dashboard/public/data/policy-strength/explorer/`: an `index.json`, one
`country-<ISO3>.<hash>.json` per economy and one `sector-<slug>.<hash>.json` per technology (pure functions in
`R/policy_module/pmod_explorer.R`). The Explorer reads them in two existing sections; neither adds a module:

- **Country profile, "Is policy focused on the right places?":** a card under "What government is doing", showing
  policy strength or support intensity for each step. Each step is coloured by its gap to the economy's own choice.
  The card also lists the steps furthest short of the choice and the steps with heavy support but a weak fit. Picking
  a step reads it against every goal and lists the programmes doing the most there.
- **Sector profile, Policy activity:** for the technology and stage, every G20 economy's policy strength (with its
  range), its support intensity, and its gap to its choice. On a country-in-sector page, only that economy's reading.

Both cards load lazily (their own code chunk and data), so the profiles' first-view budgets do not grow. Economies
outside the G20 get a one-line note.
