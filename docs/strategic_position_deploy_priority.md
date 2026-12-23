# Deploy priority: High / Medium / Low for Deployment & Use

Status: phase 1 prototype (2026-12-11).
- The rule runs beside Accelerate/Watch on an existing engine run, for review. The engine hasn't switched yet.
- User decision (2026-12-11): **High/Medium/Low replaces Accelerate/Watch** for Deployment cells. It accounts for security, demand and climate.

Code: `R/strategic_position/deploy_priority.R`, `config/deploy_priority.yml`, `scripts/64_build_deploy_priority.R`.
Tests: `tests/testthat/test-deploy-priority.R`.
Climate input: the transition additionality lens (`docs/transition_additionality/README.md`).

## The rule

Each Deployment cell (country × technology) is read through three lenses. Each lens is strong, weak or not assessed; not assessed is never treated as weak.

| Lens | Strong when | Source |
|---|---|---|
| **Security** | The deployment case "security" is material and in the top half of the technology (`dn_case_security ≥ 0.5`) | Import displacement, fuel-supplier risk, electricity imports, firm capacity (`deployment_need.R`) |
| **Demand** | The same bar for the deployment case "demand" | Demand and output growth, EV share growth, target shortfall, access gap |
| **Climate** | Most of what Net Zero needs there is beyond the baseline (share ≥ 0.5) **and** an extra unit buys real abatement there | Transition additionality lens. Details below. |

How the climate lens reads each case:
- **Solar, wind, nuclear and geothermal in the 23 economies BNEF NEO models:**
  - share = BNEF Net Zero vs Economic Transition capacity in 2050;
  - value = efficiency (Mt CO2 per $bn of power-plant investment) at or above the technology's median across those 23.
- **Solar and wind elsewhere:** the IEA World share, plus a fossil share of the country's generation of at least 20%, so the extra clean power displaces fossil generation.
- **Nuclear and geothermal elsewhere:** context only. They depend on siting and resource, so the world share isn't country evidence.
- **EVs and hydrogen:** the BNEF national share (EV car fleet, electrolyser capacity). Elsewhere the world share is context only, because it's the same for every country.
- **Batteries and grid:** the strongest climate reading of solar and wind in the same country.
- **Coal, gas and oil:** never strong. A deep-decarbonisation path phases them down.

The priority:
- **High:** two or three strong lenses.
- **Medium:** one strong lens.
- **Low:** no strong lens.
- **Not assessed:** neither security nor demand is assessed. Climate alone never rates a cell.
- **Fossil cap:** coal, gas and oil can't rise above Medium (`fossil_cap`; set it to null to switch the cap off).

Each cell also carries a reason in plain words, for example "Strong on security and climate; demand not assessed".

## Phase 1 result (engine run of 2026-12-11, NEIS method fixes; 2,409 Deployment cells)

|  | Was Accelerate | Was Watch | Was not assessed |
|---|---|---|---|
| High | 230 | 165 | 34 |
| Medium | 243 | 530 | 74 |
| Low | 24 | 432 | 9 |
| Not assessed | 17 | 42 | 609 |

Totals: 429 High, 847 Medium, 465 Low, 668 Not assessed (climate share read cumulatively over 2026–2050; user decision 2026-12-11).
- 165 cells that were Watch become High: two strong lenses that the single deployment-need cut didn't reward.
- Reading the share cumulatively instead of at 2050 moved 10 cells. US, Japanese and Brazilian EVs gained a strong climate lens, because a baseline that catches up only late still leaves years of extra abatement. Thai and Turkish solar fell just under the 0.5 bar.
- 24 cells that were Accelerate become Low: their need was in the policy-gap or system families, with no strong security, demand or climate case.
- 59 cells that were Accelerate or Watch become Not assessed: they have deployment need but no security or demand case. **This needs a decision** (see below).

## Phase 2: the engine switch (in progress, branch feat/deploy-priority)

**Done (2026-12-11).**
- **Engine:**
  - `scripts/26` attaches the priority (`dp_attach()`) after deployment need. It reads `aib_sectors.csv` and, when present, the private BNEF lens, and carries only categorical readings.
  - `decision_engine.R`:
    - Deployment choices are `deploy_high`, `deploy_medium` and `deploy_low`, and `deploy_mode` equals the choice.
    - Watch stays for the supply-chain stages.
    - There's no deployment borderline any more.
    - The trace step is `deploy_priority`, and the reason is "Deploy: High priority. Strong on …".
- **Consumers updated:**
  - policy design: High and Medium keep Accelerate's moderate, permeable fence row; Low gets the plain Deploy row;
  - posture variants, yards (High and Medium medium, Low large) and trade-restrictiveness verdicts;
  - policy alignment: High and Medium are judged for a deployment gap; Low is judged like Watch;
  - QC invariants and sensitivity, and the choice diagnostics labels.
- **Engine tests:** 12 test files pass.
- **Real-data check:** re-running the choice step on the 2026-12-11 engine table gives 417 High, 827 Medium, 462 Low and 648 Not assessed at Deployment (55 excluded). No supply-chain choice changes.

**Done (2026-12-12): posture export and Explorer (schema 3).**
- **Names.** The Explorer convention keeps the family word "Deploy" out of choice labels, so the three levels are **High / Medium / Low deployment priority**. The long form is "High deployment priority · Medium fence". The engine's reasons use the same names.
- **Export:**
  - `posture_export.R` writes schema 3, with invariants: no Watch at Deployment, and the priority only at Deployment.
  - Each Deployment detail carries `deploy_lenses`, a categorical string such as "s;w;na:bnef_national" (no BNEF values).
  - `scripts/91` lists the new choices in the manifest.
- **Dashboard:**
  - The contract reads schema 3 only. Any other version is refused, so the shipped bundle must be re-exported.
  - The vocabulary rule was updated to record the user decision.
  - Grammar colours: High is brand green `#a3b63b`; Medium is olive `#8b9d17`, a stylesheet token, not yet run through the colour-blindness validator; Low shares Watch's grey and its hairline outline.
  - Fences: High and Medium sit in the medium fence, Low in the low fence ("Keep open").
  - The reasons show the lenses; the drawer, fence sections, sector card and takeaways, glossary, methods page and QC rule port are all updated.
  - Sector scatter: no region labels at Deployment, since no need threshold decides.
- **Tests:**
  - Dashboard typecheck is clean.
  - The dashboard suite passes apart from the tests that read the shipped schema 2 bundle in `public/data/posture`: rapid fire, the QC brief, snapshot, golden cases, reasoning on the shipped campaign, sensitivity, review data, provenance, the shipped-bundle QC and rule reproduction, and the three `real.*` tests.
  - R posture export tests pass.

**Left:**

Start from current main. PR #415 changed `decision_engine.R` after this branch was cut.

1. **Engine.** In `decision_engine.R`, Deployment cells read `deploy_priority`. Then:
   - `SP_DEPLOY_MODES` becomes `high`, `medium`, `low`;
   - the watch reasons and `deploy_case` become the lens readings and reason;
   - the borderline band moves to the lens bars;
   - the fence for Deployment cells is the priority itself.
   
   `scripts/95` must pass the fossil share and the lens inputs, and `scripts/26` must read the lens outputs.
2. **Climate inputs in the pipeline.** `scripts/63` runs before `26`. BNEF-derived lens *classes* may enter the engine, as the deployment case tag does today, but raw BNEF values, shares and efficiencies must never reach exports or committed diagnostics.
3. **Exports and Explorer.** These all read `accelerate` and `watch` and need the new levels and copy:
   - the posture export (`R/dashboard/posture/posture_export.R`, `scripts/91`);
   - the dashboard: `dashboard/src`, about 100 files, covering the posture contract, grammar, fences, CellDrawer and derive, plus the vocabulary (`src/content/vocabulary.ts`). The Explorer is the vocabulary reference.
4. **Documents built from posture:** the country briefs (`R/dashboard/country/*`), partnership memos (`R/partnerships/pm_*`), policy register and policy design, fantasy draft cards, QC data checks and sensitivity, and the portfolio model's `aib_posture` (`Accelerate`).
5. **Tests and reviewed cases:** strategic position tests, dashboard fixtures, and the golden cases that name Accelerate/Watch, which need re-approval by NEIS.

## Decisions still open

1. **Cells with deployment need but no security or demand case** (59 cells). Should they stay Not assessed, or should the policy-gap and system families count as a fourth lens?
2. **The fossil cap.** Keep coal, gas and oil at Medium or below, or let security and demand alone lift them to High?
3. **Thresholds.** The case bar (0.5), the climate share (0.5), BNEF's median efficiency bar and the 20% fossil share are all first settings, set in `config/deploy_priority.yml`.
