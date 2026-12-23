# Transition additionality in the portfolio allocation model

Status: design plus a working overlay (2026-12-11). The overlay is `ta_portfolio_overlay()` and `ta_fiscal_by_class()` in `R/climate_additionality/ta_lens.R`. Nothing in `R/portfolio/` has changed: PR #414 is open on those files.

## Where it fits

The portfolio model (`docs/portfolio/PORTFOLIO_MODEL_SPEC.md`) already deals with additionality, but at a different level from TAF:

| Level | Question | In the model today | TAF analogue |
|---|---|---|---|
| Project (financial) | Would the plant have been built without the package? | `additionality` = (P_policy − P_counterfactual) / P_policy in `pm_econ.R` | Not a TAF measure. TAF assumes it. |
| Technology (climate) | Is the abatement beyond what current policy delivers anyway? | Missing | Transition Potential and Efficiency (this lens) |
| Action (catalytic) | Does the package move the whole technology: costs, capital, markets, supply chains, politics? | Partly: `learning`, interactions, compacts | Project Factor |

`emissions_mt` is an intervention input, scaled by tranche decay but not by `additionality` (`pm_scenario.R`). Its definition isn't written down anywhere. **First fix:** document that `emissions_mt` is lifetime abatement from *additional* capacity, as the economics layer already implies for `econ_benefit_pv`.

## Proposed integration, in order

**1. Overlay and reporting (built, report-only).**
- Each intervention gets the AIB sector of its capability, from the cell slug. It also gets that sector's lens class (`ta_class`), share (`ta_share`) and `transition_mt = emissions_mt × ta_share`.
- Upstream cells take the reading of the sector they serve (`upstream_serves`: battery materials and cells → electric vehicles). Shares that are unknown stay NA, never 0.
- `ta_fiscal_by_class()` splits a portfolio's budget-scored cost by class. This is TAF's warning to policymakers: money spent where the baseline already delivers most of the potential risks "runaway spending on already commercially viable technologies".
- Output to add in `pm_analysis.R` once PR #414 merges: a "fiscal by additionality class" table beside the dividend and frontier outputs.

**2. A transition metric (small engine change, after PR #414).**
- Add `transition` beside `emissions` in `pm_model.R`. It needs a metric row (`transition_mt × decay × sign`), an epsilon floor `transition_min`, and a weight key in the `weighted` objective, labelled normative like the others.
- `pm_frontier_epsilon()` can then trace net value against transition-weighted abatement, next to the existing value-emissions curve. The gap between the two curves shows how much of a portfolio's climate case sits on technologies the baseline already carries.
- **Never add `transition_mt` to net value or to the security metrics.** It is one more outcome, kept separate like jobs and affordability.

**3. A phase-down guard (scenario switch).** `climate_guard: flag | exclude` would act on interventions whose capability maps to a Phase-down sector (unabated coal or gas, oil). The default is `flag`, which reports them. `exclude` removes them from the candidate set. This mirrors the TAF rule that a fossil technology can't earn its way up on project attributes alone.

**4. A project layer (data first, objective later).** Add optional columns to `interventions`:
- for each of the five attributes (`pf_cost`, `pf_capital`, `pf_markets`, `pf_supply_chain`, `pf_political`), a constraint score (1–5) and a project agency rating (low, moderate or high);
- `pf_rationale`, which is required whenever a score is given.

The model would report a Project Factor (weights = constraint × agency) and, where the technology has an efficiency value, an acceleration score. It stays report-only until NEIS has scored a set of packages and checked the scores for consistency. Inventing scores would break the model's "no invented data" rule.

The AIB adds something here that TAF doesn't have. One TAF project usually has *low* agency over "infrastructure & supply chains", but a compact or a joint package is built to move exactly that constraint. Scoring compacts as actions is where the AIB and TAF meet most directly.

## What the US pilot shows (run 2026-12-11)

`config/portfolio/pilot_us` has 37 curated packages over 11 capabilities:

| Lens reading | Packages | Capabilities |
|---|---|---|
| Partly additional (EVs, share 0.70) | 21 | REE separation, REE magnets, graphite, cathode, cells |
| Partly additional (nuclear, share 0.41) | 2 | Advanced nuclear manufacturing |
| Enabling (storage, share 0.53) | 2 | Battery storage deployment |
| Not assessed | 12 | GOES, transformers, transmission (no grid series); advanced manufacturing R&D (no sector) |

What this means:
- **The lens hardly separates this pilot.** It is a supply-chain security portfolio. Its climate value depends on the deployment it supplies, and the technology-level share reads that deployment as half-delivered by the baseline.
- **For upstream packages, climate additionality is a project-level question.** Does a domestic graphite plant make EV deployment happen that otherwise wouldn't, for example by easing a binding supply constraint? That is TAF's "infrastructure & supply chains" attribute, the project layer in step 4, not Transition Potential.
- **None of the pilot's packages touches a mostly-additional technology.** If NEIS wants climate additionality to shape the portfolio, the candidate set has to reach beyond the AIB basket (clean steel, cement, carbon capture, hydrogen) or into storage and grid deployment. That's a scoping decision, not a model change.
- `emissions_mt` is blank for every pilot package (all are data gaps), so `transition_mt` can't be computed yet. The overlay already runs and returns NA for them.

## Guardrails

- **BNEF readings are private.** The BNEF layer gives a US-specific share, potential and efficiency for each power sector, plus World-level lever efficiency, including for carbon capture and hydrogen. Portfolio outputs are versioned (`.gitignore` keeps `outputs/portfolio` tracked), so any run that uses BNEF classes must write to a private folder, never to the versioned outputs. Committed runs use the open IEA lens.

- Rhodium's scores never enter the model unless the NEIS–Rhodium agreement allows it. If they do, they go in as a licensed input outside the public repo (as with BNEF).
- The lens is World-level. A US-specific class needs a US potential path, which the WEO regional free data doesn't have (no NZE).
- Security, competitiveness and climate stay separate objectives, explored with epsilon constraints. No single weight vector is privileged.
