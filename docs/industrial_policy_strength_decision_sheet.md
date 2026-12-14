# Industrial Policy Strength: decisions for NEIS before the US pilot (methodology 0.2.0)

Each item has a proposed default. Answer each with **accept**, **alternative** or a comment. Items marked ★
change pilot scores the most. Files: `config/industrial_policy/` (profiles, matrices), `data/reference/industrial_policy/us_pilot/contexts.csv` (maturity).

## A. Scope

| # | Decision | Proposed default | Alternative | What changes |
|---|---|---|---|---|
| A1 ★ | Granularity of need profiles | One profile per technology x stage cell, as the HS6 master defines it | One profile per AIB sub-sector node (GOES apart from copper smelting) | Grid \| Refining now blends copper, aluminium, GOES and cable materials; Solar \| Refining blends polysilicon and wafers |
| A2 | Whose profiles | Global profiles (drafted from US evidence), country overrides allowed | US-only profiles for the pilot | Whether the weights travel to other countries unchanged |
| A3 | Cells with no direct repo evidence (Solar Extraction, Solar Recovery, Grid Recovery) | Keep, flagged low confidence | Drop from the pilot | Pilot size: 18 or 15 cells |

## B. Gateway constraints (the constraint that caps a cell at 50 while uncovered)

| # | Cell | Proposed gateway (weight) | Alternative | Evidence |
|---|---|---|---|---|
| B1 ★ | Batteries \| Assembly (cells) | Demand creation (0.25) | Learning-curve cost gap | Joint venture dissolved, contracts ended, layoffs (CBAT-17/18/31) |
| B2 | Batteries \| Refining | Demand creation: qualification and offtake (0.20) | Import dependence | Qualification samples, anchor offtakes (CBAT-22/23) |
| B3 | Solar \| Assembly | Import dependence on cells (0.25) | Import price competition | 61 GW module vs 10 GW cell capacity (CSOL-24) |
| B4 | Electric Grid \| Refining | High capital cost (0.20) | Import price competition (copper TCs at zero) | UJ-017/018, CCRM-04 |
| B5 | Batteries \| Deployment | Market design (0.20) | Network coordination | Workbook storage revenue gap |
| B6 | The other 13 cells | As drafted in `need_profiles.csv` | Comment per cell | Rationale and sources on every row |

## C. US maturity calls

| # | Cell | Proposed | Alternative | What changes |
|---|---|---|---|---|
| C1 ★ | Electric Grid \| Refining | Mature (established but thin) | Scale-up (the task is expansion) | A capital grant's maturity fit goes from 1/3 to 2/3 |
| C2 | Batteries \| Components (packs) | Scale-up | Mature (the AIB's trade-based 0.30 world share) | Fit of production credits and trade remedies |
| C3 | Solar \| Refining | FOAK, judged on the binding product (wafers) | Mature (polysilicon) | Rule for mixed cells: judge maturity on the binding product |

## D. Missing instrument types (no instrument rated 3 for a constraint in the profiles)

| # | Proposal | Covers | Source |
|---|---|---|---|
| D1 ★ | Add **policy certainty device**: legislated trajectories, grandfathering, safe harbours, change-of-law protection | Regulatory uncertainty (in 13 of 18 pilot profiles) | Handbook 18.2, 18.6, 18.8; IRS Notice 2026-15 (CSOL-12) |
| D2 | Add **payment security / credit enhancement**: escrow, payment guarantees, creditworthy intermediary offtaker | Counterparty credit risk (the SMR profile; none of the 18 pilot cells, so it can wait) | Handbook 9.1-9.6 |

## E. Open matrix judgements (proposed values; today they are unknown)

| # | Pair | Proposed | Why |
|---|---|---|---|
| E1 | Carbon pricing x import price competition | 1 | Helps only with a border adjustment; record the adjustment as evidence |
| E2 | Trade remedy x learning-curve cost | 1 | Buys time but does not reduce cost |
| E3 | Supplier development x import dependence | 2 | Builds domestic suppliers of concentrated inputs when targeted at them |
| E4 | Export finance x import price competition | 1 | Offsets subsidised rivals in third markets only |
| E5 | Export / investment controls (rows, 3 null maturity cells) | Keep low-confidence ratings; score only with record evidence | Contested: protects know-how, can deter partners |

## F. Method choices carried over from 0.1.0

| # | Choice | Proposed | Alternative |
|---|---|---|---|
| F1 | A headline score needs materiality evidence | Keep | Headline on Fit alone (inflated thin records: DOE loans 81 with no size evidence) |
| F2 | Tariffs and content rules rated "directly appropriate" at no maturity | Keep | Rate 3 at scale-up |
| F3 | Below-cost import competition separate from import dependence | Keep | Merge (handbook ch.8 treats them together) |
| F4 | Gateway cap 50 below 25% coverage; indirect reach worth half | Keep | Other values, tested in the pilot |
| F5 | Watch cells have no stated objective, so the objective match is not checked | Keep | Treat Watch as a deployment objective |

## G. Methodology 0.6.0 proposals (2026-11-26), awaiting NEIS review

Applied after the Japan and Korea runs, at the request of the project lead ("maturity shouldn't just be TRL; it
should be global competitiveness"):

- G1. Competitive position as a second maturity axis (leader, contender, lagging, absent, declining), derived from
  the AIB competitive-position score relative to the cell leader and trade momentum; analyst overrides allowed.
- G2. Instrument basis and position fits in `fit_instrument_position.csv` (for example production incentive 1 / 2 /
  3 / 2 / 0; tariffs 1 / 2 / 3 / 1 / 1; export finance 3 / 3 / 2 / 1 / 1).
- G3. Additionality default by position when the record gives none (leader windfall ... lagging catalytic).
- G4. Newly rated pairs: price floor / CfD x counterparty risk 3, x capital cost 2, x market design 2;
  procurement x capital cost 1; strategic stockpile x Deployment stage 0 -> 1.

## H. Methodology 0.7.0 proposal (2026-11-26), awaiting NEIS review

- H1. Demand base per producing cell (established / partial / blank), raised by the project lead: Japan and Korea
  have strong demand from existing industries, so demand creation is unlikely to be their gateway. Established
  scales demand creation x 0.25 and moves the gateway to the cost gap; partial x 0.6. The US calls change two
  NEIS-accepted pilot technologies: Electric Grid producing cells are established (utility backlogs) and Batteries
  partial. Reviewers should confirm the calls in each `contexts.csv` (`demand_base`, `demand_base_rationale`).

## I. Methodology 0.8.0 proposal (2026-11-26), awaiting NEIS review

- I1. Competitiveness gap beside the AIB policy gap, raised by the project lead: required strength by competitive
  position (leader 25, contender 45, lagging 70, absent 85, declining 15) x intent from the AIB choice (catch up /
  preserve / accelerate 1.0; secure, partner, watch, not assessed 0.3); classes security-led / beyond need / not
  needed / needed but missing / partly met / roughly met. Calibrate the levels against known catch-up packages.

## NEIS answers (2026-11-25), applied in methodology 0.3.0

| Items | Answer | Applied as |
|---|---|---|
| A1-A3, B1-B6, C1-C3 | Accept | Pilot need profiles and US maturity calls marked `accepted` |
| D1 | Alternative | No new instrument type; regulatory uncertainty is a design attribute judged by each policy's certainty sub-score (`coverage_mode = design_attribute`), removed from all need profiles, remaining weights rescaled to 1 |
| D2 | Accept | Payment security / credit enhancement deferred (counterparty risk is not in a pilot cell) |
| E1-E4 | Accept | Matrix values set: 1, 1, 2, 1 |
| E5 | Accept | Export / investment control rows `accepted`; their three null maturity cells stay open on purpose |
| F1 | Alternative | Materiality no longer required for a headline (binding constraint, maturity and stage still are) |
| F2 | Alternative | Tariffs and domestic-content rules rated 3 at scale-up; still 1 at mature and 0 before FOAK |
| F3, F4 | Accept | Unchanged |
| F5 | Alternative | Watch cells take a deployment objective in `us_pilot/contexts.csv` |
