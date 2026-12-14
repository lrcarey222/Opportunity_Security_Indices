# What explains US tariffs on electro-industrial goods?

This report tests six candidate explanations of how US tariffs vary across the suppliers and products of the
electro-industrial stack, as of the 4 December 2026 policy snapshot. NEIS, 12 November 2026.

- **Plan.** Written before any estimate and revised twice after independent review, each revision before its own
  estimates: [ANALYSIS_PLAN.md](ANALYSIS_PLAN.md).
- **Code.** The scripts are `scripts/trade_fence_explainer/10_tri_regression.R` (data and primary tests),
  `11_tri_regression_robustness.R` (robustness, leave-one-out, exploratory checks and the bridge table) and
  `12_tri_regression_summary.R` (verdicts, QC and chart data). The functions are in
  `R/trade_fence_explainer/tri_regression.R`, with unit tests in `tests/testthat/test-tri-regression.R`.
- **Numbers.** Every result below is in a CSV in this folder. Two design facts are documented in ANALYSIS_PLAN.md:
  the HS6 codes shared between cells, and the referee's Monte Carlo of the analytic p-values. The first run and
  revision R1 are kept in `history/`.

## Summary

- **None of the six explanations is supported by the 2025-26 tariff increases.** The strict test requires a
  Holm-adjusted bootstrap or permutation test that still holds without China and without the most influential partners.
  The six explanations are geopolitical conflict, supply-chain vulnerability, industrial competition, market access and
  deployment, balance of trade, and investment leverage.
- **What varies is the product.** Which technology and stage a pair belongs to explains 58% of the variation in the
  2025-26 increases across 622 supplier-product pairs. Which supplier explains 9%. Within a product, most of the
  difference between partners comes from the HS10 lines they ship (product composition: Section 232 lists, the
  forced-labour action's exemptions), not from how the US treated them.
- **The structure follows instruments, not motives** (section 3.5, descriptive).
  - Section 232 coverage decides which products are taxed: without the 2025-26 Section 232 actions, the spread between
    products shrinks by 84%.
  - Exemptions keep raw materials and fuels near zero.
  - Between suppliers, a common forced-labour baseline is adjusted by deal status: tiers and caps.
  - Three named targets carry their own instruments: China's four-year review, Brazil's Section 301 action, and
    Russia's column 2 rates.
- **Reciprocity is the only explanation with the expected sign at p < 0.05, and it is fragile.**
  - Partners that charge higher tariffs on US goods saw slightly larger partner-specific increases: +1.3 tariff-index
    points per standard deviation (4.4 points of the partner's tariff). Bootstrap p is 0.041; Holm-adjusted p is 0.24.
  - It fails in 10 of 27 robustness checks, including four of the five alternative measures of market access.
  - It disappears without the 2025-26 Section 301 actions, and it is also present in the 2024 tariffs.
- **Industrial competition runs the opposite way to the hypothesis.** Within a product, partners with a stronger
  competitive position saw *smaller* increases: −2.5 points per s.d., p 0.006, Holm 0.045.
  - It holds in 6 of the 7 checks that change the outcome or the sample. (Twenty of the 27 checks change other
    explanations' measures and leave this estimate largely unchanged.)
  - It is mostly product composition, and it was not present in 2024.
- **China's wall is old and new.**
  - Within products, China's 2024 tariff index was already 13.3 points above other partners'.
  - In 2025-26 China had the largest partner-specific increase of any partner (+4.2 points, from the Section 301
    four-year-review steps on EVs, batteries, solar, critical minerals and steel). Its product mix pulled the other way,
    so its net increase was +1.8.
  - Geopolitical distance as such (UN votes) predicts nothing.
- **No sign of the other explanations.** The balance of trade (the April 2025 deficit rule), investment pledges and FDI,
  supply-chain vulnerability and US deployment need show nothing.
  - These nulls cannot rule out effects smaller than 2-6.5 index points per s.d.
  - For the supplier explanations that limit comes from the 21 policy units; for the product explanations, from the 35
    cells in 9 technologies.
- **The answer changed under review, and why it changed is itself a finding.** The first run found nothing. The first
  revision found "Supported" reciprocity. The second revision showed that the first revision's result came from three
  things: measuring China's barriers without its retaliatory tariffs, counting product composition as partner treatment,
  and an approximate statutory rate. The bridge table (section 5) moves one step at a time.

## 1. Question and design

**Question.** Did US tariffs rise more in 2025-26, or do they stand higher now, where each candidate explanation
predicts? These are associations, not motives. A tariff that falls on a high-deficit supplier may have been set for
another reason that correlates with the deficit, and the deals that set many 2025-26 rates bundled several aims
together. The instruments' own stated aims are in chart 09 of the explainer.

**Unit and sample.**
- A pair of supplier and product cell, where a cell is one technology at one supply-chain stage (for example, Korea x
  battery components).
- The suppliers are the 30 largest, less Taiwan, which has no UN votes and no US-weighted tariff data. The nine EU
  members form one policy unit, because the EU negotiates US tariff terms as one.
- A pair enters when 2024 US imports from the supplier in the cell are at least USD 1 million. That gives 643 pairs
  outside Taiwan. The 21 pairs in the two Recovery cells (batteries, oil) drop out because they have no
  competitive-position data. That leaves 622 pairs: 29 suppliers in 21 policy units, and 35 cells in 9 technologies.
- An HS6 code that sits in k cells counts 1/k in each (91 of the 232 codes are shared), so shared imports count once.

**Tariff measure.** The Waugh Trade Restrictiveness Index (TRI), sqrt(sum w t^2 / sum w), over the pair's HS10 lines.
- **Weights (w):** 2024 US imports by line, fixed before the 2025-26 tariffs.
- **Rate (t):** the statutory rate on the date, without AD/CVD: the 2024 rate plus the Trade War Tracker engine's added
  duty, with three corrections:
  - the 2018-24 Section 232 duty embedded in the 2024 rate is taken out before the current rate is added;
  - the Section 201 solar safeguard, which ended on 6 February 2026, is taken out;
  - China's Section 301 four-year-review steps, which the engine omits, are added. The codes and rates come from FR
    2024-21217 and 2024-29462 and were independently verified line by line.
- **The date.** "4 December 2026" is the explainer's policy snapshot: measures in force or scheduled for that date, as
  known on 10 November 2026.

**Three families of tests.**
1. **Primary.**
   - The supplier explanations (geopolitics, market access, balance of trade, investment leverage) are tested on the
     *partner-specific* part of the 2025-26 increase. Each line's added duty is split into a common rate (the median
     across partners other than China) and the partner's own deviation from it. The partner-specific part is the
     pair's 2026 index minus its index with every line at the common rate. This takes product mix out of the
     comparison: a partner whose lines carry high duties for everyone does not look singled out.
   - The product explanations (vulnerability, competition, deployment need) are tested on the whole increase.
2. **Total change.** Every explanation on the whole 2025-26 increase.
3. **Level.** Every explanation on the 4 December 2026 index, which includes the 2018-24 measures.

### Table 1. The six explanations and their measures

| Explanation | Main measure (expected sign) | Other measures in the group | Varies by | Source |
|---|---|---|---|---|
| 1 Geopolitical conflict | Distance between the partner's and the US's UN General Assembly ideal points, 2019-23, averaged over the policy unit (+) | | partner | Bailey, Strezhnev and Voeten, V39.0 |
| 2 Supply-chain vulnerability | US supply-chain need of the cell (either sign) | Concentration (HHI) of US imports in the cell; the partner's share of US imports in the cell, 2024 | cell; pair | NEIS posture engine; US Census |
| 3 Industrial competition | Strategic Industrial Value of the cell (+) | US competitive position; the partner's competitive position, both without the engine's 2025 export momentum | cell; pair | NEIS posture engine |
| 4a Market access (reciprocity) | Tariff the partner applies to imports from the US: effectively applied, weighted by imports from the US, all products, 2022. China's includes its retaliatory tariffs: 20.2% against 5.5% without (+) | | partner | WITS / UNCTAD TRAINS; PIIE |
| 4b Deployment need | US deployment need of the technology (−) | | technology | NEIS posture engine |
| 5 Balance of trade | The April 2025 rule, max(10%, 50% x (M − X) / M), on 2024 goods trade with FOB imports (+) | US balance with the partner in the cell, 2024 | partner; pair | UN Comtrade |
| 6 Investment leverage | 2025-26 pledge to invest in the US, log (−) | Rank of the partner's direct-investment position in the US by ultimate owner, 2024; its clean-tech plants in the US in the technology announced before 2025 | partner; partner x technology | White House and partner-government texts; BEA; NEIS clean-tech FDI tracker |
| Controls | log two-way goods trade with the US; US FTA partner; whether the FDI tracker covers the technology; stage | | | |

Continuous measures are standardized once, at their own level (each policy unit, country, cell or technology counted
once). Coefficients are TRI points per standard deviation.

## 2. Methods

**Supplier explanations.**
- They are compared within a product, using cell fixed effects.
- The joint test of each group is a wild cluster restricted bootstrap by policy unit, with Webb weights. The primary
  family uses 99,999 draws; the largest Monte Carlo standard error of a primary p-value is 0.0016.
- Intervals come from cluster-jackknife (CV3) standard errors by policy unit.
- Randomization inference over policy units is a second check.

**Product explanations.**
- The cell premia of a two-way fixed-effects model (each cell's index net of its supplier mix) are regressed on the
  cell variables. Each cell is weighted by the number of pairs behind its premium.
- p-values come from a studentized (HC3) Freedman-Lane permutation test. Deployment need varies only by technology,
  so it is permuted across technologies.
- The pair parts of explanations 2 and 3 (the partner's import share and its competitive position) are bootstrapped
  with both fixed effects. Each group's p-value is the Bonferroni combination of its two parts, and the reported
  variable is the part that carries the test.

**Multiple testing.** Holm across the seven tests of the primary family, and across all 21 tests for the secondary
families.

**Analytic p-values decide nothing.** In a Monte Carlo on this design, the two-way analytic p-values rejected 12-18% of
true nulls at the 5% level.

**Verdict rule.**
- *Supported*: Holm-adjusted p < 0.05; the hypothesised sign; and the same sign with p < 0.10 without China and without
  the one or two most influential policy units (for product explanations, technologies).
- *Suggestive*: p < 0.05 without all of that.
- *Not detected*: otherwise. Reported with the 95% interval and the minimum detectable effect (MDE) at 80% power.
- An explanation of the 2025-26 change that also predicts the 2024 index (p < 0.10, same sign) is flagged
  "also in 2024".

## 3. Results

### 3.1 What accounts for the variation (chart 10a)

**Table 2. Share of the variation in the tariff index across the 622 pairs explained by each model (R-squared)**

| Model | 2025-26 increase | Level, 4 Dec 2026 |
|---|---|---|
| Which product (technology x stage cell) | 58% | 53% |
| Which supplier | 9% | 15% |
| Both together | 63% | 65% |
| China alone (one dummy) | 0.0% | 3.7% |
| The six explanations, with controls and stage | 36% | 42% |
| Controls and stage alone | 16% | 18% |

The 2025-26 increases differ mostly by product. Within a product, partners' increases still differ, but mostly because
they ship different HS10 lines. If every partner faced the common rate on each line, the within-cell variance of the
increase would be 86% of what it is. The partner-specific part alone carries 21%; the two parts covary negatively
(`change_decomposition.csv`). This is why the supplier explanations are tested on the partner-specific part.

**China (`china_premium.csv`).** These are China's premia within products, from a two-way fixed-effects model. This
descriptive table uses every in-sample pair (662 pairs, 30 partners including Taiwan and the Recovery cells), not only
the estimation sample.

| Outcome | China's premium | China's rank among 30 partners |
|---|---|---|
| 2024 index | +13.3 | 2nd |
| 2025-26 partner-specific increase | +4.2 | 1st (the four-year-review steps) |
| 2025-26 composition | −2.4 | |
| 2025-26 total increase | +1.8 | 8th |
| 4 December 2026 level | +15.0 | 1st |

Indonesia's and Vietnam's large 2025-26 increases (+5.7 points within product, on average) are composition (+6.1). Their
partner-specific part is −0.4.

### 3.2 The tests (charts 10b and 10c)

**Table 3. Primary tests of the 2025-26 increases**

| Explanation | Main measure (expected sign) | Effect per s.d. [95% CI] | p | Holm | MDE | Checks p < 0.05 | Leave-one-out p < 0.05 | Verdict |
|---|---|---|---|---|---|---|---|---|
| 1 Geopolitical conflict | UN-vote distance (+) | +0.85 [−2.2, 3.9] | 0.50 | 1.00 | 4.3 | 0 of 27 | 0% | Not detected |
| 2 Supply-chain vulnerability | partner's import share (either) | +1.28 [−1.3, 3.8] | 0.71 | 1.00 | 3.6 | 0 of 27 | 0% | Not detected |
| 3 Industrial competition | partner's competitive position (+) | **−2.54** [−4.1, −1.0] | 0.006 | 0.045 | 2.2 | 26 of 27 | 89% | Suggestive, opposite sign |
| 4a Market access (reciprocity) | partner's tariff on US goods (+) | +1.33 [−0.9, 3.6] | 0.041 | 0.24 | 3.2 | 17 of 27 | 62% | Suggestive, also in 2024 |
| 4b Deployment need | US deployment need (−) | −0.04 [−4.6, 4.5] | 0.98 | 1.00 | 6.5 | 0 of 27 | 0% | Not detected |
| 5 Balance of trade | April 2025 deficit rule (+) | −0.06 [−1.6, 1.5] | 0.92 | 1.00 | 2.2 | 0 of 27 | 0% | Not detected |
| 6 Investment leverage | pledge to invest in the US (−) | +0.31 [−1.8, 2.4] | 0.88 | 1.00 | 2.9 | 0 of 27 | 0% | Not detected |

How to read table 3:
- **p**: wild cluster bootstrap by policy unit (supplier explanations) or permutation (product explanations).
- **Groups 2 and 3**: the row shows the part that carries the test. For competition, the cell part (Strategic
  Industrial Value and US competitive position) has p 0.17 and the pair part p 0.003.
- **CI**: CV3 by policy unit, or HC3 across cells.
- **MDE**: in index points per s.d.
- **Checks**: the pre-registered kinds of robustness check (other outcomes, samples and measures).
- **Leave-one-out**: by policy unit (supplier explanations) or technology (product explanations).

Nothing is supported in the secondary families either; their Holm adjustment is across all 21 tests.
- **Total 2025-26 increase:** competition p 0.007, opposite sign; market access p 0.28.
- **Level:** competition p 0.006, opposite sign; market access p 0.009, Holm 0.15, also in 2024; balance of trade
  p 0.11.

### 3.3 Each explanation

- **Geopolitical conflict.** UN-vote distance predicts neither the increases nor the level. That holds for the 2019-23
  distance, for 2024 and 2025 votes, by country or by policy unit, and in every robustness check.
- **Supply-chain vulnerability.** Nothing.
  - The cell part (supply-chain need, import concentration) has permutation p 0.52.
  - The partner's import share has p 0.35.
  - Replacing need by the coercive share of US imports gives p 0.27.
  - Need is a within-cell percentile rank from the posture engine, so this test asks whether the US's *relative*
    vulnerability ranks predict tariffs. They do not.
- **Industrial competition.** The cell part (Strategic Industrial Value, US competitive position) is not detected
  (p 0.17). The pair part runs against the hypothesis.
  - Within a product, partners with a stronger competitive position saw smaller increases (−2.54 points per s.d.).
  - Of that, −1.99 is composition: strong competitors ship the lines with lower common increases. The other −0.55 is
    partner-specific (`exploratory_pair_decomposition.csv`).
  - It was not there in 2024 (−0.30, p 0.68).
  - The partners with the most leverage on this estimate are the EU and China.
  - The US did not reserve its 2025-26 increases for the partners best placed to compete with US industry. If
    anything, it went the other way, mostly through which products the actions covered.
- **Market access (reciprocity).** +1.33 points per s.d. on the partner-specific part, bootstrap p 0.041; randomization
  inference gives 0.078 and the between-unit premia regression (21 units) 0.024. It fails the strict test:
  - Holm-adjusted p is 0.24, and the CV3 interval includes zero.
  - It fails in 10 of the 27 checks:
    - four of the five alternative market-access measures (MFN, simple average, manufactures, the partner's own tariff);
    - without Canada and Mexico;
    - with AD/CVD.
  - It disappears when the 2025-26 Section 301 actions are taken out (p 0.72; an instrument decomposition, not one of
    the 27).
  - Dropping the units with most leverage in turn (China, Vietnam, Israel, Mexico) raises p to 0.31
    (`exploratory_drop_topk.csv`).
  - The same measure predicts the 2024 index (p 0.07), so it is not specific to the 2025-26 measures.
  - The dependence on the Section 301 actions fits one known case: Brazil's Section 301 action cites Brazil's
    preferential tariffs. The forced-labour tiers themselves are unrelated to partners' tariffs: zero-tariff FTA
    partners such as Australia and Singapore are on the 12.5% default tier.
- **Deployment need.** Nothing (permutation across 9 technologies, p 0.98). The MDE is large (6.5 points per s.d.)
  because the measure takes nine values.
- **Balance of trade.** The April 2025 rule does not predict the 2025-26 increases, partner-specific (p 0.92) or total
  (p 0.61). By the 4 December snapshot the reciprocal tariffs that used the rule had been struck down (February 2026),
  and the forced-labour tiers that replaced them do not use it. Against the level, the rule is positive (+2.4, p 0.11).
- **Investment leverage.** Pledges, FDI and clean-tech plants show nothing (p 0.88), including with a deal indicator,
  only tariff-linked pledges, or other FDI measures. Pledges were made inside 2025-26 deals, so even a detected
  association could not have shown that investment buys tariff relief.

### 3.4 Robustness

The battery has 27 pre-registered checks of each primary test (`robustness_tests.csv`):
- **Outcomes:** collected duty, 15 August statutory rates, with AD/CVD.
- **Samples:** without China, Canada and Mexico, or Russia; without the shared-line weights.
- **Measures:** alternative measures for every explanation.

Also run, and not counted as support:
- instrument decompositions (without the Section 232 or Section 301 actions, without Section 232 lines);
- outcome forms (the TRI of the added duty, the change in the mean squared rate);
- the 2024 pre-period;
- post-treatment and post hoc controls (log pair imports, the 2026 tier and cap dummies, GDP per capita).

These checks would weaken reciprocity further:
- without the Section 301 actions, p is 0.72;
- with the tier and cap dummies, p is 0.066;
- with GDP per capita, p is 0.063.

The competition result holds in all of them except one: with the Section 232 lines left out (run on the total change only), p is 0.10 and the sign reverses. Leave-one-out results are in `robustness_loo_summary.csv`.

### 3.5 How the tariff structure is built: instruments, not motives (chart 10d; descriptive)

None of the six explanations passes, so what does explain the differences? The structure reads as a sum of legal
instruments, each with its own scope. This section is descriptive: it shows *how* the structure is built, not *why*
policymakers chose it, and it is not a test under the analysis plan.

Chart 10d, `instrument_decomposition.csv` and `instrument_spread.csv` compare the average tariff added since 2024
(import-weighted, statutory rates) in three versions:
- with all measures;
- without the 2025-26 Section 232 actions: metals and derivatives, autos and parts, polysilicon;
- without the 2025-26 Section 301 actions: the forced-labour tiers and caps, the Brazil action and China's
  four-year-review steps.

The forced-labour duty does not stack on Section 232 goods. So without Section 232 it applies to them, and the two
effects are not additive.

**Table 6. Average tariff added since 2024, percentage points**

| | All measures | Without Section 232 | Without Section 301 |
|---|---|---|---|
| Extraction | 0.0 | 0.0 | 0.0 |
| Refining | 7.5 | 0.4 | 7.4 |
| Components | 18.5 | 8.8 | 14.3 |
| Assembly | 19.0 | 9.2 | 15.9 |
| Electric grid | 21.5 | 4.4 | 19.9 |
| Wind | 22.7 | 8.0 | 20.8 |
| Solar | 18.2 | 7.4 | 13.8 |
| Batteries | 28.4 | 17.9 | 19.5 |
| Oil / gas / coal / nuclear | 0.9 / 9.2 / 3.5 / 0.4 | 0.3 / 3.7 / 3.0 / 0.4 | 0.7 / 7.0 / 0.6 / 0.1 |
| China | 30.0 | 20.3 | 19.1 |
| Vietnam / Thailand | 22.4 / 20.1 | 11.6 / 11.0 | 15.0 / 11.1 |
| Mexico / Canada | 11.1 / 6.3 | 0.0 / 1.0 | 11.1 / 6.3 |

**1. Products: Section 232 decides which products are taxed.**
- The 2025-26 Section 232 actions make most of the difference between products. Without them, the spread of product
  premia (each product's increase net of its supplier mix) falls to 16% of what it is, an 84% reduction.
- Without the Section 301 actions the spread barely moves (108%).
- A product's Section 232 coverage (the share of its 2024 imports on Section 232 lines) explains 68% of the product
  premia. Stage explains 34%; both together explain 71%.

**2. Products: exemptions keep raw materials and fuels near zero.**
- Extraction, oil, coal, nuclear and fuel refining saw almost no increase.
- They sit outside the Section 232 lists, and the forced-labour action exempts raw materials, energy and goods whose
  tariffs "could lead to the unavailability of domestic supply" (chart 09).

**3. Suppliers: a common baseline, adjusted by deal status.** The spread between suppliers is about a tenth of the
spread between products (variances 11.5 and 120.6). Neither instrument alone drives it: without Section 232 it is 106%
of what it is, without Section 301 115%.

Net of product mix, the partner-specific premia (`partner_specific_premia.csv`) line up with each partner's 2026
Section 301 forced-labour status:

| 2026 forced-labour status | Partners | Average partner-specific premium |
|---|---|---|
| 12.5% default tier | 11 | +1.65 (+0.81 without China, Brazil and Russia) |
| 10% tier | 6 | −1.31 |
| Capped at 12.5% (Japan, Korea, Switzerland) | 3 | −0.18 |
| Capped at 10% (EU) | 1 | −1.09 |

Zero-tariff FTA partners such as Australia and Singapore sit on the 12.5% default tier and come out slightly above
average. The United Kingdom has its own Section 232 deal and is lowest (−5.3).

**4. Suppliers: three named targets.** These have their own country-specific instruments:
- **China: +4.4.** The 2024-26 four-year-review steps on EVs, batteries, solar, critical minerals, semiconductors and
  steel sit on top of the 2018 Section 301 tariffs. Without the 2025-26 Section 301 actions, China's added tariff
  would be 19.1 points instead of 30.0.
- **Brazil: +3.7.** Its own Section 301 action.
- **Russia: +3.6.** The punitive "column 2" rates applied since 2022.

Mexico's and Canada's increases are almost all Section 232: 11.1 to 0.0, and 6.3 to 1.0, without it. USMCA goods are
exempt from the forced-labour duty.

**Reading the result.**
- Geopolitics and industrial strategy do appear in this structure, but as China-specific, sector-targeted instruments,
  not as a gradient across partners. A cross-partner test cannot detect that, because only one partner is treated.
- Product choices may themselves reflect motives. Which goods get a Section 232 finding is a security and
  industrial-base judgement, and which raw materials are exempt is a supply judgement. Those choices are made product
  by product, through lists and exemptions, not by scoring products on the measures tested here.

## 4. Exploratory results (post hoc; hypotheses, not findings)

- **Geopolitics as bloc membership** (`exploratory_tests.csv`, Holm across codings).
  - Coercive-bloc membership predicts neither the partner-specific increase (p 0.75) nor the total increase (p 0.93).
  - For the level it is positive but not significant: +4.1, p 0.14 (Holm 0.77). Without China it is +6.1, p 0.047,
    Holm 0.36. That is Indonesia, Vietnam and Russia, three treated units.
  - A China dummy has a single treated unit, so no cluster-robust p-value exists for it.
- **Reciprocity conditional on development level and the 2026 tiers.**
  - Adding GDP per capita leaves the partner-specific estimate unchanged (1.33).
  - The tier and cap dummies lower it to 0.94.
  - Both push p above 0.05 (0.063 and 0.066).

## 5. How the analysis changed under review

The plan was written before estimation. Two independent referees, one on econometrics and one on data and measurement,
each reviewed the analysis twice. Every change is in ANALYSIS_PLAN.md with its reason.

**Table 4. The market-access test from the first run's design to the R2 primary test, one change at a time**
(`bridge_market_access.csv`; single-variable bootstrap, 9,999 draws)

| Step | Estimate per s.d. | p |
|---|---|---|
| 0 First-run design: collected duty, level, partner's own tariff on its imports (WDI), unweighted | +1.87 | 0.27 |
| 1 + statutory level, 4 December 2026 (corrected rates) | +1.80 | 0.11 |
| 2 + the tariff the partner applies to US goods (WITS; China without retaliation) | +3.08 | 0.021 |
| 3 + the 2025-26 change instead of the level | +3.08 | 0.002 |
| 4 + R1 measures and weights | +2.77 | 0.005 |
| 5 + China's retaliatory tariffs, FDI rank (R2 measures) | +1.09 | 0.28 |
| 6 + the partner-specific part of the change (R2 primary) | +1.33 | 0.041 |

Two steps make the R1 result:
- the right measure of market access (step 2);
- the change estimand (step 3).

One step removes it: counting China's retaliatory tariffs (step 5). With China's barriers measured fully, China is the
partner with the highest barriers to US goods, but not the largest total increase. Testing the partner-specific part
brings back a weak association (step 6), which fails the remaining checks.

**Table 5. The other changes**

| Stage | Change | Reason |
|---|---|---|
| R1 | Statutory rates instead of one month's collection; the 50% coverage rule dropped | Collection mixes exemptions and claims, and the coverage rule selected on the outcome (six of Russia's seven pairs) |
| R1 | Bootstrap by policy unit and permutation tests instead of two-way analytic p-values | The analytic tests over-rejected 12-18% at 5% in a Monte Carlo |
| R1 | Balance as the April 2025 rule; FDI and clean-tech plants predetermined; competitive position without 2025 momentum; shared lines counted once | Measures faithful to each hypothesis and predetermined |
| R2 | 99,999 draws; level and total change secondary | The R1 p was within Monte Carlo error of the Holm line; multiplicity across estimands |
| R2 | Statutory rates corrected (Section 232, Section 201, China four-year review) | Line-by-line comparison with collected duty |
| R2 | Supplier explanations on the partner-specific part | Within a cell, product mix differs between partners |

## 6. Limitations

- **Twenty-one policy units.** Supplier explanations rest on about 21 units, with leverage concentrated in a few. A
  "not detected" result means effects above the MDE are unlikely, not that there is no effect. Product explanations
  rest on 35 cells in 9 technologies that share HS6 codes, so their inference is fragile.
- **One cross-section.** The tests compare partners and products at one date. They cannot tell a motive from a
  correlate of it. A panel across tariff vintages would be stronger, and the reciprocity and competition patterns are
  best tested on the next vintage before anyone looks at it.
- **Rebuilt statutory rates.** The corrections are approximate:
  - Section 232: the 2024 duty is assumed paid where the 2024 rate is at least 25% (steel) or 10% (aluminium).
  - Section 201: the 2024 duty on cells and modules is removed up to 14 points.
  - China's September 2024 steps are netted by days in force, not by the timing of imports.
  - A full rebuild (MFN plus every Chapter 99 duty in force by line and partner) would remove these approximations.
  - The explainer's own 4 December statutory figures share the uncorrected construction and should be corrected the
    same way.
- **Measures.**
  - UN votes are from 2019-23, though the 2024 and 2025 checks agree.
  - Market access is 2022 applied tariffs. China's value mixes WITS and PIIE weights.
  - Need and deployment need are within-cell percentile ranks.
  - Pledges are outcomes of the deals.
  - Comtrade flows include re-exports.
- **The common rate.** It is the median added duty across non-China partners. Where few partners trade a line, the
  median is close to their own rate and the partner-specific part is small by construction.

## 7. Files

All in this folder unless stated.

**Plan and report:** `ANALYSIS_PLAN.md`, `REPORT.md`.

**Data:** `tri_regression_data.csv` (every pair and variable), `standardization.csv`.

**Primary results:**
- `primary_tests.csv`, `regression_verdicts.csv`
- `coefficients_cv3.csv`, `coefficients_analytic.csv` (reported only)
- `m1_preregistered_tests.csv`, `supplier_premia_tests.csv`

**Decomposition:** `variance_decomposition.csv`, `change_decomposition.csv`, `shapley_r2.csv`, `china_premium.csv`.

**Instruments (section 3.5):** `instrument_decomposition.csv`, `instrument_spread.csv`, `partner_specific_premia.csv`.

**25 November 2026 USTR proposal (section 8):** `ustr_variance_decomposition.csv`, `ustr_increment_models.csv`,
`ustr_dyads.csv` (`scripts/trade_fence_explainer/17_ustr_regression.R`).

**Robustness and exploratory:**
- `robustness_specs.csv`, `robustness_tests.csv`, `robustness_loo*.csv`
- `exploratory_tests.csv`, `exploratory_drop_topk.csv`, `exploratory_pair_decomposition.csv`
- `bridge_market_access.csv`

**QC and history:** `qc_checks.csv` (7 of 7 pass); `history/run1/`, `history/r1/`.

**Inputs:** `data/reference/trade_fence_explainer/regression/` (reviewed partner tables with sources).

**Charts:** `../10a_tri_variance_explained`, `../10b_tri_explanation_tests`, `../10c_tri_effects` and
`../10d_instrument_decomposition` (PNG and SVG). Datawrapper drafts, all unpublished: EjvLW (10a), GnhuY (10b), CUEYu
(10c), hmhYi (10d, products), EGcyV (10d, suppliers).

## 8. The 25 November 2026 proposals: a structural change?

On 25 November USTR proposed country-specific tariffs on 14 economies, not in force. We rebuilt the index of the same
622 pairs under three outcomes (`17_ustr_regression.R`):

- A: the 4 December regime, with AD/CVD;
- B: the proposal, base case;
- C: the increment, B − A.

Eleven of the 21 policy units are targets; Taiwan is not in the sample. A starts from August 2026 collected rates plus
the statutory change, unlike the engine-only level above (A′).

**The proposition holds only in part.** The existing regime is product-driven. In the Shapley split of R-squared
between product and supplier fixed effects, products carry 67% of the explained variance of A and 81% of A′. Under the
proposal the supplier share rises from 33% to 46%. Supplier fixed effects alone explain 28% of B, against 19% of A. The
increment is 77% supplier-driven (70% among the targets).

**But the change is small, and it is mostly China.** The increment averages 1.2 points and accounts for 4% of the
variance of B; the Dec 4 level accounts for 89%. China's increment is 10.1 points; the EU, Japan, Korea and
Switzerland get 0.3–0.8. A China dummy alone explains 42% of the increment's variance. Without China, the
supplier share moves only from 24% (A) to 29% (B), and A still accounts for 97% of the variance of B. At the high-case
rates (40% on all Chinese goods) the supplier share of B reaches 67%.

**What drives the increment.** Within products, targeted pairs average 1.9 points more (CV3 s.e. 1.2, p = 0.13; wild
bootstrap p = 0.02); untargeted pairs get nothing by construction, and the weak CV3 p reflects how unequal the
increment is across targets. Without China, the increment rises by 0.23 points per point of the notice's base rate
(p = 0.07; bootstrap p = 0.02). The framework treatment ("net of MFN and existing 301") has no separate effect
(p = 0.95), but all four framework units have 15% notices, so the two are hard to separate. The NME/Chinese-FDI flag
equals the target dummy: every notice cites it. None of the existing explanations predicts the increment
(CV3 p ≥ 0.17 for all six): UN-vote distance, market access, deficit, FDI rank, FTA, trade size.

So the proposal would add a country-level layer, but on these numbers it would make country judgments "considerably
more important" only through China or at the high-case rates.

## Appendix. Regression table

Table 7 is the classic regression table: eight models as columns, coefficients per standard deviation, cluster-jackknife
standard errors in parentheses, and stars. Column (5) is the primary specification for the supplier explanations, and
(7) for the pair variables. The stars use t tests, not the bootstrap and permutation tests behind the verdicts. Also in
`regression_table.docx`, `.html`, `.tex` and `.csv`, built by `scripts/trade_fence_explainer/13_tri_regression_table.R`.

**Table 7. What explains US tariffs on electro-industrial goods? Trade Restrictiveness Index of supplier x product pairs**

| | (1) | (2) | (3) | (4) | (5) | (6) | (7) | (8) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Outcome | Level, Dec 2026 | Level, Dec 2026 | Change 2024-26 | Change 2024-26 | Partner-specific change | Change 2024-26 | Change 2024-26 | Level, 2024 (pre-period) |
| Fixed effects | None | Product | None | Product | Product | Supplier | Supplier + product | Product |
| *1 Geopolitical conflict* |  |  |  |  |  |  |  |  |
| UN-vote distance from the US | 1.05 | 0.40 | 0.31 | -0.38 | 0.85 |  |  | 0.78 |
|  | (1.93) | (1.82) | (1.85) | (1.72) | (1.47) |  |  | (1.03) |
| *2 Supply-chain vulnerability* |  |  |  |  |  |  |  |  |
| US supply-chain need (product) | 2.02 |  | 1.95 |  |  | 2.17 |  |  |
|  | (4.70) |  | (4.34) |  |  | (4.24) |  |  |
| Concentration of US imports (product) | 2.24 |  | 2.05 |  |  | 1.73 |  |  |
|  | (5.40) |  | (4.95) |  |  | (4.94) |  |  |
| Partner's share of US imports (pair) | 0.32 | 0.96 | 0.59 | 1.25 | 0.49 | 0.62 | 1.28 | -0.29 |
|  | (2.34) | (0.97) | (1.60) | (0.84) | (0.68) | (0.94) | (1.22) | (0.80) |
| *3 Industrial competition* |  |  |  |  |  |  |  |  |
| Strategic Industrial Value (product) | -2.01 |  | -2.32 |  |  | -2.21 |  |  |
|  | (5.43) |  | (5.56) |  |  | (5.59) |  |  |
| US competitive position (product) | -4.49 |  | -4.23 |  |  | -3.98 |  |  |
|  | (4.55) |  | (4.12) |  |  | (4.07) |  |  |
| Partner's competitive position (pair) | -2.83\* | -2.62\*\*\* | -2.73\* | -2.44\*\*\* | -0.65\*\* | -2.74\*\* | -2.54\*\*\* | -0.18 |
|  | (1.56) | (0.84) | (1.37) | (0.80) | (0.28) | (1.29) | (0.74) | (0.46) |
| *4a Market access (reciprocity)* |  |  |  |  |  |  |  |  |
| Partner's tariff on US goods | 3.18\*\* | 3.85\*\* | 0.56 | 1.09 | 1.33 |  |  | 2.76 |
|  | (1.50) | (1.65) | (4.22) | (4.54) | (1.09) |  |  | (3.08) |
| *4b Deployment need* |  |  |  |  |  |  |  |  |
| US deployment need (technology) | 0.23 |  | 0.27 |  |  | 0.41 |  |  |
|  | (2.23) |  | (2.03) |  |  | (1.94) |  |  |
| *5 Balance of trade* |  |  |  |  |  |  |  |  |
| April 2025 deficit-rule rate | 2.47\* | 2.37\* | 1.02 | 0.94 | -0.06 |  |  | 1.43 |
|  | (1.19) | (1.23) | (1.14) | (1.05) | (0.76) |  |  | (1.48) |
| US deficit with partner in product (pair) | 0.13 | -0.13 | 0.34 | 0.04 | 0.05 | -0.16 | -0.56 | -0.17 |
|  | (1.22) | (1.07) | (0.95) | (0.79) | (0.23) | (0.89) | (0.88) | (0.36) |
| *6 Investment leverage* |  |  |  |  |  |  |  |  |
| Pledge to invest in the US (log) | -0.03 | 0.37 | 0.66 | 1.02 | 0.31 |  |  | -0.66 |
|  | (0.66) | (0.73) | (1.05) | (1.06) | (1.00) |  |  | (1.00) |
| FDI position in the US (rank) | -0.72 | -0.65 | -2.46 | -2.54 | 0.43 |  |  | 1.90 |
|  | (1.94) | (1.91) | (1.59) | (1.56) | (0.78) |  |  | (2.03) |
| Clean-tech plants in the US (log) | 0.85 | 0.62 | 0.87 | 0.67 | -0.03 |  |  | -0.05 |
|  | (1.02) | (0.75) | (1.05) | (0.77) | (0.38) |  |  | (0.20) |
| *Controls* |  |  |  |  |  |  |  |  |
| Trade with the US (log) | 0.20 | -0.18 | 0.87 | 0.63 | -0.75 |  |  | -0.82 |
|  | (1.53) | (1.51) | (1.00) | (1.03) | (0.90) |  |  | (1.76) |
| US FTA partner | -0.17 | -0.20 | -0.11 | -0.07 | 1.10 |  |  | -0.12 |
|  | (1.83) | (1.74) | (3.47) | (3.56) | (2.48) |  |  | (2.27) |
| FDI tracker covers technology | -3.23 |  | -2.88 |  |  | -1.79 |  |  |
|  | (9.11) |  | (9.31) |  |  | (9.27) |  |  |
| Stage dummies | Yes | No | Yes | No | No | Yes | No | No |
| Product (technology x stage) fixed effects | No | Yes | No | Yes | Yes | No | Yes | Yes |
| Supplier fixed effects | No | No | No | No | No | Yes | Yes | No |
| Observations | 622 | 622 | 622 | 622 | 622 | 622 | 622 | 622 |
| Policy units | 21 | 21 | 21 | 21 | 21 | 21 | 21 | 21 |
| R-squared | 0.420 | 0.641 | 0.361 | 0.615 | 0.251 | 0.387 | 0.640 | 0.522 |
| Within R-squared |  | 0.234 |  | 0.088 | 0.151 | 0.324 | 0.038 | 0.481 |

Notes: Unit: supplier x product (technology x supply-chain stage) pairs with at least USD 1 million of 2024 US imports; 29 of the 30 largest US suppliers in 21 policy units (EU members as one), 35 products. Outcomes: Waugh Trade Restrictiveness Index on statutory rates (Trade War Tracker engine, corrected for Section 232 metals, the expired Section 201 safeguard and China's Section 301 four-year review), 2024 import weights. Partner-specific change: the 2024-26 change minus the change each partner's product mix would show at the common (median) added duty on every line. Regressors standardized at their own level (each policy unit, product or technology counted once); coefficients are index points per standard deviation. US FTA partner and FDI tracker coverage are 0/1. Observations weighted so that HS6 lines shared by several products count once. Standard errors in parentheses: cluster jackknife (CV3) by policy unit for supplier and pair variables, by technology for product and technology variables; t tests with G - 1 degrees of freedom. * p < 0.10, ** p < 0.05, *** p < 0.01. A variable is shown only in the models that identify it. The report's verdicts rest on wild cluster bootstrap and permutation tests with Holm's correction (Table 3), not on these stars.

