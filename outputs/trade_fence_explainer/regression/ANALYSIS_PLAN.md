# What explains US tariffs on electro-industrial goods? Analysis plan

Written on 2026-11-12, before any estimation. Changes after estimation are listed at the end with their reason.

## Question

Which of six candidate explanations are associated with how high US tariffs are, across suppliers and across the
technology x supply-chain stage cells of the electro-industrial stack:

1. **Geopolitical conflict**: tariffs are higher on suppliers further from the US geopolitically.
2. **Supply-chain vulnerability**: tariffs are higher (or lower) where US supply-chain need is high, imports are
   concentrated, or the US depends heavily on that supplier.
3. **Industrial competition**: tariffs are higher where the industry is strategically valuable, where the US has an
   industry to protect, and where the supplier is a strong competitor.
4. **Market access and deployment**: tariffs are higher on suppliers that keep high barriers to US goods (reciprocity),
   and lower where the US needs to deploy the technology (affordability).
5. **Balance of trade**: tariffs are higher on suppliers with which the US runs larger deficits, overall or in the product.
6. **Political leverage / investment**: tariffs are lower on suppliers that invest, or have pledged to invest, in the US.

The analysis describes associations in the tariff structure as of August 2026. It cannot identify motives: a tariff
that falls on a high-deficit partner may have been set for another reason that correlates with the deficit.

## Unit and sample

- Unit: a dyad (supplier p, cell c). p: the 30 partners in the Trade War Tracker's Census files (own observed 2026
  rates; the 30 partners carved from the rest-of-world residual borrow ROW's 2026 rates and are excluded). c: the 39
  producing-stage cells of the nine technologies (the explainer basket, 232 HS6 codes; a code shared by several cells
  counts in each).
- Dyads with 2024 US imports from p in c of at least USD 1 million (the posture engine's materiality line).
- Policy unit: EU members share one unit for partner-level policy variables (the EU negotiates US tariff terms as one)
  and for clustering.

## Dependent variable

Main: the Waugh Trade Restrictiveness Index of the dyad, August 2026, from Census calculated duty (excluding AD/CVD):
TRI_pc = sqrt(sum_l w_l t_l^2 / sum_l w_l) over the dyad's HS10 lines l, with 2024 import weights w (fixed before the
2025-26 tariffs, so the weights do not respond to them), in percent.

Secondary: (a) with AD/CVD cash deposits; (b) the change since 2024 (TRI with 2024 rates subtracted), which isolates the
2025-26 measures; (c) the import-weighted mean rate; (d) the line-level rate (HS10 x partner).

## Explanatory variables (expected sign)

| Group | Variable | Level | Source | Sign |
|---|---|---|---|---|
| 1 Geopolitical conflict | UN-vote ideal-point distance from the US | partner | Bailey-Strezhnev-Voeten (geo_alignment_tbl) | + |
| 2 Vulnerability | US supply-chain need of the cell (posture engine) | cell | strategic_position_tbl | +/- |
| 2 | Concentration (HHI) of US imports in the cell, 2024 | cell | Census | +/- |
| 2 | Supplier's share of US imports in the cell, 2024 | dyad | Census | +/- |
| 3 Industrial competition | Strategic Industrial Value of the cell | cell | posture engine | + |
| 3 | US competitive position in the cell | cell | posture engine | + |
| 3 | Supplier's competitive position in the cell | dyad | posture engine | + |
| 4 Market access and deployment | Supplier's trade-weighted applied tariff (policy unit) | partner | World Bank WDI / WTO | + |
| 4 | US deployment need of the technology | cell | posture engine | - |
| 5 Balance of trade | US goods deficit with the supplier's policy unit / bilateral trade, 2024 | partner | UN Comtrade | + |
| 5 | US deficit with the supplier in the cell / bilateral cell trade, 2024 | dyad | UN Comtrade (bilateral exports) and Census | + |
| 6 Political leverage | 2025-26 pledge to invest in the US (log USD) | partner | White House and partner government texts | - |
| 6 | Stock of the supplier's direct investment in the US (log USD) | partner | BEA / OECD / IMF | - |
| 6 | The supplier's clean-tech manufacturing projects in the US in the technology | dyad | NEIS CM-FDI | - |
| Controls | log bilateral trade; US FTA partner; stage; log dyad imports | | | |

Signs for group 2 are two-sided: a security motive raises tariffs where the US is vulnerable, an affordability motive
lowers them where the US depends on the supplier.

## Models

- M1 (between): all groups and controls, no fixed effects.
- M2 (within partner): partner fixed effects; identifies cell and dyad variables.
- M3 (within cell): cell fixed effects; identifies partner and dyad variables.
- M4 (two-way): partner and cell fixed effects; dyad variables only.
- Aggregates: partner-level TRI on partner variables (30 obs.), cell-level TRI on cell variables (39 obs.).

Estimation: OLS on standardized regressors (coefficients per 1 s.d.), unweighted (each dyad one observation);
import-weighted as a robustness check.

## Inference

- Two-way cluster-robust standard errors (policy unit x cell), with small-sample corrections.
- For each group, a joint Wald test of all its coefficients. Because there are about 21 policy units, partner-level
  group tests also use a wild cluster restricted bootstrap (Webb weights, 1,999 draws) clustered by policy unit; cell
  group tests by cell.
- Six group tests: Holm-adjusted p-values reported alongside raw ones.
- Relative importance: Shapley decomposition of M1's R-squared across the six groups (controls held in every model).

## Robustness

Dependent variables (a)-(d); without China; without Canada and Mexico (USMCA); excluding Section 232 lines (the
non-security tariff instruments); import-weighted; fractional logit on TRI/100; country-level instead of policy-unit
variables; alternative geopolitics (bloc dummies); alternative vulnerability (need recomputed on 2026 trade);
leave-one-policy-unit-out stability of each group test; variance inflation factors.

## What counts as support

An explanation is supported when its group test rejects at 5% after Holm adjustment in M1 and the sign of its main
variable matches the hypothesis, and the result survives the within-partner or within-cell model where the variable
is identified, and the robustness battery (dropping China in particular). Results that rest on one policy unit are
reported as fragile.

## Changes after estimation

Each change is listed with its reason. Results under the plan as written are still reported. "Post hoc" marks a check
added after seeing results.

1. **Clustering.** The main two-way clustering is policy unit x *technology*, not policy unit x cell. Deployment need
   varies by technology only, and cells of one technology share technology-level shocks. Unit x cell, the pre-registered
   pair, is reported as a robustness check. It gives smaller p-values throughout.
2. **Degrees of freedom.** Analytic group tests use F(df1, G - 1), with G the smaller cluster count (9 technologies, so
   8 df), which matches fixest's coefficient table. The first run used fixest::wald's residual degrees of freedom, which
   is too liberal with 9 clusters. That was corrected before any results were written up.
3. **Sample.** Taiwan is out of the main sample because it has no UN-vote ideal point (it is not a UN member). It returns
   in the bloc-dummy check. Russia has one dyad above the USD 1 million line and is kept. The two Recovery cells
   (batteries, oil) have no US competitive-position score, so their 18 dyads drop out of the main sample (531 of 564
   in-sample dyads remain).
4. **Group 4 split (post hoc).** Market access (reciprocity) and deployment need have opposite expected signs and vary at
   different levels (supplier, technology). They are also tested apart, as 4a and 4b.
5. **Headline tests (post hoc).** Each explanation is also tested in the model that identifies it with the other
   dimension's fixed effects: supplier variables in M3 (cell FE), product variables in M2 (supplier FE). Holm is applied
   across the seven tests. The reason is that M1's variance is dominated by the cell structure: cell fixed effects alone
   give an R-squared of 0.41, against 0.28 for M1. The plan's M1 gate is still reported and remains the primary criterion.
6. **Bootstrap.** The wild cluster restricted bootstrap is run in M2 and M3 as well as M1. A test is clustered by
   technology when all of its variables vary at cell, technology or dyad level and none at supplier level; otherwise it
   is clustered by policy unit. The mixed group 4 in M1 is therefore clustered by policy unit. The robustness battery
   uses 999 draws; the main tests use 1,999.
7. **Aggregates.** The partner and cell regressions use the premia from a two-way fixed-effects model (each supplier's
   tariff level net of its product mix, each cell's net of its supplier mix), not raw averages, so they net out
   composition. EU members' premia are averaged into one policy unit, giving 20 supplier observations (Russia's single
   dyad is a fixed-effect singleton) and 34 cell observations. Standard errors are HC3.
8. **Added checks.** The bloc dummy without China (post hoc): whether Indonesia, Vietnam and Russia share China's
   premium. Country-level deficit and trade for EU members (pre-registered as "country-level instead of policy-unit
   variables"; computed in script 10). A Section 232 weight-share control (post hoc, exploratory): the share of the
   dyad's 2024 imports on lines under a Section 232 tariff.
9. **Line level.** The line-level model (d) uses the HS10 lines of in-sample dyads and gives each line its dyad's
   explanatory variables. It is unweighted, with an import-weighted version alongside, and two-way clustered as the main
   model. It is not bootstrapped.

## Revision R1 after independent review

Written on 2026-11-12, after two independent referee reports on the first run (econometrics; data and measurement) and
before any R1 estimate. The first run's results are known, so R1 is not blind: every choice below is justified by a
referee finding, not by which way it moves a result, and the first-run results are kept in the report for comparison.
Where the referees pointed to a better test of the same hypothesis, R1 adopts it; claims that rest on choices made
after seeing data stay exploratory.

### What the review found (and R1 accepts)

- **Inference.** In this design the two-way analytic p-values reject 12-18% of the time at a nominal 5% (Monte Carlo
  on the actual M3 design); the wild cluster restricted bootstrap by policy unit is near nominal. Technologies share
  HS6 codes (91 of 232 codes sit in two to four cells; the sharing graph connects all nine technologies), so they are
  not independent clusters, and the two-way covariance was not positive semi-definite. The line-level model duplicates
  lines across technologies; the import-weighted model has an effective sample of about 29 dyads. The bootstrap
  clustered a mixed supplier + technology group by policy unit. Analytic p-values therefore no longer decide anything.
- **Dependent variable.** August 2026 collected duty is one month, the first under the July 2026 Section 301
  forced-labour regime; it differs from the statutory rate by partner (exemptions, claims), and the 50% entry-coverage
  rule selected on the outcome (six of Russia's seven dyads dropped).
- **Measures.** The balance-of-trade hypothesis was not tested as the April 2025 rule, max(10%, 50% x (M - X) / M) on
  FOB imports. The WDI weighted applied tariff is on the supplier's own import mix, not on US exports. Pledges are
  outcomes of 2025-26 deals. asinh made Malaysia's small negative FDI position an extreme value. Clean-tech projects
  include 2025-26 announcements (tariff-jumping). The engine's competitive position blends 2025 export momentum.
  log dyad imports (and other 2024 trade shares) respond to the 2018-24 tariffs.
- **Overlapping cells.** Dyads that share lines count the same imports more than once.

### R1 design

1. **Estimands.** Primary: the change in the statutory TRI from 2024 to the 4 December 2026 regime (the 2025-26
   measures; Trade War Tracker engine rates on 2024 weights, complete line coverage). The six explanations are claims
   about 2025-26 decisions, and 2024 trade measures are predetermined for this change. Co-primary: the level of the
   statutory TRI on 4 December 2026 (the tariff wall as it stands, including the 2018-24 measures). Reported: the
   pre-registered August 2026 collected-duty TRI, the 15 August 2026 statutory TRI, statutory with AD/CVD, and the
   statutory TRI without Section 232 and without Section 301 (instrument decomposition). The 2024 TRI is reported as a
   pre-period: an explanation of the 2025-26 measures that also "explains" 2024 tariffs is not specific to them.
2. **Sample.** Dyads with at least USD 1 million of 2024 US imports and statutory rates on at least half of them (all
   30 partners; Russia's seven dyads return). Each dyad is weighted by the share of its imports that is its own (a line
   whose HS6 code sits in k cells counts 1/k), so shared lines count once.
3. **Measures.** Balance: the April 2025 rule value (FOB) with the dyad's product balance; the deficit share is a check.
   Market access: the tariff each partner applies to imports from the US (WITS/TRAINS, effectively applied,
   trade-weighted; the WDI measure is a check), if the data can be verified; otherwise the WDI measure stays and the
   claim is limited accordingly. Leverage: pledge (log), FDI position by ultimate owner (log, negative positions at zero),
   clean-tech projects announced before 2025; the deal indicator, asinh FDI and all-year projects are checks. Pledges
   and deals are read as deal outcomes, not as evidence that investment buys tariffs. Competition: competitive position
   without the 2025 momentum. Geopolitics: UN-vote ideal-point distance (2019-23, as pre-registered) averaged to the
   policy unit; post-2024 sessions are a check if available. log dyad imports leaves the controls (post-treatment).
   Standardization is fixed once on the main sample at each variable's own level (units, cells or dyads counted once).
4. **Tests.**
   - Supplier explanations (geopolitics, market access, balance, leverage): joint test in M3 (cell fixed effects),
     wild cluster restricted bootstrap by policy unit (Webb weights, 9,999 draws) as the primary p-value; cluster
     jackknife (CV3) standard errors for intervals; randomization inference over policy units for binary variables,
     with the number of treated units shown.
   - Product explanations (vulnerability, competition, deployment): the cell premia (two-way fixed effects) regressed on
     the cell variables, with Freedman-Lane permutation p-values (9,999 permutations; deployment need, which varies by
     technology only, is permuted across technologies). The dyad components of groups 2 and 3 (supplier share,
     supplier competitive position) are tested in M4 (both fixed effects) by bootstrap; each group's p-value is the
     Bonferroni combination of its two parts. Inference on product variables is fragile and is labelled so.
   - The combined group 4 test is dropped (4a and 4b only). The pre-registered M1 tests are reported, not used as a
     gate.
   - Holm adjustment across the seven explanations within each estimand.
5. **Verdict rule.** *Supported*: Holm-adjusted p < 0.05, the main variable's sign as hypothesised (either sign where
   both were hypothesised), and the same sign with unadjusted p < 0.10 without China, without the most influential
   unit and without the two most influential units (partial leverage of the main variable; for product variables the
   most influential technology). *Suggestive*: unadjusted p < 0.05 but not supported. *Not detected*: otherwise, with
   the 95% interval and the minimum detectable effect (80% power). A main variable with unadjusted p < 0.10 and the sign
   against the hypothesis is flagged.
6. **Exploratory (post hoc, kept out of chart titles).** Geopolitics coded as coercive-bloc membership, the bloc
   without China, a China dummy, UN distance and bloc together, and every model conditional on them; the drop-Brazil-
   and-Korea check; the April 2025 announced rates. Each with bootstrap, CV3 and randomization-inference p-values and
   the number of treated units; Holm across the geopolitics codings. These results are hypotheses for the next tariff
   vintage, not findings.
7. **Dropped as evidence.** The line-level model, the import-weighted model, the fractional logit (TRI/100 never
   exceeds 0.71) and every analytic two-way p-value.

## Revision R2 after the second round of review

Written on 2026-11-12 after both referees reviewed R1 and before any R2 estimate. Under R1 the market-access result
was "Supported" for the 2025-26 increases (bootstrap p 0.006, Holm 0.042). The referees then showed four things, each
checked with data:
- the result sits within Monte Carlo error of the Holm line;
- it depends on China's tariff on US goods being measured without China's retaliatory tariffs;
- about two-thirds of it is product composition, not partner treatment;
- the statutory rate has three construction errors.

R2 corrects these whatever the direction of the effect on the result. The R1 results are kept in `history/r1/` and the
first run's in `history/run1/`.

### Accepted findings

- **Statutory rate.** The rate was built as the 2024 rate plus the engine's added duty. That construction:
  - counts the 2018-24 Section 232 metals duty twice (the engine adds the full current Section 232 rate);
  - keeps the Section 201 solar safeguard, which ended on 6 February 2026;
  - misses China's Section 301 four-year-review steps (the engine omits them).
  The explainer's own 4 December statutory figures are built the same way and are flagged for a separate correction.
- **Composition vs treatment.** Cell fixed effects do not absorb the HS10 mix within a cell. A partner whose lines in a
  cell carry high duties for everyone (Section 232 coverage, Annex II exemptions) shows a higher change without being
  treated differently. The supplier explanations (geopolitics, reciprocity, balance, leverage) are claims about how the
  US treated partners, so they need the partner-specific part of the change.
- **China's market access.** The tariff China applies to US goods, as the hypothesis means it, includes China's
  retaliatory tariffs; WITS AHS leaves them out. With retaliation the full-sample association disappears.
- **Other points.** At 9,999 draws the decisive p-value is too close to its threshold. Product-cell residuals are not
  exchangeable: cells share lines and differ in precision. Randomization inference was computed on altered data for
  variables that vary within the EU. The robustness counts included non-robustness specifications. The FDI floor at
  zero made Malaysia an outlier. Multiplicity across the two estimands was not controlled.

### R2 design (changes to R1 only)

1. **Statutory rate.**
   - Section 232 metals lines: the 2018-24 Section 232 duty embedded in the 2024 rate is taken out before the engine's
     current rate is added. That is 25 points on steel (HS chapters 72-73) and 10 on aluminium (chapter 76), where the
     line's 2024 rate is at least that high; derivatives in other chapters were first covered in 2025.
     - An earlier draft of this rule took the larger of the 2024 rate and the engine's rate.
     - A code check before any reported R2 estimate showed that it drops China's stacked Section 301 duty on steel.
   - HS 8541.42/8541.43 lines (cells and modules, MFN free): the 2024 Section 201 safeguard duty is taken out of the
     statutory rate, up to its 14%.
     - An earlier draft removed 14 points only where the 2024 rate was at least 13.5%.
     - A data check before any reported R2 estimate showed that lines which paid the safeguard for part of 2024 kept
       most of it. Bifacial modules were excluded until May 2024.
   - Chinese lines covered by the four-year review: the increase over the old Section 301 rate is added, net of the
     part already in the 2024 average for the steps of 27 September 2024. The codes and rates come from FR 2024-21217
     and its amendments, verified by an independent agent.
   - The 2024 index is unchanged.
2. **Decomposition.** Each HS10 line's added duty is split in two: the common rate (the median added duty on that line
   across the non-China partners) and the partner-specific remainder.
   - The change splits accordingly. The composition component is the 2026 index at the common rate minus the 2024
     index; the partner-specific component is the total change minus the composition component.
   - **Primary family:** the supplier explanations are tested on the partner-specific component; the product
     explanations on the total change (cell premia). Holm across the seven.
   - Secondary, with Holm across all tests reported: the supplier explanations on the total change (the R1 primary)
     and every explanation on the 4 December level.
3. **China's market access** includes China's retaliatory tariffs (PIIE trade-weighted average on US goods, 2022). The
   MFN-only value is a check. Results are also reported without China.
4. **FDI** enters as its percentile rank across policy units. The log with a floor at zero and asinh are checks.
5. **Inference.**
   - 99,999 draws for every primary bootstrap and permutation test, with Monte Carlo standard errors reported.
   - Product-cell regressions are weighted by the number of pairs behind each cell premium and use a studentized
     (HC3) permutation statistic.
   - Randomization inference only for variables constant within the policy unit.
   - Robustness counts only the pre-registered kinds of check (other outcomes, samples and measures).
   - A two-part group reports, and checks the stability of, the part that carries its test.
6. **Added checks.**
   - The 2026 Section 301 tier and cap dummies as controls.
   - GDP per capita as a control (if the World Bank data can be fetched).
   - Dropping the 1 to 5 units with the most leverage, one by one.
   - The TRI of the added duty alone, and the change in the mean squared rate.
   - A bridge table from the first run to R1 to R2 for the market-access test.
   - The pre-period (2024) falsification for every explanation.
7. **Verdict rule** as in R1, applied to the primary family above. Every R1 and R2 change is listed in the report next
   to its effect on the result.
