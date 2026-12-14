# Counting and valuing jobs: what Timothy Bartik's work implies for the battery-chain portfolio model

Research note for the jobs outcomes of the linked battery-chain pilot. It covers method, not jobs per plant: direct
operating jobs and construction job-years are in `jobs.md` / `jobs_parameters.csv` and are not repeated here.
Parameters: `bartik_jobs_parameters.csv` (same folder). Accessed 2026-12-12 unless stated.

Tags: [S] sourced, [D] derived from sourced figures, [J] judgement. "Secondary" means I read the figure in another
author's summary of Bartik, not in Bartik's own text. "Snippet" means it came from a search-result summary only.

## 0. Sources and access

research.upjohn.org (the Upjohn repository) and aeaweb.org PDFs sat behind a bot challenge and could not be read.
That rules out the full texts of the "But For" paper (WP 18-289), *Making Sense of Incentives* (2019), the JEP article
(2020), *Who Benefits* (1991) and the multipliers paper (WP 19-301). For those I used the abstracts (IDEAS/RePEc) and
Bartik's own later texts that restate the numbers. The primary Bartik texts I did read in full:

| Short name | Document | URL |
|---|---|---|
| BF-abs | Bartik (2018), "But For" Percentages..., Upjohn WP 18-289, abstract (+ Vermont legislature 2019 summary) | https://ideas.repec.org/p/upj/weupjo/18-289.html ; https://legislature.vermont.gov/Documents/2020/WorkGroups/House%20Commerce/Auditor/W~Doug%20Hoffer~'But%20For'%20Percentages%20for%20Economic%20Development%20Incentives~1-15-2019.pdf |
| JEP-abs | Bartik (2019), "Should Place-Based Jobs Policies Be Used to Help Distressed Communities?", WP 19-308, abstract (working-paper version of JEP 34(3): 99-127, 2020) | https://ideas.repec.org/p/upj/weupjo/19-308.html |
| MULT-abs | Bartik and Sotherland (2019), "Local Job Multipliers in the United States...", WP 19-301, abstract | https://ideas.repec.org/p/upj/weupjo/19-301.html |
| MULT-hl | Upjohn research highlight, "What are realistic job multipliers?" | https://www.upjohn.org/research-highlights/what-are-realistic-job-multipliers |
| EPOP-abs | Bartik (2021), WP 21-339 (long-run employment-rate effects by distress), abstract; WP 20-335 (short run), abstract | https://ideas.repec.org/p/upj/weupjo/21-339.html ; https://ideas.repec.org/p/upj/weupjo/20-335.html |
| ESG2020 | Bartik (2020), "Bringing Jobs to People: Improving Local Economic Development Policies", Aspen Economic Strategy Group | https://www.economicstrategygroup.org/wp-content/uploads/2020/12/6.-Bartik.pdf |
| IPPSR2021 | Bartik, "Improving State Economic Development Policies", slides, MSU IPPSR, 19 Oct 2021 ("based in part on" *Making Sense of Incentives*) | https://ippsr.msu.edu/sites/default/files/policy/presentations/bartik1021.pdf |
| TEST2022 | Bartik, written testimony, House Select Committee on Economic Disparity, 11 May 2022 | https://upjohn.org/sites/default/files/inline-files/FINAL%20Bartik%20written%20testimony%20May%2011%202022.pdf |
| LAN2024 | Bartik, "Rethinking Michigan's Economic Development Policies", slides and text, 11 June 2024 | https://upjohn.org/sites/default/files/2024-06/Bartik%20June%202024%20talk%20in%20Lansing.pdf ; https://www.upjohn.org/sites/default/files/2024-06/final%20draft%20of%20revised%20presentation%20on%20state%20reforms%20in%20Lansing.docx |
| EQG2025 | Bartik (May 2025), "Federal and state governments can help solve the employment problems of people in distressed places...", Washington Center for Equitable Growth brief | https://equitablegrowth.org/wp-content/uploads/2025/05/Federal-and-state-governments-can-help-solve-the-employment-problems-of-people-in-distressed-places-to-spur-equitable-growth.pdf |
| PDIT | Bartik, "A New Business Incentives Database" webinar slides, 1 Mar 2017 (Panel Database on Incentives and Taxes) | https://www.upjohn.org/bied/TimBartikPDITwebinar.pdf |
| CLEAN2026 | Upjohn research highlight (9 June 2026) on Bartik, Anderson et al., *The Economic Benefits and Costs of State and Local Incentives for Clean Energy Projects*, Technical Report 26-057 (project list from RMI). Report itself not readable. | https://www.upjohn.org/research-highlights/new-study-incentives-most-clean-energy-projects-yield-positive-economic-return ; https://research.upjohn.org/up_technicalreports/57/ |

Other sources: Moretti (2010), "Local Multipliers", *AER P&P* 100(2), author PDF https://eml.berkeley.edu/~moretti/multipliers.pdf
(read in full); van Dijk (2015), Oxford Economics WP 771, abstract https://ideas.repec.org/p/oxf/wpaper/771.html;
JLARC Virginia, Custom Grants Appendix L (Weldon Cooper Center use of Bartik's but-for formula)
https://jlarc.virginia.gov/pdfs/oversight/ED_initiatives/Custom%20Grants%20Appendix%20L.pdf; Rephann (Weldon Cooper
Center), "Economic Development Incentive Program Deadweight" https://www.metroai.org/papers/incentive_paper.pdf.

## (a) "But for" and the model's additionality

**What Bartik finds.** In 34 estimates from 30 studies, "typical incentives probably tip somewhere between 2 percent
and 25 percent of incented firms"; "for at least 75 percent of incented firms, the firm would have made a similar ...
decision without the incentive" [S, BF-abs]. Studies with an obvious positive bias have a median of 23.5%, and studies
without one a median of 3.4% [S, Upjohn research highlight, via search snippet]. A secondary summary puts Bartik's
average at about 10-15% [secondary, Rephann]. The typical incentive in his Panel Database was 1.42% of business
value-added in 2015 (export-base industries), 30.1% of state and local business taxes, and $2,457 per job-year [S, PDIT].

**But-for rises steeply with incentive size.** Bartik's formula (WP 18-289, Appendix D, as reproduced by JLARC and
Rephann [secondary]) is:

  but_for = 1 - (1 - s)^(-R)

Here `s` is the PV of the incentive divided by the PV of the firm's value-added over 20 years, both discounted at
12%. `R` is the elasticity of long-run business activity with respect to costs. R = -10 comes from a tax elasticity
of -0.5 divided by business taxes of about 5% of value-added. With a -0.2 tax elasticity, R is -4. Checks against
published values: s = 0.1% gives 1%; s = 1.42% gives 13%; s = 30% (Foxconn, about $230,000 per job) gives 97%. All
three match the published figures [D].

| s (support / value-added, PV) | but-for, R = -4 | but-for, R = -10 |
|---|---|---|
| 1.42% (typical state incentive) | 6% | 13% |
| 5% | 18% | 40% |
| 10% | 34% | 65% |
| 20% | 59% | 89% |
| 30% | 76% | 97% |

On large clean-energy deals, Bartik's clean-energy study puts the median but-for at **78%**, across 50 large projects
with incentives above $300,000 per job [S, CLEAN2026].

**Comparison with the model.** The model's additionality is `(P_policy - P_counterfactual) / P_policy`
(`R/portfolio/pm_econ.R`). It is 0.85-1.0 for CfD-backed plants that are unviable at import parity. That is a
structural "but for", and Bartik's evidence does not contradict it. Federal support is a large share of value-added:
45X for cells alone is roughly $35/kWh. On his own formula, support of 20-30% of value-added gives a but-for of
0.6-0.97 [D]. Three caveats keep the model's figure at the top of the plausible range [J]:
1. Bartik's 2-25% is for *typical* incentives, which are small and mostly discretionary. His empirical evidence does
   not cover support of 20%+ of value-added. Above about 5% of value-added, the formula is an extrapolation.
2. His evidence is about *which state* a plant goes to. The model's margin is *US or import*. Unit costs, offtake and
   China pricing dominate that margin, which the model's P0/P1 handles. Each margin has its own "but for". Do not
   import Bartik's 2-25% as the model's additionality.
3. By-right support (45X, the current-law baseline) also flows to plants that would be built anyway: plants under
   construction, and plants with captive offtake. Bartik's survey-based estimates are biased upward. The same risk
   applies to company claims that a plant is "unviable without support" [S, BF-abs: "positively biased"].

**Sensitivity to run.** (i) Additionality at 0.6 and 0.4 for every CfD/loan plant, beside the existing
`additionality_low`. (ii) A Bartik-formula cross-check per plant: compute `s` as PV federal support over PV
value-added (12% discount, 20 years), then report `1-(1-s)^4` and `1-(1-s)^10` next to the model's value. Flag any
plant where the model is above the R = -10 value. (iii) Additionality of 0.25 (Bartik's top-end typical) for the
45X-only baseline plants. This shows how many baseline jobs a "jobs created" claim would wrongly include.

## (b) Local multipliers (direct -> total local jobs)

Convention: Bartik's multiplier is total jobs divided by the initial direct jobs. "A multiplier of 2.0 means one
additional spinoff job results from one job created" [S, MULT-hl]. He calls it "the ratio of total jobs generated to
some initial number of jobs created" [S, MULT-abs].

- Bartik and Sotherland: local multipliers are "closer to 1.5 than to 2.0", about a quarter below conventional
  estimates. County multipliers are about 25% below commuting-zone (CZ) multipliers, and state multipliers about 25%
  above [S, MULT-abs]. The highlight gives "around 2.0 rather than 2.7 at the state level" and "about 1.5 rather than
  2.0 at the local level" [S, MULT-hl]. The policy brief gives 1.5 for a CZ, 1.9 for a state and 1.1 for a county, and
  an immediate multiplier of 1.4 [snippet].
- Multipliers "increase in commuting zones that have lower initial employment to population ratios" [S, MULT-abs].
  No size is given.
- High tech: "In such high-tech local economies, high-tech multipliers may be close to 3" [S, MULT-abs]. The brief
  gives 2.9 [snippet]. Elsewhere the high-tech multiplier is lower.
- Bartik's own working assumptions: an export-base multiplier "usually 1.5 to 2.0; sometimes 3 or more" [S,
  IPPSR2021]. A long-run average of 1.5 for a random export-base job. 2.5 for a strategy that targets high-multiplier
  firms, which he calls within the Bartik-Sotherland range but above average. 2.0 as an "in-between" case [S, EQG2025
  fn 17, 29].
- Moretti (2010): each extra manufacturing job creates 1.59 nontradable jobs in the same city (IV), which is a total
  of 2.6. High tech (machinery and computing, electrical machinery, professional equipment) gives 4.9 nontradable
  jobs, a total of 5.9. A skilled tradable job gives 2.52 and an unskilled one 1.04 [S, Moretti pp. 2-4]. Moretti
  finds no effect on other tradable jobs [S]. A replication with a different instrument finds 0.84 nontradable jobs
  per tradable job, a total of 1.84, "75 fewer jobs" per 100 than Moretti [S, van Dijk abstract]. Bartik and
  Sotherland note that their high-tech multipliers are below Moretti's [S, MULT-abs].

**Parameters.** Manufacturing: central 1.5, range 1.3-2.0 [S/J]. The low end is the WP's long-run range of 1.3-1.8
[snippet] and the high end is Bartik's "usually 1.5 to 2.0". Moretti's 2.6 is an upper cross-check, not a central
value. High tech: 2.0, range 1.5-3.0 [J]. Battery cells and cathode are capital-intensive process manufacturing. They
are not an established high-tech cluster in most of the likely host CZs, so the "close to 3" applies only in places
with an existing cluster. Use the county multiplier (about 1.1-1.2) if the outcome is reported for the host county
only.

## (c) National versus local effects

- Bartik's framework is local. A new job ends up either raising the local employment rate or bringing in an
  in-migrant [S, ESG2020 pp. 152-153]. For state and local incentives, the in-migrant share is mostly a relocation
  within the US.
- Nationally, the gain comes from *where* jobs go. "Targeting distressed areas also helps the national economy. By
  boosting jobs where more workers are available, targeting distressed areas raises the national employment rate that
  is attainable," and the national employment rate can be higher "without increasing inflation" [S, TEST2022, citing
  Austin, Glaeser and Summers 2018]. The JEP abstract recommends federal curbs on "excessive" state incentives and
  federal block grants for distressed places [S, JEP-abs].
- Bartik gives no national net-jobs share, and I found none in the sources I read. For federal support, the US
  counterfactual is mostly imports rather than another state's plant, so the plant's direct jobs are mostly not
  poached from other states. In a labour market at full employment, though, most of the labour is still drawn from
  other jobs. **[J] rule:** national net jobs = the jobs filled by people who would otherwise be nonemployed. Proxy
  this with Bartik's employment-rate share per *direct export-base* job: about 0.3 in an average market (0.2 x 1.5
  multiplier), about 0.68 in severely distressed CZs, and about 0.06-0.15 in booming ones [D from EQG2025 fn 17-18,
  LAN2024]. Treat jobs taken by in-migrants as zero-sum nationally. In a recession or with slack national labour
  markets, the share is higher. When the Federal Reserve is offsetting demand at full employment, it is close to zero.
- **How to report:** label it "national net jobs (range)", always as a range (low 0.05, central 0.3, high 0.7 per
  additional direct job). Never sum it with local totals or present it as a point estimate.

## (d) Who gets the jobs

- Long run, average market: about 20% of new local jobs raise the employment rate of original residents and about
  80% go to in-migrants [S, ESG2020 p. 140; EQG2025 fn 18; IPPSR2021 "only 20% of jobs created increase employment
  rates of state residents"]. Bartik's 2024 figure is 15% / 85% [S, LAN2024]. These shares are per *total* local job,
  multiplier jobs included.
- By distress, three vintages of Bartik's own slides give the share of new jobs that raise local employment rates:
  - 2021 (states): 38% at the 10th percentile of employment rates, 21% on average, 10% at the 90th percentile
    [S, IPPSR2021].
  - 2022: 50% in distressed areas and 14% in booming areas, from WP 21-339 [S, TEST2022].
  - 2024 (counties): 34% distressed, 15% average, 4% booming [S, LAN2024].
  - In severely distressed CZs the share is 0.68 per export-base job, which is 0.45 per total job after the 1.5
    multiplier [S, EQG2025 fn 17]. Customized training and hiring requirements could raise it to "0.5" [S, EQG2025].
  - WP 21-339: targeting distressed *CZs* matters much more than targeting distressed counties within a CZ
    [S, EPOP-abs].
- Short run: in all types of market, new jobs are first filled only 10-20% by in-migrants [S, EQG2025 fn 19, citing
  Persky, Felsenstein and Carlson 2004]. Many first hires are already-employed residents, though, and the vacancy
  chains that follow push the long-run in-migrant share to about 80% [S, ESG2020 p. 152]. Bartik (1993) gives the
  long-run split of 1,000 new jobs as 77% in-migrants, 7% previously unemployed residents and 16% residents
  previously out of the labour force [secondary, K-State handout]. A snippet says Upjohn TR 18-034 assumes about
  two-thirds go to the local nonemployed in the short run; I could not verify this, so I treat it as an upper bound.
- The employment-rate effects persist. They reflect better outcomes for original residents, not a change in who
  lives there [S, ESG2020 fn 7, citing Bartik 1993 and A. Bartik 2018].

## (e) How Bartik values jobs

- "Job growth is a means to an end": the main benefit is higher earnings per capita for local residents. It comes
  mostly through higher employment rates and partly through upward pressure on wages [S, IPPSR2021].
- **Worked rule:** with a $60,000 job and a 20% employment-rate effect, each extra job adds $12,000 a year to local
  earnings per capita. If that lasts, its PV at a 3% social discount rate is $400,000 [S, ESG2020 fn 9]. So the
  annual earnings benefit to local residents is about 0.2 of the job's wage on average (Bartik's ranges give 0.1-0.5).
  A persistent employment-rate job is worth $919,428 (20 years, 3%, $60,000), and "plausible social benefits exceed
  $1 million" once crime and health spillovers are added [S, EQG2025 fn 30]. These are gross earnings: Bartik does not
  subtract the value of non-work time in these examples [S, "solely at earnings gains"].
- In *Making Sense of Incentives*, Table 4.1, a typical incentive in an average market has benefits of about 152% of
  incentive costs. Of that, real earnings gains are about 106% and property-value gains 34% [S, as restated by Bartik
  in EQG2025 fn 20]. In booming markets the earnings gains largely disappear. "Property value increases alone can
  rarely, if ever, justify a policy that promotes local job creation" [S].
- **Distressed-area benefit ratio:** "benefit-cost ratio ... can be twice as great in distressed areas, half as great
  in booming areas" [S, IPPSR2021]. The 2020 estimate was "about half again as great (30 percent over 20 percent)"
  [S, ESG2020 p. 153]. The 2024 estimate was "conservatively ... twice" (34% vs 15%) [S, LAN2024]. Clean-energy
  projects: "targeting distressed places raises benefit-cost ratios by 50%" [S, CLEAN2026]. Central 1.8, range
  1.5-2.3 [D].
- **Cost per job.** Bartik uses the PV cost per *induced* job, that is, per job created but for the policy, never per
  subsidised job. Typical cash incentives cost about $200,000 per job, up-front incentives $140,000, infrastructure
  $80,000, customized training $40,000, manufacturing extension $30,000 [S, IPPSR2021]. Later figures are $329,000 vs
  $56,000-$108,000 in 2022 dollars [S, TEST2022] and $212,000 vs $38,000-$75,000 [S, LAN2024]; these use different
  bases and dollar years. Large clean-energy deals offer more than $300,000 per *promised* job [S, CLEAN2026].
  - Bartik treats cost per job as meaningful only as cost per induced job, alongside benefit per job. He notes that
    counting only jobs that raise employment rates "doubles the cost per job" in distressed places [S, EQG2025]. A
    higher multiplier lowers it [S, EQG2025 fn 29].
  - **[J]** In this model, "fiscal PV per additional direct job" is acceptable as a descriptor. It is not a welfare
    metric and should not drive the objective. Use earnings benefits (and the model's net national value) for that.

## (f) Targeting and design

- Target distressed local labour markets (CZs), not neighbourhoods. Zone programmes that give only tax breaks don't
  help residents [S, TEST2022; EPOP-abs].
- Prefer customized services (infrastructure, site development, customized training, manufacturing extension) to
  cash. They cost less than a third as much per job created [S, TEST2022], and the clean-energy study puts the gain
  at 50% better cost-effectiveness [S, CLEAN2026].
- If cash is used:
  - cap it per job, as a share of payroll or as a share of investment, within an overall budget;
  - pay it up front (less than 5 years) with clawbacks [S, IPPSR2021];
  - stronger clawbacks reduce net losses when projects are cancelled [S, CLEAN2026];
  - excessively large incentives reduce returns. All 10 clean-energy projects with the highest incentive per job had
    benefit-cost ratios below 1 [S, CLEAN2026].
- Target high-multiplier export-base firms [S, JEP-abs]. Target firms with "mid jobs" in manufacturing, which pay
  reasonably and have modest credential requirements [S, IPPSR2021].
- Link the plant with workforce programmes: first-source hiring, customized training, job-access services. These
  raise the share of jobs going to local nonemployed people [S, ESG2020 pp. 153-154; LAN2024].
- Restrictive local housing supply lowers benefit-cost ratios by 30% [S, CLEAN2026].
- In Bartik's clean-energy sample, EV and battery projects had a median benefit-cost ratio of **2.34**, against 0.83
  for wind, solar and clean fuels. The batteries' higher ratio comes from many jobs per incentive dollar [S, CLEAN2026].
  Those were state and local incentives; the study does not address federal 45X.

## How to apply in this model

**Outcomes to report (per portfolio, and per plant where possible)**
1. `jobs_direct_gross`: direct operating jobs at full output × realisation factor, over all supported capacity
   (`jobs.md`). This is a descriptor only.
2. `jobs_direct_additional`: gross × the model's additionality. The intervention `jobs` column already scales with
   additionality (`pm_analysis.R` rescales it with additionality in sensitivity runs), so check that it is gross ×
   additionality and **do not apply the "but for" twice**.
3. `jobs_local_total`: additional direct jobs × local multiplier: 1.5 (1.3-2.0) for a CZ, about 1.1-1.2 for a
   county. Use the high-tech value only for a host CZ with an existing cluster.
4. `jobs_national_net_range`: additional direct jobs × [0.05, 0.3, 0.7]. Always label it a range. It depends on
   the macro state and on distress.
5. `local_resident_earnings_gain`: local total jobs × average wage × employment-rate share. The share is 0.2 for
   average, 0.45 for severely distressed and 0.04-0.1 for booming markets. Report it as annual $ and as a PV (3%,
   20 years, matching Bartik). This is the measure Bartik would treat as the benefit.
6. Construction job-years, from `jobs.md`, are reported separately as temporary.

**Never sum**
- direct + local total (local total already includes direct);
- local total + national net (different geographies; national net is mostly a subset of local);
- operating jobs + construction job-years (stock vs temporary flow);
- US jobs + partner-sited jobs (allied plants are 0 US jobs, `jobs_parameters.csv`);
- earnings benefits + net national value (`pm_econ.R`), if net national value already prices labour at market wages:
  the earnings gain is a distributional or local measure, not an extra national surplus;
- jobs across disruption scenarios.
Never compute cost per job on gross jobs.

**Needs a location the model does not yet have**
- Plant county, mapped to a CZ (the 2010 USDA ERS CZs, or Bartik's redefined local labour markets).
- The host CZ's prime-age employment rate (ACS 5-year), to classify it as booming, average, distressed or severely
  distressed. Bartik's federal-brief cut-offs, on 2019-23 data, measure distance below a full-employment rate of
  84.1%. Severe distress is more than 10 points below it (10.5% of the US population). Moderate distress is 5-10
  points below it (another 28%) [S, EQG2025].
- The local wage for the plant type (QCEW county x NAICS 3359/3251), for the earnings benefit.
- An existing-cluster flag for the high-tech multiplier.
- Until these exist, run the outcomes for three stylised sites (booming, average, distressed) and say so.
