# Sector evidence review: nuclear and advanced thermal

**Status: AI-provisional; not researcher-verified.** Evidence Base v0.1.0 (2026-12-09), purposive seed corpus of 57
studies, not a systematic review. Findings are `source_checked` (independent AI second pass) unless marked
**(draft)** = `draft_extraction`, not yet checked, or **(abstract-only)** = `abstract_reviewed`. Both marked kinds are
weaker evidence. Design labels: QE = quasi-experimental, STR = structural, ASSOC = associational, DESC = descriptive,
MOD = modelled, TH = theory, QUAL = qualitative.

## 1. Scope

Sub-topics: (a) construction cost trajectories and whether nuclear shows learning; (b) standardisation versus design
change; (c) governance of state-led build programmes; (d) public finance for construction risk (loan guarantees,
public equity, cost-sharing contracts); (e) first-of-a-kind (FOAK) and demonstration support for advanced reactors and
SMRs; (f) fuel-cycle capacity (enrichment, HALEU, conversion); (g) supply chain and workforce; (h) allied design
harmonisation and export finance; (i) advanced thermal technologies other than fission (enhanced geothermal, thermal
storage).

## 2. What the corpus contains

Two nuclear-specific studies, six findings, all descriptive or qualitative; two of the six are abstract-only and two
are draft.

| Study | Design | Findings | What it measures |
|---|---|---|---|
| Grubler (2010), French PWR programme | DESC (historical cost reconstruction) + QUAL | grubler2010costs-f1, f2, f3 **(draft)**, f4 **(draft)** | Deployment speed, real cost escalation, causes, cost reporting |
| Lovering, Yip and Nordhaus (2016), 349 reactors in seven countries | DESC | lovering2016historical-f1, f2 **(both abstract-only)** | Overnight construction cost trends by country and era |

The DOE loan-programme audit (GAO 2015) tags nuclear among its technologies, but its findings are portfolio-level and
do not separate nuclear projects [gao2015doe-f2]. **Nothing in the corpus covers advanced reactors, SMRs, FOAK support,
fuel-cycle capacity, nuclear supply-chain or workforce policy, export finance, or any advanced thermal technology.**
The instruments most relevant to the sector, `foak_project_support` and `technology_demonstration_grant`, have zero
studies, and `construction_risk` is the barrier with the most IPS-rated instrument pairs lacking evidence (21 of 228;
`gap_map.csv`).

## 3. What the evidence says

**Speed through centralisation.** France built about 50 GW of PWR capacity in roughly a decade with construction times
generally shorter than in the US or Germany; Grubler attributes this to centralised decisions, standardisation and an
integrated utility [grubler2010costs-f1] (DESC; no counterfactual).

**Rising, not falling, unit costs.** Real construction cost per kW rose as the programme scaled, from about 4,200
FF98/kW (1974) to about 10,000 (1990), with the last N4 reactors about 3.4-3.5 times as costly per kW as the first
units, across all 24 cost-allocation scenarios [grubler2010costs-f2]. Grubler argues that design changes driven by
the utility, the equipment industry and the research agency, culminating in an all-French N4 design, were the main
cause, and notes the precise reasons await research [grubler2010costs-f3, draft]. Official cost projections stopped
reflecting known overruns in the 1990s [grubler2010costs-f4, draft].

**Cross-country variation.** Across seven countries, overnight construction cost trends vary by era, country and
experience; outside the US escalation was much milder and some countries and eras saw absolute declines, leading the
authors to conclude there is no inherent escalation trend [lovering2016historical-f1, abstract-only]. The US escalated
rapidly [lovering2016historical-f2, abstract-only].

## 4. Contradiction (unresolved)

Grubler infers about 3.5 times real escalation in France from aggregate spending [grubler2010costs-f2]; Lovering et al.
use reactor-level overnight costs and find milder escalation outside the US [lovering2016historical-f1, abstract-only].
The disagreement turns on measurement: overnight costs exclude interest during construction, which grows with delays,
and the French cost series is reconstructed from aggregates. The published reply by Koomey, Hultman and Grubler
(2017) and the reactor-level French analyses by Escobar Rangel and Leveque (2015) and Berthelemy and Escobar Rangel
(2015) (all citation leads, outside corpus, not extracted) are needed before the evidence base can say whether nuclear
costs fall with experience under any conditions. Until then the correct statement is: **the corpus contains
contradictory descriptive evidence and no causal evidence on nuclear learning.**

## 5. Transferability test

| General finding | Transfers to nuclear? | Why |
|---|---|---|
| Learning-by-doing in batteries [barwick2025drive-f1, draft] and learning rates of 20-33 percent in PV [helveston2022quantifying-f4, draft] | **No** | Nuclear plants are few, very large, site-built and heavily regulated; the French data show negative learning [grubler2010costs-f2]. Modular-product learning rates should not be applied to large reactors. Whether they apply to factory-built SMRs is an open empirical question with no corpus evidence. |
| Shipbuilding: no within-firm learning and wasteful entry subsidies [barwick2025industrial-f6, barwick2025industrial-f4] (STR) | **Partly, as a caution** | Ships are also large, engineered, low-volume products. The shipbuilding null is consistent with the French evidence that learning is not automatic in lumpy capital goods, but ships are built in factories and repeated far more often than reactors. |
| Korean HCI targeting raised output and productivity and experience is associated with falling costs [lane2025manufacturing-f1, lane2025manufacturing-f4] | **Not established** | Lane's targeted sectors are heavy and chemical industries; the corpus does not say whether nuclear construction was among them, and Lane's experience-cost link is associational. |
| Output-based credits beat upfront grants on output per public dollar in US wind [aldy2023investment-f1, aldy2023investment-f3] (QE + MOD) | **Weakly** | Aldy et al.'s margin is operating performance of plants already sited. Existing reactors run at high capacity factors, leaving little operating margin to improve; the binding nuclear barrier is construction risk, which output credits do not address directly. This is a reasoned inference, not tested. |
| Loan guarantees did not default where projects had long-term offtake [gao2015doe-f3, draft] (DESC) | **Partly** | Regulated cost recovery or long-term PPAs play the offtake role for reactors, but the LPO portfolio studied was dominated by solar and the defaults were in manufacturing; no nuclear loan outcome is reported in the extracted findings. |
| "Letting losers go" requires benchmarks and monitoring [juhasz2024new-f2] (review) | **Yes, and the French case illustrates the failure mode** | The same closed institution designed, built and evaluated reactors, and cost projections stopped tracking overruns [grubler2010costs-f4, draft]. Speed and accountability traded off within one institutional design. |
| Licensing a proven foreign design first enabled fast standardised scale-up; moving to an all-domestic design reset learning [grubler2010costs-f3, draft] | **A within-sector hypothesis relevant to allied harmonisation** | Bears on whether allies should share reactor designs. It rests on one author's interpretation of one programme. |
| Mission-agency R&D (DARPA, ARPA-E) produces patents and publications [goldstein2018simultaneous-f1; fuchs2010rethinking-f1] (ASSOC, QUAL) | **Not for deployment** | These studies measure research outputs, not demonstration or deployment. Nothing in the corpus tests whether demonstration funding moves reactors to commercial operation. |

## 6. Gaps and leads

* Resolve the cost-trajectory contradiction: full text of Lovering et al. (2016); citation leads Koomey, Hultman and
  Grubler (2017), Escobar Rangel and Leveque (2015), Berthelemy and Escobar Rangel (2015).
* `candidates.csv` (outside corpus, not extracted): "Sources of Cost Overrun in Nuclear Power Plant Construction Call
  for a New Approach to Engineering Design" (2020; screened out, should be reconsidered because it decomposes overrun
  causes); "Meta-Analysis of Advanced Nuclear Reactor Cost Estimations" (2024; screened out; note that cost
  *estimates* are not outcomes); "Quantitative evaluation of contracting mechanisms for sharing cost and risk in
  nuclear construction" (2026) and "Assessment of cost and schedule performance in construction of key nuclear
  reactors" (2025), both screened in.
* No evidence at all on: FOAK cost-sharing, advanced reactor demonstration programmes, HALEU and enrichment capacity,
  nuclear export finance, nuclear workforce, or enhanced geothermal and other advanced thermal technologies. These
  are plain gaps.

## 7. Bottom line

The corpus supports only descriptive statements: a centralised, standardised programme can deploy fast
[grubler2010costs-f1], and costs can still rise with scale when designs keep changing [grubler2010costs-f2]. Whether
nuclear costs fall with experience is contested within the corpus and untested causally. No instrument for advanced
nuclear or advanced thermal technologies has any evidence here; NEIS statements about which instruments fit nuclear
rest on IPS expert priors.

## 8. Additions after waves 2-3 (2026-12-10)

Waves 2-3 add the cost-learning leads and several audits (14 nuclear-tagged studies, 62 findings, none causal). Same
marking conventions as above.

**Cost learning: still contested, but narrower.** On audited French costs, real cost per kW still rose, at 3.76
percent a year rather than 8.97 [escobarrangel2015revisiting-f1] (DESC); cost fell only with experience in the same
reactor type and palier [escobarrangel2015revisiting-f3] and in repeat units of one model by one architect-engineer
[berthelemy2015nuclear-f1] (ASSOC). Koomey et al. argue the French data understate costs by more than 30 percent and
that only South Korea shows modern declines, on unverifiable data [koomey2017reply-f2; koomey2017reply-f3, draft].
US plants show negative learning, with indirect costs dominant [eashgates2020sources-f1, f2, draft]. Agreed across
sources: standardisation is associated with shorter lead times and lead time drives cost
[berthelemy2015nuclear-f2]. **Contradiction on scale:** larger reactors cost less per MW in one study
[berthelemy2015nuclear-f4] and more in another [escobarrangel2015revisiting-f2].

**Construction risk now has descriptive evidence.** More than 97 percent of 180 reactors overran budget, by a mean 117
percent [sovacool2014international-f1, draft]; every EPR overran, and Flamanville 3 cost 3.3 times its forecast
[ccomptes2020filiere-f2, f4, draft]; nuclear demonstrations were the most often cancelled [nemet2018valley-f1].

**Instruments (audit evidence).** Hinkley Point C's expected CfD top-ups rose as wholesale prices fell, the deal was
negotiated bilaterally, and the strike price is very sensitive to the cost of capital [nao2017hinkley-f1 to f3,
draft]. LPO was not on track to use its authority and applied its innovation test only at intake [gao2025doe-f1, f4].
OBBBA kept the existing-nuclear production credit [buffie2025iraa-f4, draft].

**Transferability.** All learning data are pre-2010 fleets (France, US) or one-off EPRs. Nothing covers SMRs or advanced
reactors. Design-stability and repeat-builder conditions are the only transferable regularity, and it is associational.

**Revised bottom line.** Learning appears only within standardised series built by the same organisation (ASSOC);
overruns are near-universal (DESC); CfD and loan instruments carry large fiscal exposure to price and financing
assumptions (audit). No causal evidence for any nuclear instrument.
