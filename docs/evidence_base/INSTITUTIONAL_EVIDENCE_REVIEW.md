# Institutional evidence review (brief section 20, Pillar III)

**Status: AI-provisional; not researcher-verified.** Drafted 2026-12-10 against Evidence Base v0.1.0 (2026-12-09).
Nothing here has been checked by a NEIS researcher. The corpus is a purposive seed corpus of 57 studies, not a
systematic review, so absence of evidence below often means "not yet searched", not "does not exist".

Records: `data/evidence_base/curated/institutional_cases.yml` (INST-001 to INST-015; INST-016 to INST-027 added
2026-12-10; INST-028 to INST-046 added 2026-12-12). Section 12 (2026-12-12) updates sections 1-11 where they differ.
Related: interoperability module (`INTEROPERABILITY_EVIDENCE_REVIEW.md`), claim C12 in `curated/claims.yml`.

## 1. What this module can and cannot conclude

The module cites 91 findings from 28 studies. Of these, 60 are source_checked by an independent AI pass, 22 are
draft extractions (unchecked, marked "draft" below) and 9 are abstract-only (marked "abstract-only", weaker still).
By design: 28 quasi-experimental, 11 structural, 12 associational, 18 descriptive (mostly audits), 10 qualitative,
7 syntheses, 4 modelled, 1 theory.

Three limits shape every conclusion:

1. **Almost no study varies the institution itself.** The causal findings mostly estimate the effect of an
   *instrument* (a grant, a tax incentive, a subsidy package) delivered by some institution. What the institution
   contributed is then inferred, usually by the authors and usually without a test. Only Bandiera et al. (2009)
   compare the same purchase across governance types [bandiera2009active-f1, draft], and Goldstein and Narayanamurti
   (2018) compare agencies within DOE [goldstein2018simultaneous-f1], both without random assignment.
2. **Activity outcomes dominate.** Jobs, investment, output and market share are well covered. Productivity, fiscal
   return and welfare are covered in fewer cases and often come out null or adverse (see section 4).
3. **Audits describe; they do not evaluate effectiveness.** The three government audits (GAO 2015, GAO 2024, ECA
   2022) document what institutions did and lacked. None has a counterfactual.

So the module can say which arrangements were *associated* with which outcomes, which ones failed visibly, and which
prerequisites were missing. It mostly cannot say that one institutional design *causes* better industrial-policy
outcomes than another.

## 2. Cases at a glance

| Case | Arrangement | Country | Strongest evidence | What it demonstrates | What it does not |
|---|---|---|---|---|---|
| INST-001 | Central purchasing agency (Consip) | ITA | Structural + associational | Waste mostly passive, not captured (model decomposition); bodies buying through a small expert unit pay ~28% less (price comparison, not causal) [bandiera2009active-f3, bandiera2009active-f4] | Transfer to strategic or bespoke procurement |
| INST-002 | ARPA-model agencies (DARPA, ARPA-E) | USA | Qualitative + associational | A coordination mechanism; more joint patent-publication output [fuchs2010rethinking-f1, goldstein2018simultaneous-f1] | Any commercial or industrial effect |
| INST-003 | Scored competitive grants (SBIR) | USA | Quasi-experimental (RD) | Phase 1 raises VC and patents; revenue indicator undated, magnitude not interpretable [howell2017financing-f1, howell2017financing-f2, howell2017financing-f3]; Phase 2 does not [howell2017financing-f5] | Resolution of crowding-out dispute |
| INST-004 | Tax-code delivery (bonus depreciation; PTC vs 1603 grant) | USA | Quasi-experimental | Investment response [zwick2017tax-f1]; cash grant cut output ~10% vs per-MWh credit [aldy2023investment-f1] | Productivity, strategic outcomes |
| INST-005 | Competing state/local firm-specific deals | USA | Quasi-experimental | Narrow job gains [slattery2020evaluating-f1], cost per job $11.5k-$858k [slattery2020evaluating-f4], spillovers negative in ~40% of cases [greenstone2010identifying-f4] | Positive countywide effects |
| INST-006 | Discretionary grants under external aid caps (RSA) | GBR | Quasi-experimental (IV) | Jobs and investment in small firms [criscuolo2019causal-f1]; no TFP [criscuolo2019causal-f4] | Screening of large-firm non-additionality |
| INST-007 | Federal regional corporation (TVA) | USA | Quasi-experimental + structural | Manufacturing effects persist after transfers end [kline2014local-f1]; national gain via infrastructure only [kline2014local-f4, kline2014local-f5] | Transfer beyond 1930s conditions |
| INST-008 | Public credit office (DOE LPO) | USA | Descriptive audit | Default and cost record [gao2015doe-f2]; contractor reliance [gao2015doe-f5, draft] | Additionality |
| INST-009 | Strategic stockpile (NDS) | USA | Descriptive audit | Missing data, release criteria, money [gao2024national-f1, gao2024national-f4] | Whether any stockpile works |
| INST-010 | State development bank (BNDES) | BRA | Associational | Transfer without detectable additionality [lazzarini2015state-f2]; political influence [lazzarini2015state-f4] | Causal effect |
| INST-011 | Central plan + provincial delivery + White List | CHN | Structural | Large activity effects [barwick2025industrial-f1] at ~18% profit return on outlays [barwick2025industrial-f3]; SOE-favouring list [barwick2025industrial-f5, draft] | Observed effect of better design |
| INST-012 | Developmental state, planning + state credit (Korea HCI) | KOR | Quasi-experimental | Large persistent output, export, labour-productivity gains [lane2025manufacturing-f1, lane2025manufacturing-f2, lane2025manufacturing-f3] | Net benefit; the role of bureaucratic capacity |
| INST-013 | Integrated state utility (French nuclear) | FRA | Descriptive + qualitative | Speed and scale [grubler2010costs-f1]; rising unit costs [grubler2010costs-f2] | That governance caused either |
| INST-014 | Supranational joint negotiator (EU vaccines) | EUU | Descriptive audit | Volume target met [eca2022eu-f1]; slow start [eca2022eu-f3]; weak contracts [eca2022eu-f4] | That pooling beat alternatives |
| INST-015 | Normative frameworks: capacity, capture, discipline | WLD | Models, syntheses, theory | Capture weight ~0.3 flips modelled gains to losses [garciamacia2025industrial-f2] | Any test of exit or discipline mechanisms |

## 3. Which instruments demand more administrative capacity

The corpus supports an ordering by *decision load on the state*, not a ranking of instruments. Capacity demand is
inferred from what each arrangement requires officials to decide; it is not measured in any study.

| Arrangement | What officials must decide | Capacity demand (inferred) | Corpus evidence on outcomes |
|---|---|---|---|
| Tax-code incentive (INST-004) | Statutory eligibility only | Low for the state; high for the recipient (needs tax liability) | Investment rises, concentrated in small and taxable firms; firms without taxable income do not respond [zwick2017tax-f2, zwick2017tax-f3, draft] |
| Rules-set eligibility map + capped discretionary grant (INST-006) | Area map and cap by rule; individual appraisal | Moderate | Jobs and investment in small firms; large firms non-additional [criscuolo2019causal-f2, draft] |
| Scored competition with cutoff (INST-003) | Rank applicants within a topic | Moderate (peer review) | Phase 1 effective at the margin, Phase 2 not [howell2017financing-f1, howell2017financing-f5] |
| Central framework purchasing (INST-001) | Tender standard goods | Low headcount, specialised skill | Large savings on standard goods [bandiera2009active-f4] |
| Public credit and guarantees (INST-008) | Underwrite projects, price risk, monitor | High; partly bought from contractors [gao2015doe-f5, draft] | Low portfolio loss rate, no additionality evidence [gao2015doe-f2] |
| Development bank lending and equity (INST-010) | Select firms, price credit | High | No investment or profitability effect detected [lazzarini2015state-f2, lazzarini2015state-f3, draft] |
| Mission agency programme management (INST-002) | Choose problems, fund rival approaches, convene, cut | High per person, low headcount | Mechanism documented; effectiveness not tested |
| Negotiated firm-specific deals (INST-005, INST-011) | Value case-specific spillovers, negotiate terms, monitor delivery, select firms | Highest | Narrow activity gains; widely varying returns; negative spillovers in ~40% of cases [greenstone2010identifying-f4]; low fiscal return in China [barwick2025industrial-f3] |
| Single national builder (INST-013) | Design, build and evaluate | Very high and concentrated | Fast build-out with rising unit costs [grubler2010costs-f1, grubler2010costs-f2] |

Three points follow, each with its evidence basis:

- **Broad tax incentives versus negotiated deals.** Both produce activity effects in the corpus (quasi-experimental
  in each case: [zwick2017tax-f1]; [slattery2020evaluating-f1]). Negotiated deals require far more judgement and show
  much wider dispersion of cost and return [slattery2020evaluating-f4, greenstone2010identifying-f4]. Neither
  arrangement shows productivity gains in the corpus. The trade-off is not "cheap and weak" versus "costly and
  strong": it is low discretion with poor targeting versus high discretion with high variance. The corpus contains no
  study that compares the two on the same objective.
- **Discretion did not screen for additionality where it was tested.** RSA appraisal let large firms claim support
  for activity they would have done anyway [criscuolo2019causal-f2, draft]; BNDES shows no investment effect
  [lazzarini2015state-f2]; merit selection in SBIR favoured incumbents [wallsten2000effects-f3, abstract-only]. This
  is consistent across three designs and countries but each finding is either draft, associational or abstract-only.
- **Recipient-side capacity also binds.** Tax incentives miss firms without taxable income [zwick2017tax-f3, draft],
  and the cash workaround in the 1603 programme reduced output per dollar [aldy2023investment-f1, aldy2023investment-f3].

## 4. Capture versus passive inefficiency: an unresolved tension

The political-economy literature treats capture as the main governance risk. The corpus does not settle whether it is.

| Evidence | Direction | Type |
|---|---|---|
| ~82%+ of Italian procurement waste is passive, not active [bandiera2009active-f3] | Capacity matters more than capture | Structural, source_checked |
| BNDES loans larger for donors to winning candidates [lazzarini2015state-f4] | Capture present, alongside competent screening | Associational |
| US 2018 tariff protection followed county electoral competitiveness [fajgelbaum2020return-f6, draft] | Political targeting of protection | Descriptive |
| China's White List favoured SOEs over efficient yards [barwick2025industrial-f5, draft] | Selection drift toward incumbents | Structural (simulated alternative) |
| Political-influence weight of ~0.3 turns modelled gains into losses [garciamacia2025industrial-f2] | Capture can reverse the sign | Modelled |
| Rent-seeking and developmental states are observationally equivalent in older correlational work [juhasz2024new-f3] | The question cannot be settled with that evidence | Synthesis |

Reading: capture is documented in three settings, all observational or modelled. The one study that decomposes waste
finds passive inefficiency dominates, in procurement of standard goods. These are different activities, so the two
results do not strictly contradict each other, but together they mean NEIS should not assume capture is the binding
constraint and should not assume it is absent. Juhasz and Lane (2024) separate the two constraints (choice of
policy vs implementation) [juhasz2024political-f2, abstract-only]; the corpus has evidence on both and a test of
neither as a cause of industrial-policy outcomes.

## 5. Credible commitment and policy persistence

There is **no study in the corpus that estimates the effect of policy credibility or uncertainty on investment.** The
available evidence bears on persistence of *effects* after support ends, and on the value of temporary support,
which is related but not the same.

- Effects that outlast support (quasi-experimental): TVA manufacturing kept growing after transfers ended
  [kline2014local-f1]; Korea's export gains materialised after the HCI drive ended [lane2025manufacturing-f2]; a
  temporary 12-year shock had persistent location effects in France, though tariffs on cotton goods continued after
  1815 [juhasz2018temporary-f2] (Juhasz 2018);
  Korean subsidised firms grew faster for 30 years [choi2025longterm-f1, abstract-only].
- Effects that did not outlast support: TVA agricultural gains reversed when transfers lapsed [kline2014local-f2];
  three years of Indian local content protection did not close the cost gap or create exports
  [probst2020shortterm-f5].
- Temporary versus permanent (structural, simulated): temporary, counter-cyclical support roughly doubled the
  return in Chinese shipbuilding [barwick2025industrial-f5, draft].
- Temporary incentives can retime rather than add investment (design note on [zwick2017tax-f1]).
- Credibility of public information: French official cost projections stopped reflecting known overruns and lost
  credibility [grubler2010costs-f4, draft, interpretive].

What this means: the corpus is consistent with "temporary support can have persistent effects where the activity
is self-sustaining afterwards (manufacturing with agglomeration or learning)" and contradicts any general claim
that temporary support is sufficient (Indian LCR; TVA agriculture). It says nothing direct about whether
predictable, long-dated commitments raise private investment. That is a gap, not a finding.

## 6. Normative proposals versus demonstrated effectiveness

| Proposal | Source | Status in corpus |
|---|---|---|
| Pair promotion with discipline; withdraw support from poor performers | [hausmann2003economic-f3] | Stylised history; no counterfactual; authors call it crude |
| The decisive capability is letting losers go: benchmarks, monitoring, reversal | [juhasz2024new-f2] | Argument and anecdote; not tested |
| Failure is likely when policy exceeds governance capacity | [juhasz2024political-f1, abstract-only] | Argument |
| Targeting needs information governments rarely have | [pack2006case-f3] | Synthesis; partly answered by network-position targeting in hierarchical economies [liu2019industrial-f4] |
| ARPA-style empowered programme managers | [fuchs2010rethinking-f1] | Mechanism documented; effectiveness not tested |
| HCI success hinged on bureaucratic capacity | Lane (2025) policy-case note on [lane2025manufacturing-f1] | Interpretation; not tested |
| Federal discipline on interstate bidding | Curation note on [slattery2020evaluating-f4, greenstone2010identifying-f4] | Inference; not tested |
| Build evaluation into new institutions | ECA finding of its absence [eca2022eu-f6] | Absence documented; benefit of presence not tested |

Demonstrated (with a counterfactual) in the corpus: activity effects of specific instruments delivered by specific
institutions (INST-003, -004, -005, -006, -007, -012), a structural decomposition of public waste (INST-001), and a
structural estimate of the fiscal return of a centrally planned programme (INST-011). Not demonstrated: that any
governance feature (autonomy, discipline, exit rules, centralisation) caused better outcomes.

## 7. Second-best institutional strategies under existing US constraints

The US constraints taken as given here: fragmented authority across agencies and Congress, annual appropriations,
fifty states competing for plants, a federal workforce with limited deal-making and underwriting depth, heavy use
of the tax code, and no supranational state-aid discipline. The strategies below are **inferences** from the corpus,
each with the evidence it rests on and what would show it wrong. None is a ranking of instruments.

| # | Second-best strategy | Evidence basis | Weakness | What would falsify it |
|---|---|---|---|---|
| S1 | Where the barrier is broad (cost of capital, demand), prefer low-discretion delivery (tax code, formula) and accept imperfect targeting | Activity effects without selection [zwick2017tax-f1]; discretion did not screen additionality [criscuolo2019causal-f2, draft; lazzarini2015state-f2] | Misses non-taxable firms [zwick2017tax-f3, draft]; no productivity evidence | Evidence that discretionary programmes in the US achieve higher additionality per dollar |
| S2 | Where selection is unavoidable, use scored competition with recorded ranks, so the programme is evaluable from the start | Phase 1 RD results [howell2017financing-f1]; ranks enabled the evaluation | Phase 2 null [howell2017financing-f5]; crowd-out dispute [wallsten2000effects-f1, abstract-only] | Scored programmes showing no better outcomes or evaluability than negotiated ones |
| S3 | Concentrate scarce discretionary capacity in small expert units rather than spreading it | Consip ~160 staff, large savings [bandiera2009active-f4]; DARPA mechanism [fuchs2010rethinking-f1] | Descriptive and qualitative; standard goods only for Consip | Evidence that small units are captured or overwhelmed on complex deals |
| S4 | Cap and rule-set the parameters of negotiated deals (eligibility maps, maximum aid intensity) instead of leaving them open | RSA caps set by external rules and still produced jobs [criscuolo2019causal-f1]; deal cost per job varies 75-fold without caps [slattery2020evaluating-f4] | US has no external enforcer; caps would need statute | Capped programmes showing no lower cost dispersion |
| S5 | Use federal leverage to discipline interstate bidding for plants that would locate in the US anyway | Narrow, high-variance gains [slattery2020evaluating-f1, slattery2020evaluating-f2, greenstone2010identifying-f4]; TVA shows local gains largely relocated from elsewhere [kline2014local-f4] | Untested proposal; political feasibility not assessed | Evidence that interstate bidding raises total US investment rather than relocating it |
| S6 | Tie public credit to verifiable revenue (offtake) and fund underwriting capacity in-house | No defaults among projects with offtake [gao2015doe-f3, draft, descriptive]; contractor reliance and fee shortfall [gao2015doe-f5, draft] | Small number of defaults; offtake correlates with technology type | Defaults among offtake-backed projects at similar rates |
| S7 | Write review, exit and evaluation into the authorising instrument | Absence of review let costs be hidden [grubler2010costs-f4, draft] and left joint procurement unbenchmarked [eca2022eu-f6]; exit argued as decisive [juhasz2024new-f2] | Normative; no test of a review mechanism working | Programmes with built-in review showing no difference in termination of failing support |
| S8 | Before funding stockpiles or similar security tools, establish the prerequisites (demand data, release rules, sustained money) | NDS lacked all three [gao2024national-f2, draft; gao2024national-f3, draft; gao2024national-f4] | Audit evidence of failure, not evidence that prerequisites suffice | A stockpile that met prerequisites and still failed to reduce disruption costs |
| S9 | Prefer output-linked over upfront support where output is the objective and tax capacity allows | Cash grant reduced output ~10% [aldy2023investment-f1] at ~12% higher cost per MWh [aldy2023investment-f3, modelled] | One sector (wind); published version's broader claim is abstract-only [aldy2023investment-f6] | Output-linked support underperforming upfront support where financing constraints bind |

## 8. Contradictions and tensions (not smoothed)

| Topic | One side | Other side | Why they may differ |
|---|---|---|---|
| Crowding out of private funding by R&D grants | No average crowding out of VC [howell2017financing-f1] | Dollar-for-dollar crowd-out of firm R&D [wallsten2000effects-f1, abstract-only] | Different outcome, agency, period, design; Wallsten abstract-only |
| Spillovers from large plants | Incumbent TFP +12% [greenstone2010identifying-f1] | No countywide employment effect [slattery2020evaluating-f2]; spillovers mixed [slattery2020evaluating-f5] | Different outcomes and samples |
| Korea and Japan targeting | Output, exports, labour productivity, forward linkages up [lane2025manufacturing-f1, lane2025manufacturing-f2, lane2025manufacturing-f3, lane2025manufacturing-f5] | No faster TFP, few linkages [pack2006case-f1, pack2006case-f2] | Different methods and measures; older work correlational [juhasz2024new-f3] |
| Centralised delivery | Fast French build-out [grubler2010costs-f1] | Rising unit costs and suppressed cost feedback [grubler2010costs-f2, grubler2010costs-f4, draft] | Same institution; speed and accountability trade off (interpretive) |
| Binding governance risk | Passive waste dominates [bandiera2009active-f3] | Capture documented [lazzarini2015state-f4; fajgelbaum2020return-f6, draft] | Different activities; no study measures both |

## 9. Evidence gaps

- No study that randomises or quasi-randomly varies institutional design for industrial policy (agency autonomy,
  exit rules, review mechanisms, centralisation).
- No evidence on credible commitment or policy uncertainty as a determinant of private investment in clean
  industries.
- No causal evaluation of any critical-minerals stockpile, price floor or offtake programme (INST-009).
- No evidence on clawbacks or performance conditions in US firm-specific deals.
- No evidence on the administrative cost of instruments per dollar delivered, except the LPO audit (INST-008).
- No evaluation of IRA- or CHIPS-era institutions; any reference to them is outside corpus.
- Leads already logged (outside corpus, not extracted): Goldstein et al. (2020) on ARPA-E business outcomes; Best,
  Hjort and Szakonyi on individuals and organisations in state effectiveness, which extends Bandiera et al.

## 10. Bearing on claim C12 ("Institutional capacity constrains feasible policy design")

C12 is currently rated `insufficient_evidence`. This review does not change the registry (it is owned elsewhere).
Suggested reading for the reviewer: the corpus shows repeatedly that missing capacity coincided with failure
(INST-008, -009, -013, -014) and that discretion did not deliver additionality where tested (INST-006, -010), but
it has no design that isolates capacity as the cause. A defensible formulation would be: "Arrangements that demand
case-by-case judgement show wider variation in cost and return, and documented failures coincide with missing
administrative prerequisites; whether capacity causes these outcomes is untested." Confidence: low.

## 11. Update after waves 2-3 (2026-12-10)

Twelve institutional cases added (INST-016 to INST-027); AI-provisional. Almost all new evidence is audit-based
(descriptive): it shows how delivery went, not whether a different arrangement would have done better.

- **New US offices outran their capacity.** OCED grew from 12 staff without a workforce plan or programme risk
  assessment, then lost 85 percent of staff including all independent assessors (INST-016) [doeoig2025regional-f3,
  gao2026department-f2]; GDO delegated GRIP award management with no programme-level oversight or measurable
  objectives (INST-017) [doeoig2025grid-f1, doeoig2025grid-f2]; LPO cannot use most of its authority before it expires
  (INST-018) [gao2025doe-f1]; the CHIPS office made no awards under its smaller-supplier NOFO for over a year (INST-019)
  [docoig2025commerce-f2]; DPA Title III was limited by one contracting agent and budget rules (INST-023)
  [gao2025defense-f3]; IRS had data for 6 of 21 IRA credits after 2.5 years (INST-025) [gao2025energyrelated-f1].
- **Durability is a separate constraint.** CHIPS milestones renegotiated and R&D bodies cancelled after a change of
  administration (INST-019) [gao2026semiconductors-f2, gao2026semiconductors-f4]. Capacity and political reversal are
  confounded in the 2025 cases.
- **Interpretation is a design choice.** IRS guidance on leases decided whether EV content rules bound (INST-025,
  causal) [allcott2024effects-f1].
- **Fiscal reporting.** FCRA scoring makes credit look cheaper than grants; fair-value cost is much higher (INST-018,
  modelled) [lucas2016credit-f1, lucas2016credit-f2].
- **Mandate and capture.** An equity-mandated agency steered an efficiency-framed cluster scheme to declining firms
  (INST-026) [martin2011public-f1]; Korean HCI allocation raised misallocation and Japanese support went to low-growth
  sectors (INST-027) [kim2021plantlevel-f4, beason1996growth-f1 (abstract)].
- **European cases.** The EU Chips Act lacked ex-ante evaluation and a mandate over national aid (INST-020)
  [eca2025eu-f3, eca2025eu-f4]; IPCEI conditions favoured high-capacity states and large firms (INST-024, qualitative)
  [schmitz2025costs-f2]; unarbitrated rivalry between two state nuclear firms (INST-021) [ccomptes2020filiere-f3];
  bilateral FOAK negotiation with one developer weakened UK bargaining power (INST-022) [nao2017hinkley-f3], while owner
  architect-engineer capability went with lower nuclear costs (associational) [berthelemy2015nuclear-f5].
- **Bearing on C12.** Consistency is much greater; confidence stays low because no study varies capacity causally.

## 12. Institutional design for NEIS (2026-12-12)

**Status: AI-provisional; not researcher-verified.** Written after extraction waves 4-5 (241 studies in the build,
993 findings). Nineteen records added (INST-028 to INST-046). The module now cites 273 findings from 84 studies:
107 source_checked, 158 draft, 8 abstract-only; by designation 121 descriptive, 47 qualitative, 43 quasi-experimental,
27 associational, 11 structural, 11 modelled, 11 synthesis, 2 theory. Of the 127 findings added today, 102 are draft
and 98 are descriptive or qualitative. The new material is mostly audits and case histories: it shows how delivery
went wrong, and rarely what would have gone better. Where this section says "inference", no study tests the claim.

### 12.1 What waves 4-5 change in this module

- **Capacity changes which design works (one causal study, outside industrial policy).** In Russian procurement a
  domestic-preference rule lowered prices and raised participation mainly where individual buyers were ineffective,
  and did little or harm where they were effective (INST-040) [best2023individuals-f3, causal, draft]. This is the
  interaction claim C12 asserts. The registry (owned elsewhere) now rates C12 moderate; this review agrees for the
  tested formulation but notes the interaction is shown in one procurement setting, not in an industrial programme.
- **The commitment gap in section 5 is partly filled.** Unplanned lapses have measurable costs: exports of the most
  ExIm-dependent industries fell about 2.2-2.6 percent after the 2015 lapse, about 55 cents per dollar of lost support
  [kurban2022does-f1, causal]; wind additions fell in PTC lapse years even though lapses were later covered
  retroactively [barradale2010impact-f1, descriptive, draft] (INST-036). Still missing: any estimate that long-dated
  commitments raise investment beyond avoiding lapse costs.
- **Durability is now a documented constraint in its own right** (INST-035, INST-037), separate from capacity and
  capture, although the 2025 cases confound all three.
- **Capture shows up at the margin and through information, not wholesale.** TARP approvals favoured connected banks
  by about 6-9 points while mostly following the mandate [duchin2012politics-f1, duchin2012politics-f4, associational,
  draft]; US chip-trade positions followed the industry association, which held an effective veto, with no independent
  government view [irwin1996trade-f5, qualitative, draft]. Section 4's reading stands: do not assume capture is the
  binding constraint, and do not assume it is absent.

### 12.2 What the corpus shows, by institutional function

| Function | What the corpus shows | Strongest evidence | What it does not show |
|---|---|---|---|
| Sector roadmaps and targets | No study evaluates a roadmap as such. Documented failure modes: EU hydrogen targets rested on existing fossil use and an industry lobby paper, with non-binding national targets [eca2024eu-f1, draft]; rules came late and investors waited [eca2024eu-f3, draft]; German deployment ran 2-3 times above plan with no manufacturing plan [ergen2026industrial-f4]; US regional strategies were written in weeks, each with its own metrics [parilla2022future-f1, parilla2022future-f4, draft]; gradual upscaling of demonstrations beat leaps [nemet2018valley-f5] | Descriptive audits; one synthesis | Whether having a roadmap improves outcomes |
| Interagency coordination | A joint office following leading practices did not deliver when the binding constraints (grid power, transformers, Title 23 rules, matching funds) sat outside its authority [gao2025electric-f3, gao2025electric-f4] (INST-030); documented gaps are mundane: undefined data terms, no de-duplication [gao2025broadband-f2, gao2025broadband-f3, draft], uncoordinated oversight of overlapping awards [doeoig2013department-f3, draft]; a coordinating council expiring decades before the incentive [gao2020opportunity-f4, draft]; unarbitrated rivalry between state firms [ccomptes2020filiere-f3, draft]; an EU centre controlling about 10 percent of funding [eca2025eu-f4] | Descriptive and qualitative audits (Joint Office source_checked) | That a joint office beats separate agencies |
| Budget alignment | Authorisation far above appropriation (Tech Hubs about 11 percent) [crs2026tech-f1, draft]; obligation far ahead of disbursement (DOE about 7-8 percent of IIJA and IRA authority disbursed by September 2025) [gao2026funding-f1, draft]; tax expenditures outside budget and performance review [gao2005government-f2, draft] (INST-028); post-enactment cost re-estimates of uncapped credits by multiples [tigta2024review-f3, crs2026section-f5, buffie2025iraa-f3, draft]; FCRA scoring understating credit cost [lucas2016credit-f1, modelled, draft]; a spend-quickly deadline that removed stage gates [gao2021carbon-f4] | Descriptive; one model | That aligned budgets improve outcomes. Slow disbursement of cost-reimbursement awards is partly by design and is not itself evidence of failure |
| Public-private information exchange | Mechanism: programme managers convening competitors around platforms [fuchs2010rethinking-f1, fuchs2010rethinking-f3, draft]; consortium results associated with members' technological proximity and basic orientation, not centralised governance [branstetter2002research-f3, branstetter2002research-f4]. Failure modes: one producer coalition's veto [irwin1996trade-f5, draft]; a target from a lobby paper [eca2024eu-f1, draft]; comments not logged in rule-making [tigta2024review-f2, draft]; optimistic public demand forecasts eroding supplier trust [dalberg2021gavi-f5, draft]; a support coalition splitting with no adjustment [ergen2026industrial-f3]. Corrective: organised downstream users removed the chip price provisions [irwin1996trade-f3, draft] | Qualitative and associational | Any test of a deliberation council or of embedded autonomy; both are untested in the corpus, not shown ineffective |
| Evaluation and adaptive governance | Evaluability is a design choice: recorded ranks allowed causal evaluation of SBIR [howell2017financing-f1]; OZ, PTC/ITC and 45X were left unevaluable [gao2020opportunity-f1, gao2015electricity-f1, crs2026section-f2, draft]; GAO recommendations sat unimplemented for 20 years [gao2025energyrelated-f2, draft]; commissioned impact figures stood in for appraisal in Japan [negrine2025chips-f5, draft]; independent AMC evaluations identified the failed design element (subsidy tied to volume, not price) [dalberg2021gavi-f3, draft]. Adaptation: stage gates and cost controls waived [gao2021carbon-f3]; go/no-go reviews stalled [gao2026department-f3]; commodity agreements without a rule to revise price ranges collapsed [gilbert1996international-f1, draft]; follow-up audit produced partial learning [ccomptes2025filiere-f4, draft]; OCED improved after GAO review [gao2024clean-f3, abstract-only] | Descriptive and qualitative; one quasi-experiment enabled by design | That built-in review improves outcomes; that sunset reviews discipline programmes (no evidence either way) |
| Administrative capacity by instrument | See the update to the section 3 table below | Mostly inferred from audits; one causal interaction [best2023individuals-f3] | A measured capacity cost per dollar for any instrument |
| Capture | Marginal capture in discretionary selection [duchin2012politics-f1]; capture through information dominance [irwin1996trade-f5]; ExIm support not going mainly to financially constrained industries [kurban2022does-f3, associational] | Associational and qualitative | A decomposition of capture versus passive waste in industrial policy; Bandiera et al. remains the only decomposition, in procurement [bandiera2009active-f3] |
| Political durability | Selective reversal in 2025: open-ended consumer and deployment credits cut, allocated and manufacturing support mostly kept [buffie2025irab-f1, buffie2025iraa-f2, buffie2025iraa-f4, draft]; but allocated grants were also cancelled or paused [crs2026tech-f2, gao2025electric-f5] and CHIPS milestones renegotiated [gao2026semiconductors-f2, draft]; local investment bought little political protection [muller2025big-f1, morton2026electoral-f4, draft] | Descriptive (one episode); two quasi-experiments on votes | Why some support survived; whether allocation or contracting causes durability |

**Update to the section 3 capacity table** (inferred decision load; not measured):

| Arrangement | What officials must decide | Capacity demand | Corpus evidence |
|---|---|---|---|
| Simple rule applied by many officials (INST-040) | Apply the rule | Low, but the rule's effect depends on who applies it | Helped weak buyers, not strong ones [best2023individuals-f3, causal, draft] |
| Uncapped tax credit (INST-028, -029, -044) | Write rules; collect data | Low decision load; high rule-writing and data load | Rules a year late [tigta2024review-f1, draft]; claims not linkable to projects [gao2015electricity-f1, draft]; delivery system for elective pay built in about two years [tigta2024inflation-f1, draft] |
| Capped, allocated tax credit (48C) | Rank applications; certify | Moderate | 13 allocated projects certified after 18 months [irs2025certifications-f1, draft]; survived 2025 [buffie2025iraa-f4, draft] |
| Competitive regional strategy grants (INST-038) | Judge strategies | Shifts load to applicants | Sprint strained regional capacity [parilla2022future-f1, draft] |
| Stage-gated demonstrations (INST-031) | Monitor, down-select, enforce cost shares | High | Gates waived; uncertified officers on $100-200m awards [gao2021carbon-f3, doeoig2012department-f2, draft] |
| Public investment bank (INST-043) | Underwrite; decide when to exit | High, in-house | Built private lenders' capacity, then risked crowding them out [geddes2018multiple-f2, geddes2018multiple-f3, qualitative, draft] |
| Bespoke security deal (INST-046) | Negotiate and price commodity risk | Highest, in an agency without a programme | Modelled subsidy about 90 percent of capex, mostly the price floor [deese2026concentrating-f1, deese2026concentrating-f3, modelled, draft] |

### 12.3 Prerequisites versus complementarities

The corpus supports a list of **apparent prerequisites**: elements whose absence coincided with failure in audits. That
is evidence they may be necessary; nothing shows they are sufficient, and audits are selected toward problem programmes.

- Measurable goals and outcome data [gao2025electric-f2, gao2024national-f4; gao2020opportunity-f1, draft].
- Trained technical staff in proportion to award size [doeoig2012department-f2, draft; gao2026department-f2].
- Usable rules before the incentive starts [tigta2024review-f1, eca2024eu-f3, draft].
- Committed multi-year money [eca2024eu-f4, crs2026tech-f1, draft].
- Rules for release, revision or exit [gao2024national-f3; gilbert1996international-f1; both draft].

**Demonstrated institutional complementarities: none.** No study shows two institutional features together
outperforming either alone. The closest is an interaction between official capacity and design choice
[best2023individuals-f3], which says the best design depends on capacity, not that two features complement each
other. "A coordinating office works only with authority over the binding constraint" (INST-030) is an inference.

### 12.4 First-best and second-best institutional options for the United States

*First-best* here means what the evidence points to if statutory, budgetary and political constraints could change;
*second-best* means what is achievable under current authorities. Every option is an inference from mostly
descriptive evidence; none is a demonstrated best. Options U1-U6 absorb section 7's S1-S9 (S3 into U1; S2, S7 into
U4; S1, S4, S6, S9 into U5; S5 into U2 and U5; S8 into 12.3).

**U1. One accountable owner per value chain, with authority across its instruments**
- First-best: a statutory value-chain programme office with a small expert staff, term-hire authority and multi-year
  funding, holding or co-signing every federal instrument for the chain (grants, credit, credit allocation,
  procurement, stockpile) and with a formal route to escalate constraints held elsewhere (grid, permitting, trade).
- Second-best: a designated lead office per chain under an interagency agreement with shared measurable goals cleared
  by OMB and a named escalation route; a joint office for technical assistance where several agencies hold the money.
- Evidence: small expert units and individual officials explain large differences in cost [bandiera2009active-f4,
  best2023individuals-f1, associational]; coordination without authority over the binding constraint did not deliver
  [gao2025electric-f3, gao2025electric-f4]; fragmented authority and unarbitrated rivalry [eca2025eu-f4,
  ccomptes2020filiere-f3, draft]; new offices outran their capacity [doeoig2025regional-f3, gao2026department-f2].
- Preconditions: hiring authority, multi-year money, cross-agency data access, a defined mission customer
  [fuchs2010rethinking-f1].
- Risks: capture by the chain's incumbents (INST-034, INST-041); over-coordination of production, an interpretation
  [negrine2025chips-f4, draft]; a single point of political reversal (OCED lost 85 percent of staff) [gao2026department-f2].
- What would show it failing: the owner cannot move money between instruments; go/no-go and payments stall
  [gao2026department-f3]; staff turnover; goals without targets or dates.

**U2. Budget alignment across delivery forms**
- First-best: a value-chain budget presenting outlays, credit at fair value and tax expenditures together, with volume
  caps or allocation rounds for new manufacturing credits and multi-year mandatory funding for the core.
- Second-best: an OMB-Treasury cross-cut per chain; routine comparison of JCT and CBO re-estimates with enactment
  scores; statutory project-level data for credits; capped allocation (the 48C model) where an agency can run it.
- Evidence: tax expenditures outside review [gao2005government-f2, gao2005government-f3, gao2025energyrelated-f2,
  draft]; cost drift of uncapped credits [tigta2024review-f3, crs2026section-f5, buffie2025iraa-f3, draft]; fair-value
  versus FCRA cost [lucas2016credit-f1, draft; lucas2016credit-f2; both modelled]; authorisation-appropriation gap
  [crs2026tech-f1, draft]; deadline-driven spending removed stage gates [gao2021carbon-f4].
- Preconditions: Treasury data; OMB cooperation (OMB disagreed in 2005 [gao2005government-f3, draft]).
- Risks: caps add discretion and delay [irs2025certifications-f1, draft] and may bind before need is met.
- What would show it failing: re-estimates that multiply the enactment score with no review trigger; credits whose
  supported capacity cannot be identified.

**U3. Structured, recorded and plural public-private information exchange**
- First-best: standing value-chain councils with an independent secretariat and a published record, seats for
  upstream and downstream firms, users, labour and allied counterparts, confidential data-sharing duties (demand,
  capacity, costs), and enough government analytic capacity to test industry claims (the "embedded autonomy" idea,
  untested here).
- Second-best: logged and answered comments in rule-making; published node-level supply-demand gap analysis; user
  industries consulted on trade remedies and fences.
- Evidence: mechanism only (qualitative) [fuchs2010rethinking-f1]; consortium design associations
  [branstetter2002research-f3, branstetter2002research-f4]; failure cases [irwin1996trade-f5, eca2024eu-f1,
  tigta2024review-f2, dalberg2021gavi-f5, draft]; users as corrective [irwin1996trade-f3, draft].
- Preconditions: in-house analysis able to challenge industry estimates; confidentiality rules.
- Risks: capture through information asymmetry; over-coordination; councils that split when interests diverge
  [ergen2026industrial-f3].
- What would show it failing: targets traceable to one interest's paper; no recorded dissent; government unable to
  produce its own estimates.

**U4. Evaluation and adaptation written into the authorising instrument**
- First-best: statute names an evaluator and funds independent evaluation, requires project-level data, selects by
  scored competition with recorded ranks where selection is unavoidable, enforces stage gates with down-selection, sets
  review points with rules for adjusting parameters, and phases support down on a published schedule rather than
  ending it at a cliff.
- Second-best: rely on GAO, IGs and CRS; require administrative data through guidance; evaluate from existing ranked
  competitions; publish milestone completion, as CHIPS reporting allows [gao2025semiconductors-f1].
- Evidence: ranks enable causal evaluation [howell2017financing-f1]; designed-out evaluation [gao2020opportunity-f1,
  gao2015electricity-f1, draft]; independent evaluation finding the failed element [dalberg2021gavi-f3, draft]; waived
  gates [gao2021carbon-f3]; collapse without revision rules [gilbert1996international-f1, draft]; lapse costs
  [kurban2022does-f1, barradale2010impact-f1, draft]; buying pulled forward ahead of credit expiry, then fell 42 percent
  [tavarez2026clean-f3, descriptive, draft].
- Preconditions: data systems; evaluator independence; willingness to act (recommendations often go unimplemented
  [gao2025energyrelated-f2, ccomptes2025filiere-f4, draft]).
- Risks: evaluation drifting to easily measured activity outcomes; reviews used as reversal points (tension with U6).
- What would show it failing: milestones renegotiated without published reasons [gao2026semiconductors-f2, draft];
  programmes for which no counterfactual is possible by design.

**U5. Match delivery form to administrative capacity; concentrate discretion**
- First-best: rule-based delivery where the barrier is broad or administrators are weak; discretion reserved for a few
  expert units that record decisions; bespoke security deals replaced by authorised, rule-set programmes, for example
  market-wide price insurance with competitive strike prices, caps and termination standards (a proposal, untested)
  [deese2026concentrating-f5, theory, draft].
- Second-best: published caps and terms for negotiated deals; scored competition; elective pay so rule-based credits
  reach firms without tax liability (IRS built the system in about two years [tigta2024inflation-f1, draft]).
- Evidence: [best2023individuals-f3]; discretion did not screen additionality [criscuolo2019causal-f2, draft;
  lazzarini2015state-f2]; deal cost dispersion [slattery2020evaluating-f4]; bespoke deal cost [deese2026concentrating-f3,
  modelled, draft]; marginal capture [duchin2012politics-f1, draft].
- Risks: rule-based support becomes windfall where firms would have produced anyway [crs2026section-f3, theory, draft]
  and uncapped cost (INST-028).
- What would show it failing: rule-based programmes with no better cost per unit than negotiated ones; expert units
  overwhelmed by deal volume.

**U6. Durability by design**
- First-best: bipartisan authorisation with multi-year mandatory funding; support delivered as allocated awards or
  contracts with a built-in taper; a coalition spanning the value chain, users and regions.
- Second-best: allocate and contract early; announce phase-downs in advance; favour forms practitioners rate durable
  (state standards ranked first in one survey [barradale2010impact-f4, draft]); do not count on local investment to
  buy protection [muller2025big-f1, muller2025big-f3, morton2026electoral-f4, draft].
- Evidence: INST-037 (descriptive, one episode), INST-035 (qualitative), INST-036.
- Risks: contracts lock in failing projects (tension with U4); allocated support can also be cancelled
  [crs2026tech-f2, gao2025electric-f5].
- What would show it failing: a later reversal that falls on allocated or contracted support as heavily as on
  open-ended credits.

**Tensions between options (not resolved):** U4 review points versus U6 lock-in; U1 concentration versus capture and
single-point reversal; U5 rule-based uncapped delivery versus U2 caps.

### 12.5 Where this changes, reinforces or leaves open NEIS methodology

Reinforces (in kind, not a test): the IPS Delivery & discipline sub-scores (owner and capacity, coherence,
conditionality, monitoring, durability and taper) each match a documented failure mode. AIB's supply-chain-node gap
analysis supplies the node-level basis whose absence the Court of Auditors criticised in EU hydrogen targets
[eca2024eu-f1, draft]; node-level gaps of the kind AIB reports appear in the corpus for US solar and batteries
[allan2026us-f2, draft]. This is consistent with AIB's approach; it does not validate AIB's numbers.

Would change, if a researcher confirms (proposals, not applied to any scoring):

1. **IPS owner half-point.** Require authority across the chain's instruments and measurable goals, not only a named
   office: NEVI's Joint Office and OCED were named owners and later failed audits on goals and capacity
   [gao2025electric-f2, gao2026department-f2].
2. **IPS durability and taper.** Score a scheduled phase-down separately from a cliff sunset; lapses and expiries
   carry costs [barradale2010impact-f1, kurban2022does-f1, tavarez2026clean-f3], so treating them alike is not supported.
3. **IPS monitoring.** Score evaluability (named evaluator, project data, recorded selection), not only stated
   metrics; OZ and the PTC/ITC would score zero on this [gao2020opportunity-f1, gao2015electricity-f1].
4. **Country memos.** Treat durability as a separate risk from capacity and capture; present the 2025 pattern as one
   episode, not a rule.
5. **Strategic Sectoral Compacts.** Corpus evidence on standing joint arrangements says they need adjustment rules
   [gilbert1996international-f1], committed budgets [eca2024eu-f4], and attention to capacity asymmetry among members
   [schmitz2025costs-f2, draft]; informal allied channels limited chip-subsidy disputes [bown2024semiconductors-f5]. All
   qualitative or descriptive, mostly draft.

Portfolio Allocation Model: no institutional parameter is proposed for calibration. Figures a named researcher might
consider only as stress-test ranges, not parameters: DOE disbursement of about 7-8 percent of IIJA and IRA authority
by September 2025 [gao2026funding-f1, draft]; 48C certification of 13 projects 18 months after allocation
[irs2025certifications-f1, draft]. Both are descriptive, period-specific and confounded by the 2025 reversal.

Open: no study varies institutional design inside an industrial-policy programme; capacity, capture and reversal are
confounded in the 2025 cases; councils, roadmaps and embedded autonomy are untested (not shown ineffective); no
evidence on whether scheduled sunset reviews discipline programmes.

### 12.6 Researcher verification queue for this module (ranked by weight in 12.4-12.5)

| Rank | Finding | Why it matters | Location | What to check |
|---|---|---|---|---|
| 1 | best2023individuals-f3 | Only causal capacity x design evidence; basis for C12 moderate and U5 | Table 6 cols 1, 2, 7, p. 57; Section V.B, pp. 30-31 | Heterogeneity is by individual bureaucrat, not organisation; whether "worse" for effective buyers is significant; estimated-regressor caveat |
| 2 | buffie2025iraa-f4, irs2025certifications-f2 | Basis for the durability pattern (U6) | Buffie p. 2, Table 1; IRS notice Section 1, p. 2 | 48C left in place apart from the reallocation bar; nuclear and 45Q treatment |
| 3 | barradale2010impact-f1 | Lapse costs (U4, U6, IPS taper proposal) | Fig. 1 and Section 2, pp. 7699-7700 | Lapse years and the fall in additions; retroactive cover |
| 4 | kurban2022does-f1 | Causal lapse cost (source_checked) | Table 4, p. 22; Section 4.1 | That the 55-cent figure is a support multiplier, not an uncertainty effect |
| 5 | irwin1996trade-f5 | Capture through information (U3) | Section 1, pp. 1-2; Section 7, p. 68; Section 8, p. 70 | That "effective veto" and "no independent view" are the author's words |
| 6 | eca2024eu-f1 | Roadmap failure mode (U3, 12.5) | Executive summary para V, p. 5; paras 27-28, pp. 23-24 | That the 40 GW target is attributed to an industry paper |
| 7 | gao2026funding-f1 | Budget alignment; stress-test range | Highlights; 'DOE IIJA and IRA Funding Status' | Base of the percentages (authority versus obligations) |
| 8 | irwin1996high-f1 | Consortium interpretation (U3) | Table 3, p. 334; p. 335 | The 1.0-1.8 point range; the authors' sharing reading |
| 9 | muller2025big-f1, morton2026electoral-f1 | Electoral durability (U6) | Muller Table 1, p. 11; Morton Table 1, p. 4 | Outcomes differ (Democratic share versus incumbent swing); instrument validity |
| 10 | gao2005government-f2 | Tax expenditures outside review (U2) | Highlights; pp. 70-71 | PART counts (607 programmes; 2 tax expenditures) |

## Study key (author-year for the finding ids cited)

Finding ids take the form `<study_id>-f<n>`. Studies cited in this review:

| study_id | Author-year | Primary design | Full text |
|---|---|---|---|
| aldy2023investment | Aldy, Gerarden and Sweeney (2023) | Regression discontinuity | Working paper read |
| bandiera2009active | Bandiera, Prat and Valletti (2009) | Natural experiment + structural | Open access |
| barwick2025industrial | Barwick, Kalouptsidi and Zahur (2025) | Structural model | Working paper read |
| choi2025longterm | Choi and Levchenko (2025) | Natural experiment | Abstract only |
| criscuolo2019causal | Criscuolo, Martin, Overman and Van Reenen (2019) | Instrumental variables | Open access |
| eca2022eu | European Court of Auditors (2022) | Audit | Open access |
| fajgelbaum2020return | Fajgelbaum, Goldberg, Kennedy and Khandelwal (2020) | Instrumental variables | Working paper read |
| fuchs2010rethinking | Fuchs (2010) | Institutional case study | Working paper read |
| gao2015doe | US GAO (2015) | Audit | Open access |
| gao2024national | US GAO (2024) | Audit | Open access |
| garciamacia2025industrial | Garcia-Macia and Sollaci (2025) | Calibrated model | Working paper read |
| goldstein2018simultaneous | Goldstein and Narayanamurti (2018) | Observational regression | Working paper read |
| greenstone2010identifying | Greenstone, Hornbeck and Moretti (2010) | Difference-in-differences | Open access |
| grubler2010costs | Grubler (2010) | Historical comparative | Working paper read |
| hausmann2003economic | Hausmann and Rodrik (2003) | Theory | Working paper read |
| howell2017financing | Howell (2017) | Regression discontinuity | Working paper read |
| juhasz2018temporary | Juhasz (2018) | Natural experiment | Open access |
| juhasz2024new | Juhasz, Lane and Rodrik (2024) | Literature review | Open access |
| juhasz2024political | Juhasz and Lane (2024) | Literature review | Abstract only |
| kline2014local | Kline and Moretti (2014) | Difference-in-differences | Open access |
| lane2025manufacturing | Lane (2025) | Difference-in-differences | Working paper read |
| lazzarini2015state | Lazzarini, Musacchio, Bandeira-de-Mello and Marcon (2015) | Observational regression | Working paper read |
| lerner1999government | Lerner (1999) | Observational regression | Paywalled; abstract-level findings |
| liu2019industrial | Liu (2019) | Structural model | Open access |
| lovering2016historical | Lovering, Yip and Nordhaus (2016) | Descriptive statistics | Abstract only |
| pack2006case | Pack and Saggi (2006) | Literature review | Open access |
| probst2020shortterm | Probst, Anatolitis, Kontoleon and Diaz Anadon (2020) | Natural experiment | Open access |
| slattery2020evaluating | Slattery and Zidar (2020) | Literature review with DiD | Open access |
| wallsten2000effects | Wallsten (2000) | Structural model | Abstract only |
| zwick2017tax | Zwick and Mahon (2017) | Difference-in-differences | Open access |
| allan2026us | Allan et al. (2026) | Descriptive statistics | Open access |
| allcott2024effects | Allcott et al. (2024) | Structural model | Working paper read |
| barradale2010impact | Barradale (2010) | Qualitative | Licensed copy read |
| beason1996growth | Beason and Weinstein (1996) | Observational regression | Abstract only |
| berthelemy2015nuclear | Berthelemy and Escobar Rangel (2015) | Observational regression | Working paper read |
| best2023individuals | Best et al. (2023) | Difference in differences | Working paper read |
| bown2024semiconductors | Bown and Wang (2024) | Literature review | Open access |
| branstetter2002research | Branstetter and Sakakibara (2002) | Observational regression | Open access |
| buffie2025iraa | Buffie (2025) | Descriptive statistics | Open access |
| buffie2025irab | Buffie (2025) | Descriptive statistics | Open access |
| ccomptes2020filiere | Cour des comptes (2020) | Government audit evaluation | Open access |
| ccomptes2025filiere | Cour des comptes (2025) | Government audit evaluation | Open access |
| crs2026section | Congressional Research Service (Buffie) (2026) | Descriptive statistics | Open access |
| crs2026tech | Congressional Research Service (2026) | Descriptive statistics | Open access |
| dalberg2021gavi | Dalberg (2021) | Government audit evaluation | Open access |
| deese2026concentrating | Deese et al. (2026) | Project finance model | Open access |
| docoig2025commerce | U.S. Department of Commerce Office of Inspector General (2025) | Government audit evaluation | Open access |
| doeoig2012department | U.S. Department of Energy Office of Inspector General (2012) | Government audit evaluation | Open access |
| doeoig2013department | U.S. Department of Energy Office of Inspector General (2013) | Government audit evaluation | Open access |
| doeoig2025grid | U.S. Department of Energy Office of Inspector General (2025) | Government audit evaluation | Open access |
| doeoig2025regional | U.S. Department of Energy Office of Inspector General (2025) | Government audit evaluation | Open access |
| duchin2012politics | Duchin and Sosyura (2012) | Observational regression | Working paper read |
| eca2024eu | European Court of Auditors (2024) | Government audit evaluation | Open access |
| eca2025eu | European Court of Auditors (2025) | Government audit evaluation | Open access |
| ergen2026industrial | Ergen (2026) | Institutional case study | Open access |
| gao2005government | U.S. Government Accountability Office (2005) | Government audit evaluation | Open access |
| gao2015electricity | U.S. Government Accountability Office (2015) | Government audit evaluation | Open access |
| gao2020opportunity | U.S. Government Accountability Office (2020) | Government audit evaluation | Open access |
| gao2021carbon | U.S. Government Accountability Office (2021) | Government audit evaluation | Open access |
| gao2024clean | U.S. Government Accountability Office (2024) | Government audit evaluation | Abstract only |
| gao2025broadband | U.S. Government Accountability Office (2025) | Government audit evaluation | Open access |
| gao2025defense | U.S. Government Accountability Office (2025) | Government audit evaluation | Open access |
| gao2025doe | U.S. Government Accountability Office (2025) | Government audit evaluation | Open access |
| gao2025electric | U.S. Government Accountability Office (2025) | Government audit evaluation | Open access |
| gao2025energyrelated | U.S. Government Accountability Office (2025) | Government audit evaluation | Open access |
| gao2025semiconductors | U.S. Government Accountability Office (2025) | Government audit evaluation | Open access |
| gao2026department | U.S. Government Accountability Office (2026) | Government audit evaluation | Open access |
| gao2026funding | U.S. Government Accountability Office (2026) | Government audit evaluation | Open access |
| gao2026semiconductors | U.S. Government Accountability Office (2026) | Government audit evaluation | Open access |
| geddes2018multiple | Geddes et al. (2018) | Institutional case study | Open access |
| gilbert1996international | Gilbert (1996) | Historical comparative | Licensed copy read |
| irs2025certifications | Internal Revenue Service (2025) | Descriptive statistics | Open access |
| irwin1996high | Irwin and Klenow (1996) | Difference in differences | Licensed copy read |
| irwin1996trade | Irwin (1996) | Institutional case study | Working paper read |
| kim2021plantlevel | Kim et al. (2021) | Difference in differences | Working paper read |
| kurban2022does | Kurban (2022) | Synthetic control | Working paper read |
| lucas2016credit | Lucas (2016) | Calibrated model | Open access |
| martin2011public | Martin et al. (2011) | Difference in differences | Working paper read |
| morton2026electoral | Morton et al. (2026) | Instrumental variables | Open access |
| muller2025big | Muller (2025) | Difference in differences | Working paper read |
| nao2017hinkley | National Audit Office (2017) | Government audit evaluation | Open access |
| negrine2025chips | Negrine et al. (2025) | Institutional case study | Working paper read |
| nemet2018valley | Nemet et al. (2018) | Descriptive statistics | Working paper read |
| parilla2022future | Parilla et al. (2022) | Descriptive statistics | Open access |
| schmitz2025costs | Schmitz et al. (2025) | Institutional case study | Open access |
| tavarez2026clean | Tavarez et al. (2026) | Descriptive statistics | Open access |
| tigta2024inflation | Treasury Inspector General for Tax Administration (2024) | Government audit evaluation | Open access |
| tigta2024review | Treasury Inspector General for Tax Administration (2024) | Government audit evaluation | Open access |
