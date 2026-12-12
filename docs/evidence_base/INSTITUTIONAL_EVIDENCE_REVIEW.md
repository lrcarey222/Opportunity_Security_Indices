# Institutional evidence review (brief section 20, Pillar III)

**Status: AI-provisional; not researcher-verified.** Drafted 2026-12-10 against Evidence Base v0.1.0 (2026-12-09).
Nothing here has been checked by a NEIS researcher. The corpus is a purposive seed corpus of 57 studies, not a
systematic review, so absence of evidence below often means "not yet searched", not "does not exist".

Records: `data/evidence_base/curated/institutional_cases.yml` (INST-001 to INST-015).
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
