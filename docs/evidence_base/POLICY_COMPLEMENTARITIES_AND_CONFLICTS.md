# Policy complementarities and conflicts (brief section 15)

**Status: AI-provisional; not researcher-verified.** NEIS Industrial Policy Evidence Base v0.1.0, written
2026-12-10. Data: `data/evidence_base/curated/policy_interactions.yml` (25 records, INT-001 to INT-025), compiled
to `outputs/evidence_base/tables/policy_interactions.csv` and the interaction matrix in the explorer bundle.

The corpus is a purposive seed corpus of 57 studies, not a systematic review. No finding has been checked by a
researcher. Findings marked *draft* were extracted but not source-checked by the independent AI pass; findings marked
*abstract only* come from studies where only the abstract was read. Both are weaker than source-checked findings
and are flagged wherever they carry weight.

## 1. What this module does and does not claim

An interaction record says how two interventions affect each other's outcomes. The test is strict:

- **empirically_established** means a corpus finding directly estimates the joint or incremental effect from
  observed variation, for example the cost of adding a local-content rule to an auction compared with the same
  auction without it.
- **plausible_mechanism_with_evidence** covers structural-model counterfactuals that simulate combinations never
  observed, and cases where each half of the mechanism is evidenced but the pair is not estimated together.
- **theoretical_hypothesis** means a model result, or an inference from separate associations, with no joint test.
- **unverified_assumption** means the instruments were implemented together and someone presumes they complement
  each other. Nobody has tested it.

Two instruments being used at the same time is never read as complementarity (INT-015, INT-016 are the explicit
cases). The interaction formula outcome(A,B) - outcome(A) - outcome(B) + outcome(none) is reported only where a
study supplies the four terms; no record in the corpus does, so it is never computed. No universal ranking of
instruments is implied by any record.

## 2. Interaction matrix

Basis abbreviations: EE empirically_established, PM plausible_mechanism_with_evidence, TH theoretical_hypothesis,
UA unverified_assumption. "Weak" flags abstract-only or draft findings that the record leans on.

| ID | Intervention A | Intervention B (+ others) | Type | Basis | Main outcome | Design of key evidence | Weak |
|---|---|---|---|---|---|---|---|
| INT-001 | tariff (on inputs) | tariff (output protection) | negative_interaction | EE | Mfg employment (activity) | Causal quasi-experimental | |
| INT-002 | tariff (on inputs) | output_subsidy (+ sectoral package) | negative_interaction | PM | Downstream productivity, output | Causal, not jointly estimated | draft |
| INT-003 | output_subsidy | capital_grant (+ entry subsidies) | overlapping_support | PM | Revenue and profit per subsidy | Structural | |
| INT-004 | consumer_subsidy | local_content_requirement | dynamic_interaction | PM | National and global welfare | Structural | draft |
| INT-005 | antidumping_cvd | investment_tax_credit (+ safeguard, tariff) | negative_interaction | PM | Solar deployment | Structural | |
| INT-006 | local_content_requirement | competitive_auction | negative_interaction | EE | Bid price, public cost | Causal quasi-experimental | draft |
| INT-007 | production_tax_credit | capital_grant | substitution | EE | Output per MW, cost per MWh | Causal RD | abstract |
| INT-008 | accelerated_depreciation | capital_grant | substitution | TH | Investment of tax-loss firms | Causal null, substitution untested | draft |
| INT-009 | carbon_pricing | applied_rd_grant | positive_complementarity | TH | Innovation direction, welfare | Theory vs associational | |
| INT-010 | output_subsidy | tariff (+ ITC, concessional loan) | negative_interaction | TH | Firm TFP (productivity) | Associational | |
| INT-011 | operating_cost_subsidy | tariff | positive_complementarity | PM | Welfare (% GDP) | Structural, benevolent planner | |
| INT-012 | loan_guarantee | long_term_offtake | necessary_prerequisite | PM | Loan default | Descriptive | draft |
| INT-013 | consumer_subsidy | charging_infrastructure | positive_complementarity | PM | EV adoption | Structural | abstract |
| INT-014 | consumer_subsidy | mandate (+ performance standard) | substitution | TH | EV adoption per dollar | Authors' suggestion | draft |
| INT-015 | place_based_incentive | regional_development_program | positive_complementarity | UA | Zone jobs, wages | Bundle causal, components unidentified | |
| INT-016 | strategic_stockpile | supplier_diversification_support | positive_complementarity | UA | Shortfall coverage | Audit | draft |
| INT-017 | supplier_diversification_support | capital_grant (reshoring) | substitution | TH | Welfare under disruption risk | Theory | draft |
| INT-018 | export_control | supplier_diversification_support | dynamic_interaction | PM | Target's disruption exposure | Qualitative case, structural | abstract, draft |
| INT-019 | electricity_infrastructure | regional_development_program (+ transport) | shared_enabling_investment | PM | Mfg employment, productivity | Causal + structural | |
| INT-020 | industrial_park_sez | industrial_park_sez | negative_interaction | PM | FDI, firm location | Quasi-experimental | abstract, draft |
| INT-021 | mutual_recognition_standards | rules_of_origin | negative_interaction | PM | Trade with non-members | Associational | |
| INT-022 | rules_of_origin | reciprocal_market_access | positive_complementarity | PM | Regional input sourcing only | Causal quasi-experimental | draft |
| INT-023 | plurilateral_industrial_agreement | trade_liberalization (+ coordinated restrictions) | negative_interaction | TH | Multilateral efficiency, diversion | Theory + associational | draft |
| INT-024 | concessional_loan | conditional_operating_support (+ output subsidy) | positive_complementarity | TH | Productivity, exit | Theory, stylised history | draft |
| INT-025 | applied_rd_grant | public_venture_capital | positive_complementarity | UA | Firm growth, follow-on VC | RD (private VC only) | abstract |

Counts: 3 EE, 12 PM, 7 TH, 3 UA. By type: 8 negative interactions, 8 positive complementarities, 4
substitutions, 2 dynamic interactions, 1 overlapping support, 1 necessary prerequisite, 1 shared enabling
investment.

## 3. What the evidence establishes

All three empirically established interactions are conflicts or substitutions. **No positive complementarity
between two policies is empirically established in the corpus.**

1. **Input tariffs undo output protection (INT-001).** In 2018-2019, US industries exposed to tariffs on their
   inputs lost about 1.1 percent relative employment and those exposed to retaliation about 0.7 percent, against
   about +0.3 percent (significant only at 10 percent) for those gaining protection. None of the channels moved
   industrial production, and input-exposed producer prices rose about 4.1 percent [flaaen2026disentangling-f1,
   flaaen2026disentangling-f2, flaaen2026disentangling-f3, flaaen2026disentangling-f4, flaaen2026disentangling-f5]
   (Flaaen and Pierce 2026). Retaliation cut targeted US exports and the aggregate real-income change was a small
   loss whose interval includes zero [fajgelbaum2020return-f2, fajgelbaum2020return-f5] (Fajgelbaum et al. 2020).
   These are short-run, relative activity outcomes. They are not a welfare verdict on protection in general.
2. **A local-content rule raises the cost of auction-procured deployment (INT-006).** Indian solar bids with a
   local-content requirement were about 5-6 percent higher per kWh than parallel open-auction bids with the same
   eligible bidders [probst2020shortterm-f1], implying about 69-88 m USD public cost per GW [probst2020shortterm-f2]
   (Probst et al. 2020). The capability case for the rule is not shown: the cost gap did not narrow and exports
   did not rise [probst2020shortterm-f5], and imports grew faster than domestic output [probst2020shortterm-f6,
   draft]. Rising domestic output cannot be attributed to the rule [probst2020shortterm-f4, draft].
3. **Upfront grants and production credits are substitutes, but not equivalents (INT-007).** Wind farms taking the
   1603 grant produced about 10 percent less electricity than comparable production-credit claimants
   [aldy2023investment-f1, aldy2023investment-f2] (Aldy, Gerarden and Sweeney 2023). The published abstract's claim
   that output subsidies are more cost-effective over a large range of targets [aldy2023investment-f6] is
   abstract-only.

## 4. Supported mechanisms (plausible, with evidence)

- **Stacking can lower returns (INT-003).** In China's shipbuilding push, production subsidies alone returned
  about 153 percent revenue per subsidy unit and entry subsidies alone 66 percent; the adopted mix, mostly entry
  subsidies, returned about 72 percent revenue and 18 percent net profit, and combining instruments lowered the
  return because distortions are convex [barwick2025industrial-f4, barwick2025industrial-f3] (Barwick, Kalouptsidi
  and Zahur 2025). This is a structural counterfactual, not observed variation. It is the corpus's clearest
  evidence against assuming that packages beat single instruments (claim C07).
- **Local content captures subsidy-driven learning, at others' expense (INT-004).** China's battery whitelist,
  with subsidies held fixed, raised Chinese welfare by about 3.65 bn USD and lowered global welfare by about 2.23
  bn USD; applied five years later, it would have cost China about 1.65 bn USD [barwick2025drive-f5,
  barwick2025drive-f6] (Barwick, Kwon, Li and Zahur 2025). The often-quoted result that subsidies and learning
  together raised EV sales 60 percent more than the sum of their parts [barwick2025drive-f3] is an interaction
  between a policy and a market process (learning-by-doing), **not between two policies**, and should not be cited
  as evidence for policy packages.
- **Trade remedies work against deployment support (INT-005).** US solar duties cut residential demand by about
  17-18 percent and passed through to installed prices at more than one-for-one, while US manufacturers gained
  little [wang2026incidence-f1, wang2026incidence-f4, wang2026incidence-f2] (Wang and Houde 2026). The federal ITC
  is in the background of the model; the conflict is an implication, not a joint estimate.
- **Input protection versus downstream support (INT-002).** Input-tariff cuts raised importing plants' TFP
  [amiti2007trade-f1] (Amiti and Konings 2007); input tariffs raised producer prices [flaaen2026disentangling-f5].
  Whether upstream support helps or hurts downstream users depends on whether it lowers or raises input prices:
  Korea's HCI support lowered downstream prices and raised downstream output [lane2025manufacturing-f5] (Lane
  2025), while steel policies are reported to worsen downstream export performance [juhasz2024new-f6, draft, second
  hand from a study outside the corpus] (Juhasz, Lane and Rodrik 2024).
- **Offtake and public credit (INT-012).** No DOE loan with a long-term offtake defaulted; every default lacked
  one [gao2015doe-f3, draft] (GAO 2015). Five defaults, confounded by technology type: very weak.
- **Charging infrastructure and purchase subsidies (INT-013)** are linked by two-sided network effects, and a
  station subsidy may have had more than twice the leverage per dollar at launch [li2017market-f1,
  li2017market-f3] (Li et al. 2017). Abstract only.
- **Shared enabling infrastructure (INT-019).** TVA power and transport investment raised national manufacturing
  productivity by about 0.3 percent through the direct infrastructure channel [kline2014local-f5] and manufacturing
  employment kept growing after transfers ended [kline2014local-f1], while agricultural gains reversed
  [kline2014local-f2] (Kline and Moretti 2014). The programme is estimated as a whole.
- **Trade-agreement design.** Restrictive rules of origin turn a trade-creating mutual-recognition agreement into a
  diverting one for outsiders [chen2008regionalism-f3, chen2008regionalism-f4] (Chen and Mattoo 2008,
  associational). NAFTA origin rules diverted input sourcing only where the preference margin made compliance
  worth it [conconi2018final-f1, conconi2018final-f2, conconi2018final-f3 draft] (Conconi et al. 2018); this is
  favourable only for a regional-sourcing objective and says nothing about cost or welfare.
- **Restrictions trigger adjustment (INT-018).** Japan avoided most of the cost of China's 2010 rare-earth embargo
  [gholz2021market-f1, abstract only] (Gholz and Hughes 2021), although short-run substitution is near zero
  [boehm2019input-f2, draft] (Boehm, Flaaen and Pandalai-Nayar 2019).
- **Zones compete with each other (INT-020)** [wang2013economic-f6 draft, wang2013economic-f4 abstract only]
  (Wang 2013).

## 5. Hypothesised only

| Record | Hypothesis | Why it is not more than a hypothesis |
|---|---|---|
| INT-009 | Carbon price plus clean R&D subsidy beats either alone | Model result [acemoglu2012environment-f1, acemoglu2012environment-f3] (Acemoglu et al. 2012); the only empirical test finds no association between public R&D and clean patents [aghion2016carbon-f3] (Aghion et al. 2016), possibly measurement error |
| INT-010 | Tariffs remove the competitive discipline that makes subsidies raise TFP | Two separate associations [aghion2015industrial-f1, aghion2015industrial-f3] (Aghion et al. 2015); tariff result not robust to TFP method |
| INT-008 | Refundable or cash support reaches tax-loss firms that depreciation cannot | Null for tax-loss firms [zwick2017tax-f3, draft] (Zwick and Mahon 2017); substitute untested |
| INT-014 | Mandates or feebates substitute for consumer subsidies | Authors' suggestion [muehlegger2022subsidizing-f3, draft] (Muehlegger and Rapson 2022) |
| INT-017 | Diversification subsidies dominate reshoring subsidies | Theory, parameter-dependent [grossman2023supply-f1 draft, grossman2023supply-f3] (Grossman, Helpman and Lhuillier 2023) |
| INT-023 | Discriminatory clubs conflict with an efficient multilateral system | Theory [bagwell1999economic-f3, bagwell1999economic-f4, both draft] (Bagwell and Staiger 1999), one associational implication [chen2008regionalism-f2]; ignores security motives |
| INT-024 | Promotion needs discipline (credit plus withdrawal) | Theory and stylised history [hausmann2003economic-f1, hausmann2003economic-f3] (Hausmann and Rodrik 2003); [juhasz2024new-f2] |
| INT-015, INT-016, INT-025 | Wage credits plus block grants; stockpiles plus supplier qualification; R&D grants plus public VC | Implemented together or complemented by private markets; no test of the pair [busso2013assessing-f1, busso2013assessing-f4] (Busso, Gregory and Kline 2013); [gao2024national-f1, gao2024national-f2 draft] (GAO 2024); [lerner1999government-f2 abstract only, howell2017financing-f1] (Lerner 1999; Howell 2017) |

## 6. Contradictions (not smoothed over)

- **Tariffs as complement or conflict.** In a benevolent-planner model, industrial policy used without trade
  policy can lose welfare, so the two are complements [bartelme2025textbook-f5] (Bartelme et al. 2025). Observed
  2018 tariffs, which fell on inputs and met retaliation, show the opposite on activity outcomes (INT-001). The
  model's tariffs are unilateral, optimal and unretaliated [bartelme2025textbook-f2]; the observed tariffs were
  none of these. The two results test different things and do not cancel.
- **Upstream support and downstream users.** Lane finds downstream gains from Korean upstream targeting
  [lane2025manufacturing-f5]; Juhasz-Lane-Rodrik report a steel result going the other way [juhasz2024new-f6,
  draft, second hand]. On suppliers to targeted firms, Lane finds no backward-linkage effect
  [lane2025manufacturing-f6] while Choi and Levchenko report upstream firm gains [choi2025longterm-f2, abstract
  only], and Pack and Saggi report few linkages [pack2006case-f2]. Unresolved.
- **Grants and private finance.** A DOE Phase 1 award crowded in VC with no average crowding out
  [howell2017financing-f1]; an SBIR study reports dollar-for-dollar crowding out of firm R&D [wallsten2000effects-f1,
  abstract only] (Wallsten 2000). Different outcomes (VC versus own R&D) and different eras; not reconciled.
- **Packages.** Claim C07 (packages outperform isolated interventions) has no empirically established support in
  this module. Its strongest structural test points the other way for stacked subsidies [barwick2025industrial-f4];
  its most-cited favourable number is not a policy-policy interaction [barwick2025drive-f3].

## 7. Design implications (conditional, not rankings)

These follow from the records above and hold only under the stated conditions.

1. Before adding protection for an upstream product, check who buys it. If supported downstream industries
   import or buy the input, protection works against that support (INT-001, INT-002). The evidence is strongest
   for short-run employment in US manufacturing.
2. Do not assume that adding instruments to a package raises returns. Where costs are convex and firms
   heterogeneous, stacked subsidies lowered the return per unit of subsidy in one structural model of one industry
   (INT-003; revenue and profit, not welfare). Test each addition against
   the barrier it is meant to address.
3. Local-content and whitelist rules have a measurable cost (INT-006) and pay domestically only under narrow
   timing and learning conditions; their global effect was negative in the one structural estimate (INT-004).
4. Choose between investment and output support with the outcome in mind: upfront grants weakened the output
   incentive (INT-007). Non-refundable tax incentives may miss tax-loss firms (INT-008, hypothesis).
5. Complementarity claims for bundled programmes (Empowerment Zones, stockpile plus qualification, grants plus VC)
   need designs that identify the components. Until then they are assumptions.

## 8. Evidence gaps

- No corpus study identifies a positive complementarity between two policies from observed variation.
- No evidence on stacking federal and state incentives, or on tax credits combined with loan programmes.
- No evidence on transmission or grid investment combined with deployment support (see the sequencing review).
- No evidence on export controls combined with domestic capacity support, or on allied coordination of
  restrictions (only theory, INT-023).
- No evidence on workforce or supplier-development programmes combined with capital support.

Leads (outside corpus, not extracted), from `discovery/citation_leads.csv`: Handley, Kamal and Monarch (2020) on
import tariffs and export growth through supply chains; Amiti, Redding and Weinstein (2019) on 2018 tariff
pass-through; David, Hall and Toole (2000) on whether public R&D complements or substitutes for private R&D; the
2012 Allison review of the DOE loan portfolio; Johnson (2015) on India's solar local-content rule. These are leads
to extract, not evidence.

## 9. Use in the IPS layer

Records of type necessary_prerequisite and positive_complementarity feed `complements_present` /
`complements_missing`; negative_interaction records feed `documented_conflicts`
(`EVIDENCE_BASE_ARCHITECTURE.md` section 8). Records with basis theoretical_hypothesis or unverified_assumption
should be shown as hypotheses, never as evidence that a combination works. Nothing here changes an IPS score.

## 10. Update after waves 2-3 (2026-12-10)

Fifteen interactions added (INT-026 to INT-040) and INT-001 extended with two new findings; AI-provisional, from the
wave 2-3 curation notes. What changed:

- **First causal evidence of a negative interaction inside a real package.** The IRA 45W lease credit undid the 30D
  content rules: lease shares of ineligible EVs jumped about 40-45 points and the loophole returned well under a dollar
  per public dollar (INT-026) [allcott2024effects-f1, allcott2024effects-f5]. Administrative guidance, not the
  statute, created the parallel channel.
- **Overlapping support.** Federal credits on top of a binding RPS show no added deployment (INT-027, associational)
  [bistline2025inframarginal-f3]; a FiT under a binding ETS cap adds no EU-wide abatement (INT-028, theory, draft)
  [frondel2010economic-f3]; French cluster grants stacked with the R&D tax credit could not be separated and added no
  private leverage (INT-039, draft) [bellego2014impact-f6, bellego2014impact-f2].
- **Necessary prerequisites, documented qualitatively or associationally.** Carbon price for CCS and synfuel
  demonstrations (INT-030) [gao2021carbon-f5, nemet2018valley-f2]; 45V for hydrogen hubs, later terminated (INT-031)
  [doeoig2025regional-f4, jct2025estimated-f3]; a large, stable market for localisation rules (INT-032)
  [lewis2007fostering-f4]; skilled labour for CHIPS fabs (INT-035) [crs2026semiconductor-f2]; transmission headroom
  and grid equipment for generation credits (INT-036) [johnston2026grid-f2, johnston2026grid-f4, rand2026queued-f2].
  These show isolated instruments failing without a complement; none measures a package gain.
- **Cross-jurisdiction and cross-instrument conflicts.** Local tax-break competition is a transfer (INT-038,
  abstract-only) [mast2020race-f1, mast2020race-f2]; export controls may undercut subsidised suppliers' demand
  (INT-034, untested hypothesis built on causal components) [crosignani2026securing-f2]; socialised grid costs under a
  uniform FiT removed locational signals (INT-029, draft) [hitaj2019impact-f3]; an export ban needs downstream
  competition (INT-037, authors' proposal) [kee2025nickel-f2].
- **Positive complementarities remain weak.** Public VC as a minority co-investor (INT-033, associational, sign flips
  with the public share) [brander2015effects-f1, brander2015effects-f2]; AMC plus purchase co-financing (INT-040,
  evaluator judgement) [bcg2015advance-f4].
- **Not recorded (too weak or not an interaction):** entrant versus incumbent subsidy substitution at Arizona fabs
  [wu2026where-f1]; consumer-credit expiry and battery capex (descriptive, confounded) [tavarez2026clean-f2,
  tavarez2026clean-f3]; capital-goods supply absorbing incentives [cakirmelek2026investment-f4]; supplier development
  and trade agreements [arraiz2013supplier-f1].
- **Contradiction added.** Wind makers emerged from large, stable home markets [lewis2007fostering-f1] while the
  largest PV market lost its makers [ergen2026industrial-f2]; moderators untested.

The P-interaction_effects parameter stays a data gap: negative interactions are better evidenced than positive ones,
and none is a transferable coefficient.
