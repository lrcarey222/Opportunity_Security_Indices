# Policy sequencing review (brief section 16)

**Status: AI-provisional; not researcher-verified.** NEIS Industrial Policy Evidence Base v0.1.0, written
2026-12-10. Data: `data/evidence_base/curated/sequencing.yml` (14 records, SEQ-001 to SEQ-014), compiled to
`outputs/evidence_base/tables/sequencing_cases.csv`.

**No universal sequence is assumed.** Each record states an ordering, the gateway condition under which it is
claimed to matter, and the kind of evidence behind it. Many records end in "untested". The corpus is a purposive
seed corpus of 57 studies; findings marked *draft* were not source-checked and findings marked *abstract only* come
from studies where only the abstract was read.

Evidence types, strongest first for sequencing questions: direct empirical comparison of two orderings; structural
modelling that simulates alternative timings; historical observation (including quasi-experimental studies of one
ordering); project implementation experience (audits); theoretical reasoning. Only one record (SEQ-006) rests on
a direct comparison of orderings.

## 1. The five IPS sequencing rules, tested as hypotheses

`config/industrial_policy/sequencing_rules.csv` holds five rules drawn from the Jain handbook and the GABRIEL
playbook. They are expert priors. The table records what the corpus says about each.

| IPS rule | Record | Verdict | Best evidence type | Key findings |
|---|---|---|---|---|
| credit_before_demand | SEQ-001 | **Untested as stated.** The only related evidence suggests offtake is a precondition for public credit to perform, the reverse emphasis | Audit (descriptive, draft) | [gao2015doe-f3] |
| demand_before_protection | SEQ-002 | **Partly supported as a necessary condition; ordering untested.** Demand was present where protection paid, but demand alone did not make protection work | Structural; quasi-experimental; descriptive | [barwick2025drive-f5, juhasz2018temporary-f1, probst2020shortterm-f5, probst2020shortterm-f6, wang2026incidence-f1] |
| learning_before_protection | SEQ-003 | **Literal order contradicted; intent supported in one structural model.** Protection paid for the protecting country (not globally) while learning was steep and capturable, not after learning finished | Structural; quasi-experimental counter-case | [barwick2025drive-f5, barwick2025drive-f6, barwick2025industrial-f6, juhasz2018temporary-f1, juhasz2018temporary-f2] |
| network_before_deep_deployment | SEQ-004 | **No corpus evidence.** Rests on reasoning only | Theoretical (analogues only) | [li2017market-f3 abstract only, kline2014local-f1] |
| proof_before_scale | SEQ-005 | **Partly supported, mostly historical and modelled**, with counter-evidence that delay is costly and that scale itself drives learning in some technologies | Historical; modelled decomposition; one direct comparison | [kavlak2018evaluating-f2, grubler2010costs-f2, howell2017financing-f5, acemoglu2012environment-f4, barwick2025drive-f1] |

### Detail

**credit_before_demand (SEQ-001).** In the DOE loan portfolio, no project with a long-term offtake agreement
defaulted, and every default lacked one [gao2015doe-f3, draft] (GAO 2015). That speaks to credit and offtake
needing to be present together, and if anything to offtake before credit. Nothing in the corpus tests whether
offtake programmes without credit enhancement produce unfinanceable contracts. Five defaults, confounded by
technology type.

**demand_before_protection (SEQ-002).** No study compares protection introduced before demand with protection
introduced after it. Where protection paid, demand was there. China's battery whitelist paid domestically
alongside very large consumer subsidies, though it was globally net negative [barwick2025drive-f5] (Barwick, Kwon, Li
and Zahur 2025, structural counterfactual), and
French spinning expanded under blockade protection with market access in place [juhasz2018temporary-f1] (Juhasz
2018, quasi-experimental). But demand was not sufficient: India's local-content rule operated inside auction
demand and left the cost gap and domestic market share unchanged [probst2020shortterm-f5,
probst2020shortterm-f6 draft] (Probst et al. 2020, descriptive). Protection can also shrink the demand it relies
on, as US solar duties did [wang2026incidence-f1] (Wang and Houde 2026).

**learning_before_protection (SEQ-003).** The rule's rationale is that protection should not shelter producers
who are not on a cost curve. Read literally ("learning before protection") it is contradicted. Protection came
first and induced technology adoption in the Napoleonic case, with persistent capacity [juhasz2018temporary-f1,
juhasz2018temporary-f2]. Its intent has structural support from one model. The battery whitelist raised Chinese (not global) welfare while
learning was steep and would have lost money on a flat curve [barwick2025drive-f5, barwick2025drive-f6].
Shipbuilding support in segments with no detectable learning returned about 18 percent of outlays as net profit
[barwick2025industrial-f6, barwick2025industrial-f3] (Barwick, Kalouptsidi and Zahur 2025). Theory warns that
temporary protection rewards imitators as much as pioneers [hausmann2003economic-f2] (Hausmann and Rodrik 2003).
Proposed reformulation, as a hypothesis: *protection is only worth considering while the learning curve is steep
and domestic producers can capture the learning; the gateway is learning potential, not learning completed.*

**network_before_deep_deployment (SEQ-004).** The corpus has no finding on transmission, balancing, curtailment
or investor confidence in power systems. Analogues in other networks do not test the rule: charging stations
appear to have had more leverage per dollar than purchase credits at EV launch [li2017market-f3, abstract only]
(Li et al. 2017), and the TVA programme, which bundled power and transport investment with other spending, was followed by durable
manufacturing growth [kline2014local-f1] (Kline and Moretti 2014, quasi-experimental; infrastructure not isolated). Treat the rule as theory until power-sector evidence is extracted.

**proof_before_scale (SEQ-005).** PV cost decline was dominated by R&D-driven efficiency early and by scale
economies after 2001 [kavlak2018evaluating-f2, kavlak2018evaluating-f3 draft] (Kavlak, McNerney and Trancik 2018,
modelled; policy attribution assumed [kavlak2018evaluating-f4]). French nuclear costs rose about 3.5-fold as the
programme scaled with continuing design changes [grubler2010costs-f2] (Grubler 2010), but reactor-level data across
seven countries show no inherent escalation [lovering2016historical-f1, abstract only] (Lovering, Yip and Nordhaus
2016). A small first R&D award raised later venture capital (an intermediate outcome) and a larger follow-on did
not [howell2017financing-f1, howell2017financing-f5] (Howell 2017). Against the rule: delay has welfare costs in theory
[acemoglu2012environment-f4] (Acemoglu et al. 2012), and scale-driven learning explained about 35 percent of the
2013-2020 battery cost decline [barwick2025drive-f1, draft; structural], suggesting that in batteries demand-led scale drove much of the learning.

## 2. Other sequencing evidence

| Record | Type | Earlier -> later | Basis | What the corpus shows |
|---|---|---|---|---|
| SEQ-006 | commercial | Small Phase 1 R&D award -> large Phase 2 | direct_empirical_comparison | Phase 1 raised VC by 9-10 points; Phase 2 showed no consistent effect [howell2017financing-f1, howell2017financing-f5] (Howell 2017); multiple SBIR awards gave no further gain [lerner1999government-f3, abstract only] (Lerner 1999) |
| SEQ-007 | supply_chain | Stockpile bridge and supplier qualification -> exposure to restriction | structural_modelling | Short-run substitution near zero [boehm2019input-f2, draft] (Boehm, Flaaen and Pandalai-Nayar 2019); long-run adjustment blunted the 2010 embargo [gholz2021market-f1, abstract only] (Gholz and Hughes 2021); no working US release criteria [gao2024national-f3, draft] (GAO 2024) |
| SEQ-008 | trade_industrial | Capacity development -> trade restriction | structural_modelling | Restricting without capacity gave negligible producer gains [wang2026incidence-f2]; scale caveat unquantified [helveston2022quantifying-f3, draft] (Helveston, He and Davidson 2022); no study of restrictions sequenced after capacity support |
| SEQ-009 | institutional | Time-limited promotion -> withdrawal and pruning | historical_observation | Persistent gains after support ended [lane2025manufacturing-f2, kline2014local-f1]; persistent capacity after the blockade, but inside a still-protected market [juhasz2018temporary-f2]; reversal where agglomeration was absent [kline2014local-f2]; fading value added [juhasz2018temporary-f4] |
| SEQ-010 | commercial | Counter-cyclical -> boom-time support | structural_modelling | In a structural counterfactual, counter-cyclical support about doubled net-profit return [barwick2025industrial-f5, draft] |
| SEQ-011 | supply_chain | Capacity analysis and support -> pooled demand commitments | project_implementation_experience | EU signed before assessing capacity and lagged UK and US [eca2022eu-f5 draft, eca2022eu-f3] (European Court of Auditors 2022); eventually secured enough doses [eca2022eu-f1] |
| SEQ-012 | technical | Early -> delayed redirection of innovation | theoretical_reasoning | Delay cost 0.04-8.5 percent of consumption [acemoglu2012environment-f4]; path dependence in patents [aghion2016carbon-f4] (Aghion et al. 2016, associational) |
| SEQ-013 | trade_industrial | Licensed proven design -> domestic redesign | historical_observation | Escalation peaked with the all-French N4 [grubler2010costs-f2, grubler2010costs-f3 draft]; contested by [lovering2016historical-f1, abstract only] |
| SEQ-014 | political_economy | First wave of zones -> later waves | historical_observation | Later waves smaller benefits, more distortion [wang2013economic-f4, abstract only]; nearby zones divert FDI [wang2013economic-f6, draft] (Wang 2013) |

## 3. Conditional rules and gateway requirements

Each rule below is conditional. "Backed by" names the strongest evidence type; where that is theory or an
inference, the rule is a hypothesis.

| Conditional rule | Gateway requirement | Backed by | Records |
|---|---|---|---|
| If protecting a technology, do it only while learning is steep and capturable by domestic producers | Evidence of a steep, firm-capturable learning curve; domestic demand present | Structural modelling (one study per sector) | SEQ-003, SEQ-002 |
| Do not restrict imports before domestic producers can plausibly reach competitive scale | Credible domestic capacity plan; prerequisites (skills, power, market access) in place | Structural modelling of the cost of restricting without capacity; no study of the alternative order | SEQ-008 |
| Announce restrictions early, phase them in only after alternative supply and qualification exist | Qualified alternative suppliers; stockpile with working release criteria for the bridge period | **Inference only.** Short-run substitution evidence is structural (draft); long-run adjustment is one abstract-only case; no study evaluates phased restrictions | SEQ-007 |
| Make the first R&D award small and condition larger follow-on support on what it reveals | Phase 1 results; outside investor interest | Direct empirical comparison (one programme) | SEQ-006 |
| Prove the design before mass scale-up in lumpy, complex technologies | Stable, standardised design | Historical observation (contested) | SEQ-005, SEQ-013 |
| Time capacity support against the cycle, not into a boom | Cyclical industry, convex costs | Structural modelling (draft) | SEQ-010 |
| Assess and, where needed, fund supplier capacity before signing pooled demand commitments | Capacity assessment complete; delivery and priority clauses in contracts | Implementation experience (audit) | SEQ-011 |
| Make support time-limited, with benchmarks and a way to withdraw it | Benchmarks, monitoring, political room to exit; an agglomerating or learning sector | Quasi-experimental historical cases; theory for the pruning step | SEQ-009 |

## 4. Where no evidence exists

- Network or grid investment before deep deployment of variable generation (SEQ-004): none.
- Credit enhancement before offtake programmes (SEQ-001): none in the stated direction.
- Phased or pre-announced restrictions conditional on alternative supply (SEQ-007): none; the design is inferred.
- Any study that compares two real-world orderings of trade restriction and capacity support (SEQ-008): none.
- Sequencing of workforce, permitting or supplier-development measures relative to capital support: none.
- Sequencing of international coordination (joint stockpiles, coordinated restrictions) relative to domestic
  measures: none.

Leads (outside corpus, not extracted): Irwin (2000) on tinplate tariffs and infant industries, and Lashkaripour and
Lugovskyy (2023) on scale economies and gains from industrial policy, both in `discovery/citation_leads.csv`; the
grid-integration and curtailment literature has no lead recorded yet and is a search gap.

## 5. Implications for the IPS sequencing rules

These are proposals for researchers to review. `sequencing_rules.csv` is not edited here.

- Keep all five rules labelled as expert priors. None has direct comparative evidence.
- Reword `learning_before_protection` around the gateway (steep, capturable learning) rather than an order.
- Treat `demand_before_protection` as a necessary-not-sufficient condition.
- Mark `network_before_deep_deployment` and `credit_before_demand` as evidence gaps.
- Consider adding conditional rules with some backing: small-then-large R&D staging (SEQ-006), counter-cyclical
  timing (SEQ-010), and time-limited support with exit mechanisms (SEQ-009). The last two rest on a single
  structural study and on historical cases respectively.

## 6. Update after waves 2-3 (2026-12-10)

Seventeen sequencing cases added (SEQ-015 to SEQ-031); AI-provisional, from the wave 2-3 curation notes. None is a
direct empirical comparison of orderings; most are historical observation or project implementation experience.

- **Grid before end assets.** NEVI chargers waited on power, utility upgrades and transformers (SEQ-017)
  [gao2025electric-f3]; time-limited generation credits can expire before projects clear 61-month interconnection
  queues (SEQ-022) [rand2026queued-f2]. Consistent with treating grid access as a gateway for deployment support.
- **Capacity before restriction or preference.** Late German trade defence after producers had failed (SEQ-021)
  [ergen2026industrial-f5]; BABA preferences before domestic inverter capacity (SEQ-023) [barlow2024analysis-f3];
  input-cost convergence, not protection, timed tinplate entry (SEQ-030, abstract-only) [irwin2000did-f1]. Bears on
  the IPS rules `demand_before_protection` and `learning_before_protection`: consistent, still untested directly.
- **Rules and offices before announcements.** EU hydrogen eligibility rules came after targets and funding, and FIDs
  waited (SEQ-024) [eca2024eu-f3]; CHIPS recipients built in anticipation and then delayed awaiting awards (SEQ-025)
  [crs2026semiconductor-f1, bown2024semiconductors-f1].
- **Announcement before disbursement.** Semiconductor employment rose from USICA passage in 2021, three years before
  grants were paid (SEQ-015) [erten2025employment-f1]; but planning surged before the laws [brandsaas2025plans-f1], so
  anticipation and pre-existing trends are hard to separate. Evaluations timed to disbursement will misattribute.
- **Technical order.** Standardise, then replicate (SEQ-018) [berthelemy2015nuclear-f1]; complete design before FOAK
  construction (SEQ-019) [ccomptes2020filiere-f1]; push for early stages and pull for late ones with a hand-off (SEQ-028)
  [bcg2015advance-f1, goldstein2020patenting-f3]. Nuclear cost data are contested [koomey2017reply-f2].
- **Commercial order.** Scheduled phase-down as support becomes inframarginal (SEQ-020)
  [bistline2025inframarginal-f2], qualified by rising-rate risk [egli2018dynamic-f4].
- **Supply chain.** Mega-site phases run construction, then services, then supplier manufacturing past a scale
  threshold (SEQ-016) [wu2026where-f3]; importer diversification must anticipate a producer's reversal (SEQ-027)
  [mancheri2019effect-f1]; buffers and diversification address different horizons (SEQ-029)
  [carvalho2021supply-f3, barrot2016input-f1]; technology access preceded every successful follower semiconductor
  industry (SEQ-026) [goldberg2024industrial-f3]; a targeted cluster programme built on an earlier broad one (SEQ-031)
  [falck2010industrial-f4].
