# Interoperability evidence review (brief section 18)

**Status: AI-provisional; not researcher-verified.** Drafted 2026-12-10 against Evidence Base v0.1.0 (2026-12-09).
Nothing here has been checked by a NEIS researcher. The corpus is a purposive seed corpus of 57 studies, not a
systematic review.

Records: `data/evidence_base/curated/interoperability_cases.yml` (IOP-001 to IOP-015).
Related: `INSTITUTIONAL_EVIDENCE_REVIEW.md` (INST-014 covers the governance side of EU joint procurement); claims
C13 and C14 in `curated/claims.yml`.

## 1. The proposition, treated as a hypothesis

NEIS proposition under test:

> Interoperable national industrial strategies can achieve comparable or superior strategic outcomes at lower
> collective fiscal and economic cost than independently pursued strategies.

The proposition bundles four claims. Each needs its own evidence, and evidence for one does not carry to another.

| Sub-claim | Content | What would test it |
|---|---|---|
| H1 Integration gains | Integrated markets deliver learning, scale, input access and insurance that national markets forgo | Counterfactuals of integrated vs national markets |
| H2 Costs of independence | Independently pursued strategies impose costs on each other (subsidy competition, diversion, retaliation, duplication) | Estimates of cross-border spillovers of national policy |
| H3 Coordination is cheaper | Coordinated (interoperable) strategies reach comparable strategic outcomes at lower collective cost than independent ones | A comparison of coordinated and independent strategies on the same objective, including fiscal cost |
| H4 Incentive compatibility | Collective gains are distributed so that each participant has a credible incentive to join and to comply | Estimates of how gains split across participants, and of what sustains compliance |

**Integration is not coordination.** H1 can be true with no coordination at all: open markets delivered the solar
learning gains in IOP-001 without any agreement. Evidence for H1 therefore does not support H3. The YAML tags each
case `trade_integration` or `active_coordination` to keep this visible.

## 2. What the corpus contains

15 cases citing 74 findings from 19 studies: 46 source_checked, 21 draft (unchecked, marked "draft"), 7 abstract-only
(marked "abstract-only", weaker). Ten cases are `trade_integration`, five are `active_coordination`.

| Case | Kind | Mechanism | Study (author-year) | Design | Headline |
|---|---|---|---|---|---|
| IOP-001 | integration | positive: shared learning | Helveston, He and Davidson (2022) | Modelled | National PV markets: 2020 prices +54% CHN, +83% DEU, +107% USA [helveston2022quantifying-f1] |
| IOP-002 | integration | positive: innovation spillover | Gerarden (2023) | Structural | Most adoption from German-induced innovation occurs abroad [gerarden2023demanding-f3, draft] |
| IOP-003 | integration | positive: subsidy leakage via suppliers | Barwick, Kwon, Li and Zahur (2025) | Structural | 28% of US-subsidy gains to JPN/KOR suppliers [barwick2025drive-f4] |
| IOP-004 | integration | negative: unilateral localisation | Barwick et al. (2025) | Structural | Whitelist: China +$3.7bn, others -$5.9bn, world -$2.2bn [barwick2025drive-f5] |
| IOP-005 | integration | negative: subsidy competition | Barwick, Kalouptsidi and Zahur (2025) | Structural | ~70% of Chinese shipbuilding expansion was business stealing from JPN/KOR [barwick2025industrial-f2] |
| IOP-006 | integration | negative: subsidy trade spillovers | Rotunno and Ruta (2024) | Associational/DiD | Subsidies shift sales abroad [rotunno2024trade-f3, abstract-only] |
| IOP-007 | integration | negative: retaliation | Fajgelbaum et al. (2020); Flaaen and Pierce (2026) | Quasi-experimental + structural | Retaliation cut targeted exports ~9.9% [fajgelbaum2020return-f2]; net 1.4% employment loss [flaaen2026disentangling-f3] |
| IOP-008 | coordination | negative/compatibility: rules of origin | Conconi et al. (2018) | DiD | Strict origin rules diverted input sourcing to members [conconi2018final-f1] |
| IOP-009 | coordination | compatibility: harmonisation, MRAs | Chen and Mattoo (2008) | Associational | Open MRAs create trade; restrictive ones divert [chen2008regionalism-f3, chen2008regionalism-f4] |
| IOP-010 | coordination | compatibility: reciprocity + MFN | Bagwell and Staiger (1999) | Theory | Reciprocity with MFN neutralises the terms-of-trade externality [bagwell1999economic-f3, draft] |
| IOP-011 | coordination | positive and negative: pooled procurement | European Court of Auditors (2022) | Audit | Volume met [eca2022eu-f1]; slow start [eca2022eu-f3]; one-supplier dependence [eca2022eu-f2] |
| IOP-012 | integration | positive: R&D spillovers via imports | Coe and Helpman (1995) | Associational | ~1/4 of G7 R&D benefit captured by partners [coe1995international-f3, abstract-only] |
| IOP-013 | coordination | positive (proposed): coordinated innovation support | Garcia-Macia and Sollaci (2025) | Modelled | Coordination benefit asserted, not modelled [garciamacia2025industrial-f3] |
| IOP-014 | integration | positive/negative: shock insurance and transmission | Bonadio et al. (2021); Boehm, Flaaen and Pandalai-Nayar (2019); Grossman, Helpman and Lhuillier (2023); Gholz and Hughes (2021) | Modelled, causal, theory, abstract-only case | Renationalisation gives no average resilience gain [bonadio2021global-f1] |
| IOP-015 | integration | positive: input access, partner FDI | Amiti and Konings (2007); Javorcik (2004) | IV; associational | Input-tariff cut raised importers' TFP ~12-13% [amiti2007trade-f1] |

## 3. Evidence against each sub-claim

| Sub-claim | Verdict (provisional) | Evidence | Main caveat |
|---|---|---|---|
| H1 Integration gains | **Supported, mostly in models.** | Solar: large price penalties from national markets [helveston2022quantifying-f1, helveston2022quantifying-f2]; demand-side innovation spills abroad [gerarden2023demanding-f1, gerarden2023demanding-f3, draft]; EV subsidies and learning interact globally [barwick2025drive-f3]; input access raises importers' productivity (causal) [amiti2007trade-f1]; renationalisation does not improve average resilience [bonadio2021global-f1] | Modelled or structural in four of five; Helveston does not price concentration or coercion risk; savings overstated if US/DE could reach Chinese scale [helveston2022quantifying-f3, draft] |
| H2 Costs of independence | **Supported in specific sectors.** | Subsidy competition in shipbuilding [barwick2025industrial-f2]; localisation exports losses [barwick2025drive-f5]; retaliation (causal) [fajgelbaum2020return-f2, flaaen2026disentangling-f3]; subsidy trade spillovers [rotunno2024trade-f3, abstract-only]. Domestic analogues: interstate bidding costs [slattery2020evaluating-f4] and zone-to-zone FDI diversion in China [wang2013economic-f6, draft] | Two sectors with structural estimates; tariff retaliation is a trade-policy episode, not an industrial-subsidy one |
| H3 Coordination cheaper | **Untested in the corpus.** | No study compares coordinated and independent industrial strategies on cost or outcome. The closest: EU pooled procurement met its volume target with no counterfactual and a slower start than the UK and US [eca2022eu-f1, eca2022eu-f3]; reciprocity is efficient in tariff theory [bagwell1999economic-f2, draft]; open MRAs are associated with more trade (associational) [chen2008regionalism-f4]; coordination of innovation support is asserted, not modelled [garciamacia2025industrial-f3] | Every piece is either descriptive, associational, theoretical, or about tariffs and standards rather than industrial strategy |
| H4 Incentive compatibility | **Mixed; contradicted in some settings.** | See section 5. Gains are highly asymmetric [barwick2025drive-f4]; unilateral defection pays early in the learning curve [barwick2025drive-f5]; the largest economy has the most to gain from acting alone on innovation [garciamacia2025industrial-f3]; preferential rules shift costs onto outsiders, especially poorer ones [chen2008regionalism-f5, draft] | Built on few studies; no study models the coordination game itself |

**Overall:** the corpus supports the premises that integration has value and that uncoordinated national policies
impose costs on partners. It contains **no evidence** that interoperable strategies achieve comparable outcomes at
lower collective cost, and its evidence on incentives cuts in both directions. On this corpus the proposition is a
plausible hypothesis with untested core and a partly contradicted incentive premise. It should not be stated as a
finding.

## 4. Mechanisms

### Positive mechanisms (reasons coordination could pay)

| Mechanism | Evidence | Kind |
|---|---|---|
| Shared learning and scale across a larger market | [helveston2022quantifying-f1]; [barwick2025drive-f3] | integration (modelled, structural) |
| Demand subsidies create innovation that benefits all buyers | [gerarden2023demanding-f2, gerarden2023demanding-f3, draft] | integration (structural) |
| Subsidy benefits reach partner suppliers, so partners gain from each other's support | [barwick2025drive-f4] | integration (structural) |
| Knowledge spillovers through imports | [coe1995international-f2, abstract-only] | integration (associational) |
| Input access and partially foreign-owned investment raise productivity | [amiti2007trade-f1]; [javorcik2004does-f1, javorcik2004does-f3] | integration (causal; associational) |
| Diversified sourcing insures against idiosyncratic domestic shocks | [bonadio2021global-f2]; [grossman2023supply-f1, draft] | integration (modelled; theory) |
| Pooled purchasing and bargaining weight | [eca2022eu-f1] | coordination (descriptive) |
| Compatible standards lower trade costs among participants | [chen2008regionalism-f1] | coordination (associational) |

### Negative mechanisms (reasons independent strategies are costly, and ways coordination itself can go wrong)

| Mechanism | Evidence | Kind |
|---|---|---|
| Subsidy competition (business stealing) | ~70% of subsidised Chinese ship output came from JPN/KOR rivals [barwick2025industrial-f2] | integration (structural) |
| Unilateral localisation mandate | Whitelist shifted production from lower-cost JPN/KOR suppliers; world net -$2.2bn [barwick2025drive-f5] | integration (structural) |
| Retaliation | Exports cut ~9.9% [fajgelbaum2020return-f2]; employment -0.7% in exposed industries [flaaen2026disentangling-f3] | integration (causal) |
| Input-cost penalty of protection | Producer prices +4.1% in input-exposed industries [flaaen2026disentangling-f5]; employment -1.1% [flaaen2026disentangling-f2] | integration (causal) |
| Trade diversion from restrictive rules of origin | Mexican non-member input imports cut ~48 log points [conconi2018final-f1]; MRAs with restrictive origin rules cut outsiders' exports [chen2008regionalism-f3] | coordination (causal; associational) |
| Diversion from harmonisation | Participants import less from the rest of the world [chen2008regionalism-f2] | coordination (associational) |
| Incompatibility of preferential blocs with an efficient multilateral system | FTAs incompatible; customs unions only among similar partners with MFN external tariffs [bagwell1999economic-f4, draft] | coordination (theory) |
| New dependencies created by coordination | Pooled vaccine portfolio came to depend mainly on one supplier [eca2022eu-f2] | coordination (descriptive) |
| Shock transmission through partners | ~1/4 of modelled lockdown GDP loss transmitted through supply chains [bonadio2021global-f4]; low short-run substitutability of partner inputs [boehm2019input-f1, boehm2019input-f2, draft] | integration (modelled; causal) |
| Slow joint decisions and weak contract terms | Later start and early shortfalls [eca2022eu-f3]; no delivery-priority terms [eca2022eu-f4] | coordination (descriptive) |

### Compatibility mechanisms (design choices that decide whether coordination creates or diverts)

| Design choice | Evidence | Implication |
|---|---|---|
| Open vs restrictive origin rules in recognition agreements | Open MRAs are associated with higher imports from members and third countries [chen2008regionalism-f4]; restrictive ones with diversion from outsiders [chen2008regionalism-f3] (both associational, few agreements) | Openness to outsiders is the difference between creation and diversion in this one study |
| Strict vs flexible origin rules | Only strict, relevant rules moved sourcing; rules with a value-added alternative did not [conconi2018final-f2, draft] | A rule loose enough to avoid diversion may also fail to redirect supply |
| Reciprocity plus non-discrimination | Efficient only together [bagwell1999economic-f3, draft] | Bloc-only reciprocity lets externalities pass to outsiders |
| Diversification across home and partner suppliers rather than reshoring | Dominates reshoring or offshoring subsidies under CES demand [grossman2023supply-f1, draft]; can be over-provided in other demand conditions [grossman2023supply-f2] | Diversification support is a compatibility option, not a universal rule |
| Joint-venture vs wholly owned partner investment | Supplier spillovers only from partially foreign-owned affiliates [javorcik2004does-f3] | Ownership structure is investor-chosen, so this is an association |
| Timing relative to the learning curve | Localisation pays domestically only early [barwick2025drive-f5, barwick2025drive-f6] | The window when defection pays is also when coordination matters most |

## 5. Do collective gains create credible incentives for each participant?

The proposition speaks of collective cost. Participants act on their own gains. The corpus says the split is often
uneven enough to undermine participation or compliance.

| Participant type | What the corpus shows | Incentive implication |
|---|---|---|
| Large economy whose spillovers are mostly domestic (US for innovation) | Modelled gains from unilateral targeting are largest for the US, with about 70% domestic citations [garciamacia2025industrial-f3] | Weakest incentive to coordinate innovation support; coordination is mainly valuable to smaller economies |
| Subsidiser whose gains leak to partners | Europe kept 26% of gains from its EV subsidies; the US and Canada 49% [barwick2025drive-f4]; Germany paid for innovation adopted mostly abroad [gerarden2023demanding-f3, draft] | Free-riding: partners gain without paying, so each subsidiser under-provides unless costs are shared |
| Dominant producer able to retain gains | China kept about 93% of gains from its subsidies [barwick2025drive-f4]; its whitelist raised Chinese welfare while costing others more [barwick2025drive-f5] | Defection pays while the learning curve is steep; stops paying later [barwick2025drive-f6] |
| Rival producers in a subsidy race | Japan and Korea lost shipbuilding business to subsidised Chinese expansion [barwick2025industrial-f2] | Victims of competition have an incentive to coordinate, but the subsidiser does not unless compensated or constrained |
| Outsiders to a bloc | Poorer outsiders bear most diversion from restrictive rules [chen2008regionalism-f5, draft]; non-member suppliers lose input sales [conconi2018final-f1] | Gains to members can be partly transfers from outsiders, so collective (global) cost may not fall |
| Members with milder shocks than partners | Would fall less under renationalisation [bonadio2021global-f2] | Integration is insurance for some members and a cost for others in a given shock; incentives depend on unknowable relative shock sizes |

**What sustains compliance?** Bagwell and Staiger (1999) show reciprocity with MFN can implement efficient tariff
agreements because it removes the terms-of-trade motive [bagwell1999economic-f1, bagwell1999economic-f2, draft], but
the model covers tariffs only, not subsidies, standards or security [bagwell1999economic-f1 limitation]. The corpus
shows that retaliation, the usual punishment, is real and costly to both sides [fajgelbaum2020return-f2,
flaaen2026disentangling-f3]. The theory that credible punishment sustains cooperation in repeated play is outside
corpus, not extracted. No study in the corpus examines enforcement or compliance in an industrial-policy agreement.

**Answer on this corpus:** collective gains do not, by themselves, create credible incentives for each participant.
Where gains have been measured, they are asymmetric, and in two structural studies at least one participant gains by
defecting during the period when coordination would matter most. Coordination therefore needs side payments, burden
sharing or enforceable rules, and the corpus has no evidence on which of those work for industrial policy.

## 6. Circumstances in which the proposition fails

Each item is a condition under which interoperable strategies would not achieve comparable outcomes at lower
collective cost, with the evidence that makes it relevant.

1. **Defection pays for a key participant.** Early in a learning curve, localisation raises domestic welfare while
   lowering global welfare [barwick2025drive-f5]. A participant facing that payoff will not stay coordinated
   without enforcement.
2. **One participant captures most of its own spillovers.** The large economy gains most from acting alone
   [garciamacia2025industrial-f3]; China retained about 93% of its subsidy gains [barwick2025drive-f4].
3. **Gains are asymmetric and there is no burden-sharing rule.** Subsidisers retain from 26% to 93% of gains
   [barwick2025drive-f4]; under-provision follows.
4. **"Interoperability" takes the form of preferential, restrictive rules.** Restrictive origin rules and
   harmonisation divert trade from outsiders [chen2008regionalism-f2, chen2008regionalism-f3, conconi2018final-f1];
   preferential blocs are incompatible with an efficient multilateral system in theory [bagwell1999economic-f4,
   draft]. Collective cost for members can fall while global cost rises.
5. **Partners' shocks are correlated with one's own, or worse.** Integration with partners transmits their shocks
   [bonadio2021global-f4]; it helps only when the partner's shock is milder [bonadio2021global-f2], and partner inputs
   are hard to substitute in the short run [boehm2019input-f1].
6. **Coordination concentrates supply.** Pooled procurement ended up dependent on one supplier [eca2022eu-f2]; the
   integration gains in solar come with concentration that the model does not price [helveston2022quantifying-f1].
7. **Joint decision-making is slow or contract capacity is weak.** The EU started later than the UK and US and had
   severe early shortfalls [eca2022eu-f3]; contracts lacked delivery-priority terms [eca2022eu-f4]; capacity
   assessments came days before signature [eca2022eu-f5, draft].
8. **National implementation is weak.** Coordination does not fix capture or allocation errors in each participant's
   own policy; a political-influence weight of about 0.3 erases modelled gains [garciamacia2025industrial-f2]
   (see INST-015).
9. **The rule is too loose to change behaviour, or too strict to be used.** Flexible origin rules did not move
   sourcing [conconi2018final-f2, draft]; a lead outside the corpus (Head, Mayer and Melitz 2024, not extracted)
   suggests strict rules push firms out of preferential use.
10. **Enforcement relies on retaliation that is itself costly.** Retaliation cut exports and jobs on both sides
    [fajgelbaum2020return-f2, flaaen2026disentangling-f3]; an agreement whose enforcement is a tariff war is not
    low-cost.
11. **The right comparison is open markets, not independent strategies.** Much of the measured gain in IOP-001,
    IOP-012 and IOP-015 comes from integration that open markets deliver without coordinating industrial strategies.
    To earn its claim, interoperability must beat both independent strategies and plain integration on strategic
    outcomes (security, resilience), and the corpus does not measure those outcomes in any coordinated case.

## 7. What NEIS should and should not claim (provisional)

Should not claim, on this corpus:
- that interoperable strategies cost less than independent ones (H3 untested);
- that collective gains make coordination self-enforcing (H4 contradicted in some settings);
- that evidence of integration gains (solar, EV, input access) is evidence of coordination gains.

Can claim, with stated confidence:
- uncoordinated subsidies and localisation impose measurable costs on partner producers in shipbuilding and EV
  batteries (structural, source_checked; two sectors, one research group's methods in part) [barwick2025industrial-f2,
  barwick2025drive-f5];
- unilateral protection invited retaliation with measurable export and employment losses (causal)
  [fajgelbaum2020return-f2, flaaen2026disentangling-f3];
- integrated solar and battery markets produced large modelled cost savings [helveston2022quantifying-f1,
  barwick2025drive-f3];
- the design of compatibility rules (origin rules, openness to outsiders) changes whether agreements create or
  divert trade (associational and causal, one study each) [chen2008regionalism-f3, chen2008regionalism-f4,
  conconi2018final-f1].

Suggested revised formulation for review: "Where learning and innovation spill across borders, uncoordinated
national subsidies and localisation impose measurable costs on partners. Coordination could reduce those costs, but
no study yet compares coordinated and independent strategies, and gains are often too uneven for every participant
to want to coordinate without burden sharing or enforceable rules." Suggested confidence for C14: low. For C13: low;
the corpus has no evaluation of allied specialisation as a policy.

## 8. Evidence gaps

- **No evaluation of any coordinated industrial strategy** on cost or strategic outcomes. The crosswalk instruments
  `joint_stockpile`, `coordinated_public_finance`, `complementary_production_incentives`,
  `coordinated_trade_restrictions`, `sectoral_agreement`, `technology_partnership`,
  `plurilateral_industrial_agreement`, `trusted_supplier_requirement` and `investment_screening` have no studies in
  the corpus. The gap map rates joint procurement, mutual recognition, reciprocal market access and export
  controls as `no_causal_evidence`.
- **No evidence on burden-sharing or side-payment mechanisms** in industrial-policy coordination.
- **No evidence on security or coercion outcomes** of allied sourcing; resilience evidence covers pandemics and a
  natural disaster, plus one abstract-only sanctions case [gholz2021market-f1, abstract-only].
- **Subsidy-race evidence is narrow:** two sectors with structural estimates, one abstract-only cross-country study.
- **No evidence on the IRA-EU or other current allied subsidy interactions** (outside corpus, not extracted).
- Leads already logged (outside corpus, not extracted): Lashkaripour and Lugovskyy (2023) on terms-of-trade losses
  that can undo the gains from unilateral industrial policy; Head, Mayer and Melitz (2024) on origin-rule strictness;
  Bagwell and Staiger (2011) as an empirical test of the terms-of-trade theory; Carvalho, Nirei, Saito and
  Tahbaz-Salehi (2021) on propagation of the 2011 Japan shock.

## 9. Update after waves 2-3 (2026-12-10)

Nine interoperability cases added (IOP-016 to IOP-024); AI-provisional.

- **First causal evidence on a strategic outcome.** Unilateral US entity listings leaked: targeted Chinese firms added
  domestic and allied suppliers, and allied suppliers' revenues rose, until allies aligned (IOP-016)
  [crosignani2026securing-f5]; semiconductor controls bit only through the foreign direct product rule and allied
  alignment (qualitative, draft) [bown2024semiconductors-f3]. This supports coordination for export controls
  specifically; it is not evidence for coordination in general.
- **Coordinated legal action works on transparent instruments.** A joint US-EU-Japan WTO case removed China's rare
  earth quotas and taxes, which were replaced by licensing and consolidation (IOP-017) [mancheri2019effect-f3,
  mancheri2019effect-f5 (draft)].
- **Unilateral rules have allied costs.** IRA EV content rules shift profit from allied producers and cut climate
  benefit (IOP-018) [allcott2024effects-f4, allcott2024effects-f6]; a bloc content rule shifts jobs to the US while
  partners lose more (IOP-021, abstract-only) [head2024laffer-f4]; a jointly funded allied champion transferred rents
  from US producers (IOP-024, modelled) [neven1995european-f2].
- **Subsidy races without allocation.** Allies raised chip subsidies at once, with cross-capture by foreign-headquartered
  firms and risk of duplicated capacity; informal channels limited disputes (IOP-019, descriptive and qualitative,
  draft) [oecd2025recent-f1, bown2024semiconductors-f4, bown2024semiconductors-f5].
- **Joint arrangements fail without revision and gain-sharing rules.** Commodity agreements (IOP-020)
  [gilbert1996international-f1, gilbert1996international-f4 (draft)]; a 1986 market-share target with an ally held only
  briefly and restraint channelled rents to the restrained exporters (IOP-023, draft) [irwin1996trade-f1,
  irwin1996trade-f4].
- **Legal trusted-partner eligibility is little used.** Only 5 of at least 182 DPA Title III recipients were foreign
  (IOP-022, draft) [gao2025defense-f5].
- **Bearing on C14.** Confidence raised from very low to low on the export-control evidence; broader strategic outcomes
  (resilience, reduced coercion) remain unmeasured.

## Study key

| study_id | Author-year | Primary design | Full text |
|---|---|---|---|
| amiti2007trade | Amiti and Konings (2007) | Observational regression with IV | Working paper read |
| bagwell1999economic | Bagwell and Staiger (1999) | Theory | Working paper read |
| barwick2025drive | Barwick, Kwon, Li and Zahur (2025) | Structural model | Working paper read |
| barwick2025industrial | Barwick, Kalouptsidi and Zahur (2025) | Structural model | Working paper read |
| boehm2019input | Boehm, Flaaen and Pandalai-Nayar (2019) | Natural experiment | Working paper read |
| bonadio2021global | Bonadio, Huo, Levchenko and Pandalai-Nayar (2021) | General equilibrium model | Open access |
| chen2008regionalism | Chen and Mattoo (2008) | Observational regression | Working paper read |
| coe1995international | Coe and Helpman (1995) | Observational regression | Paywalled; abstract-level findings |
| conconi2018final | Conconi, Garcia-Santana, Puccio and Venturini (2018) | Difference-in-differences | Working paper read |
| eca2022eu | European Court of Auditors (2022) | Audit | Open access |
| fajgelbaum2020return | Fajgelbaum, Goldberg, Kennedy and Khandelwal (2020) | Instrumental variables | Working paper read |
| flaaen2026disentangling | Flaaen and Pierce (2026) | Difference-in-differences | Working paper read |
| garciamacia2025industrial | Garcia-Macia and Sollaci (2025) | Calibrated model | Working paper read |
| gerarden2023demanding | Gerarden (2023) | Structural model | Working paper read |
| gholz2021market | Gholz and Hughes (2021) | Institutional case study | Paywalled; abstract-level findings |
| grossman2023supply | Grossman, Helpman and Lhuillier (2023) | Theory | Working paper read |
| helveston2022quantifying | Helveston, He and Davidson (2022) | Calibrated model | Open access |
| javorcik2004does | Javorcik (2004) | Observational regression | Open access |
| rotunno2024trade | Rotunno and Ruta (2024) | Difference-in-differences | Abstract only |
| slattery2020evaluating | Slattery and Zidar (2020) | Literature review with DiD | Open access (domestic analogue only) |
| wang2013economic | Wang (2013) | Difference-in-differences | Working paper read (domestic analogue only) |
