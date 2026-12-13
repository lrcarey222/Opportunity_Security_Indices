# Interoperability evidence review (brief section 18)

**Status: AI-provisional; not researcher-verified.** Drafted 2026-12-10 against Evidence Base v0.1.0 (2026-12-09).
Nothing here has been checked by a NEIS researcher. The corpus is a purposive seed corpus of 57 studies, not a
systematic review.

Records: `data/evidence_base/curated/interoperability_cases.yml` (IOP-001 to IOP-040; sections 9 and 10 cover the
later additions). **Section 10 (2026-12-12) compares the four policy regimes and supersedes section 7 where they
differ.**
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

## 10. Four-regime comparison (2026-12-12)

**Status: AI-provisional; not researcher-verified.** Corpus after extraction wave 5. Sixteen cases added (IOP-025 to
IOP-040); each case's `mechanism` field names the regime it speaks to. Tags: *draft* = draft_extraction (unchecked);
*abstract-only* = abstract_reviewed (weaker); untagged = source_checked. Evidence types: causal (quasi-experimental),
structural, modelled, associational, descriptive, qualitative, theory.

### 10.1 The four regimes and what the corpus actually compares

| Regime | Definition used here |
|---|---|
| R1 Coordinated | Allies agree rules, pool instruments, align controls or share costs (agreements, joint procurement, aligned controls, joint funding) |
| R2 Unilateral | One country intervenes (subsidies, tariffs, content rules, controls) while remaining integrated with others |
| R3 Self-sufficiency | Policy aims to supply a chain nationally (localisation mandates, export bans, fully national markets in models) |
| R4 Open market | No targeted policy; integration only |

No study compares all four, and few compare any two on the same objective. The comparison below is assembled across
studies, so differences between cells partly reflect different sectors, periods and designs.

| Pair | Direct comparisons in the corpus | Coverage |
|---|---|---|
| R3 vs R4 | National vs global solar markets [helveston2022quantifying-f1] (modelled); renationalisation [bonadio2021global-f1] (modelled); trade diversification [caselli2020diversification-f1] (modelled); LCR vs open auctions [probst2020shortterm-f1] (causal); export ban [kee2025nickel-f1, kee2025nickel-f2] (causal); historical blockade [juhasz2018temporary-f2] (causal) | Best covered |
| R2 vs R4 | IRA credits and content rules [allcott2024effects-f4]; EV whitelist [barwick2025drive-f5]; solar duties [wang2026incidence-f2]; 2018 tariffs [fajgelbaum2020return-f5, amiti2019impact-f2 (draft)]; optimal unilateral policy [bartelme2025textbook-f2]; entity listings [crosignani2026securing-f3] | Good for trade measures; structural only for subsidies |
| R1 vs R2 | Unilateral controls leak until allies align [crosignani2026securing-f5; bown2024semiconductors-f3, draft]; before/after a subsidy-limitation agreement [irwin2004airbus-f1, draft, associational]; binding plurilateral vs unilateral tariff cuts [gnutzmannmkrtchyan2018peeling-f1, draft]; restricting local subsidy competition (domestic analogue) [mast2020race-f2, abstract-only]; EU vs UK/US vaccine procurement [eca2022eu-f3] (descriptive) | Thin; no cost-of-outcome comparison |
| R1 vs R4 | Open vs restrictive recognition agreements [chen2008regionalism-f3, chen2008regionalism-f4] (associational); origin rules [conconi2018final-f1] (causal); reciprocity theory [bagwell1999economic-f3, draft] | Tariffs and standards only |
| R1 vs R3 | None. C13's allied-only sourcing is not compared with national supply in any study | **No evidence** |

### 10.2 Comparison table

Cells give what the corpus shows, with evidence type. "No evidence" means nothing in the corpus measures it. It
does **not** mean the regime fails on that dimension.

| Dimension | R1 Coordinated | R2 Unilateral | R3 Self-sufficiency | R4 Open market |
|---|---|---|---|---|
| **Cost (fiscal and economic)** | **No evidence** on the cost of reaching a strategic outcome. Nearest: a US-EC subsidy cap raised aircraft prices about 3.7%, implying treasuries stopped paying 5-10% of marginal cost [irwin2004airbus-f1, irwin2004airbus-f3; draft; associational/structural]; restricting local competition cut incentives about 30% with locations unchanged [mast2020race-f2; abstract-only; structural; domestic]. | Measured, often high per unit of domestic gain. IRA EV credits return about $1 of US benefit per public dollar vs no credits [allcott2024effects-f4] and do not survive an MCPF of 1.4 [allcott2024effects-f7, draft]; solar duties: negligible producer gain against large buyer losses [wang2026incidence-f2]; 2018 tariffs fully passed through [fajgelbaum2020return-f1], DWL about $8.2bn [amiti2019impact-f2, draft]; about $817,000 per washer job [flaaen2020production-f5, draft]. US gain from *optimal* policy about 0.59% of GDP [bartelme2025textbook-f2]. Structural and causal. | Highest cost in every comparison found. National solar markets: 2020 module prices +54% to +107% [helveston2022quantifying-f1] (modelled); India LCR bids +5-6% [probst2020shortterm-f1] (causal), $69-88m per GW [probst2020shortterm-f2]; allocative loss under Indonesia's ore ban [kee2025nickel-f2] (causal); tinplate protection failed cost-benefit [irwin2000did-f2, abstract-only]. | Lowest static cost: the benchmark in every model. Not costless where learning crosses borders: subsidisers bear costs while others gain, so spillover-generating support is under-provided [gerarden2023demanding-f3, draft; barwick2025drive-f4; goldberg2024industrial-f2] (structural). |
| **Resilience and strategic outcomes** | Only strategic-outcome evidence is for **denial instruments**. Unilateral listings leaked to allied suppliers [crosignani2026securing-f5] (causal), and controls bit through allied alignment [bown2024semiconductors-f3, draft, qualitative]. Joint WTO action removed rare-earth quotas [mancheri2019effect-f3]. A partner carve-out kept screening from deterring trusted investors [eichenauer2024mild-f4] (causal; security benefit unmeasured). Pooled procurement met volume but ended up depending on one supplier [eca2022eu-f1, eca2022eu-f2] (descriptive). **No evidence** on supply-shock resilience. | Tariffs diverted sourcing rather than reshoring it [freund2024us-f2, draft; amiti2019impact-f3, draft]. Political alignment did not predict which countries replaced China [freund2024us-f4, draft, associational]. Controls cost US suppliers about $130bn in market value [crosignani2026securing-f3] and may redirect the technology frontier [liu2026export-f1, liu2026export-f3, abstract-only]. A single-firm price floor blunts export controls but leaves price leverage intact [deese2026concentrating-f4, draft, qualitative]. | No average resilience gain from renationalisation [bonadio2021global-f1] (modelled). Ten years after its ban, Indonesia still imports quality steel [kee2025nickel-f4] (qualitative). Indian imports grew seven-fold under the LCR [probst2020shortterm-f6, draft]. Historical protection built persistent *capacity* [juhasz2018temporary-f2] (causal), but regional value-added gains faded [juhasz2018temporary-f4]. | Trade diversification lowered GDP volatility in about two thirds of 25 economies [caselli2020diversification-f1] and the diversification channel in about 90% [caselli2020diversification-f2, draft] (modelled). At firm level, a second-country source gave no protection in 2020 but inventories did [lafrognejoussier2022supply-f2, lafrognejoussier2022supply-f3, draft] (causal). Harm concentrated in inputs where China supplies over 60% of world exports [lafrognejoussier2022supply-f4, draft]. Shocks propagate several links [carvalho2021supply-f1]. **No evidence** on coercive cut-offs. |
| **Distribution across countries** | Preferential rules shift costs onto outsiders, especially poorer ones [chen2008regionalism-f5, draft; conconi2018final-f1]. A jointly funded champion took rents from an ally [neven1995european-f2, draft, modelled]. IPCEI participation is concentrated in Germany and France [schmitz2025costs-f2, draft]. Under the ITA, passive signatories gained exports and the initiators did not [gnutzmannmkrtchyan2018peeling-f2, gnutzmannmkrtchyan2018peeling-f3, draft] (causal). | Leakage: subsidisers keep 26% (Europe) to 93% (China) of gains [barwick2025drive-f4]. China's whitelist: +$3.7bn for China, -$5.9bn for others [barwick2025drive-f5]. IRA content rules shift profit from allied producers [allcott2024effects-f4], while the leasing route kept credits flowing to foreign-assembled EVs [allcott2024effects-f1]. Shipbuilding business stealing [barwick2025industrial-f2]. Structural and causal. | Costs fall mainly at home. Partners lose sales, but in the corpus only models measure this [helveston2022quantifying-f1]. | Buyers everywhere gain (modelled) [helveston2022quantifying-f1]. China-based firms more often gained world share [oecd2025how-f4, draft, descriptive]. Specialisation raised volatility in some countries [caselli2020diversification-f3, draft]. |
| **Distribution within countries** | **No evidence.** | Protection costs fall on buyers, downstream firms and installers. Producer gains are small [wang2026incidence-f3, draft; fajgelbaum2020return-f3, fajgelbaum2020return-f4; amiti2019impact-f4, draft; flaaen2026disentangling-f2] (causal/structural). Protection favoured competitive counties; retaliation hit agricultural ones [fajgelbaum2020return-f6, draft, descriptive]. | Gains localised, with no spillover to unrelated regions [kee2025nickel-f4] (qualitative); regional gains faded [juhasz2018temporary-f4] (causal). | Deployment support split the German coalition: installers and tool makers opposed trade defence [ergen2026industrial-f3] (qualitative). Import-competition incidence (for example the China-shock literature) is outside the corpus, not extracted. |
| **Burden-sharing** | **No evidence** on any burden-sharing or side-payment rule in industrial-policy coordination. The EU coordinator manages about 10% of Chips Act public funding and has no mandate to coordinate national spending [eca2025eu-f4] (audit). Airbus caps were symmetric, with no side payment [irwin2004airbus-f1, draft]. | Free-riding: the subsidiser pays and partners gain [gerarden2023demanding-f3, draft; barwick2025drive-f4]. The MP price floor puts the whole cost on one budget [deese2026concentrating-f1, draft, modelled]. Unaligned controls put the cost on the controlling country's firms [crosignani2026securing-f3]. | Not applicable. | Nobody pays, and spillover-generating investment is under-provided (inference from the same studies). |
| **Productive competition vs subsidy race** | A subsidy-limitation agreement ended an allied race with no detectable tilt [irwin2004airbus-f2, draft]. Rivalry from a subsidised entrant cut wide-body margins from about 0.36 to 0.15, which benefited buyers [irwin2004airbus-f5, draft, descriptive]. Restraint cut transfers to mobile firms without moving them [mast2020race-f2, abstract-only]. | A new subsidy by China, the EU or the US was followed by a same-product subsidy from another within 12 months about 74% of the time [evenett2024return-f1, draft, descriptive]; this cannot be told apart from common targeting. Business stealing [barwick2025industrial-f2] (structural). Industry itself warns of overconcentration and oversupply [sia2024emerging-f3, draft]. Firms arbitrage toward simpler foreign subsidies [schmitz2025costs-f5, draft]. A measured welfare cost of a race exists only for shipbuilding. | The Indian cost gap did not narrow and exports did not rise [probst2020shortterm-f5] (descriptive). | Rivalry with a subsidised competitor: the German industry collapsed when Germany offered no supply-side or protective response [ergen2026industrial-f2, ergen2026industrial-f5] (descriptive/qualitative). |
| **Incentive compatibility** | **Not tested for industrial policy.** Defection pays early in the learning curve [barwick2025drive-f5] and stops paying later [barwick2025drive-f6] (structural). The largest economy gains most from acting alone on innovation [garciamacia2025industrial-f3] (modelled). ITA initiators showed no export gain yet the agreement held [gnutzmannmkrtchyan2018peeling-f3, draft], so participants may join for reasons other than export gains (inference). Commodity agreements and a 1986 market-share target failed without revision rules [gilbert1996international-f1, irwin1996trade-f1, both draft]. | Unilateral protection invites retaliation [fajgelbaum2020return-f2; flaaen2026disentangling-f3] (causal). | Not applicable. | Stable only if no one intervenes. The matching pattern [evenett2024return-f1, draft] suggests governments do intervene. |

### 10.3 What changes in the sub-claim verdicts (section 3)

- **H1 integration gains: reinforced.** Semiconductor learning spills across borders [goldberg2024industrial-f2]
  (structural). Trade diversification lowers volatility for most countries [caselli2020diversification-f1]
  (modelled). Firm-level diversification evidence is mixed, though: second sources did not protect French firms
  [lafrognejoussier2022supply-f2, draft], and redundant suppliers made links less sticky in India
  [khanna2022supply-f3, draft]. Integration is insurance on average, not for every firm or country.
- **H2 costs of independence: reinforced and broadened.** Causal or structural evidence now covers unilateral
  trade protection in solar, washers and the 2018 tariffs (IOP-027, IOP-029) and unilateral controls (IOP-031),
  in addition to the EV and shipbuilding subsidy cases. Two caveats remain: the subsidy-race *welfare* cost is still
  estimated only for shipbuilding and EVs, and much of the new causal evidence is about tariffs, not subsidies.
- **H3 coordination is cheaper: still untested.** New nearest evidence: the aircraft subsidy cap (associational,
  draft), local subsidy restraint (abstract-only, domestic), binding plurilateral commitment (causal, draft, tariffs)
  and the trusted-partner carve-out in screening (causal). None measures the cost of reaching a strategic outcome
  under coordination against an alternative. As before, the untested status is a gap, not a negative result.
- **H4 incentive compatibility: mixed, unchanged.** New evidence adds asymmetry *within* coordinated schemes (ITA,
  IPCEI) to the asymmetry of unilateral leakage.

### 10.4 Conclusions for the NEIS interoperability proposition (C14, with C13)

The proposition is that interoperable strategies **can** achieve comparable or superior strategic outcomes at
lower collective cost. That is an existence claim: it holds if there are nodes and instruments where it is true.
This section tests that claim and not the stronger claim that coordination is generally cheaper. The AIB analysis
also works at supply-chain-node level, so the relevant question is *where* coordination dominates, not whether it
does on average.

1. **Most robust result: self-sufficiency is the dominated regime.** Self-sufficiency is costliest in every
   comparison, from causal (India, Indonesia) to modelled (solar, renationalisation), and models show it adds no
   average resilience. This supports NEIS's rejection of broad self-sufficiency (C04, C13). The resilience half of
   this evidence is modelled, covers accidental rather than coercive shocks, and does not cover allied-only supply.
2. **Unilateral intervention has measured costs and leaks.** The leaks show up as subsidy benefits reaching
   partners, sourcing diverted to third countries, and controls routed around through allies. This is the strongest
   empirical support for the premise behind interoperability (H2). It establishes that independence is costly. It
   does not establish that coordination is cheaper.
3. **On the strategic-outcome half, the proposition is partly supported for denial instruments.** For export
   controls, and plausibly investment screening, coordination looks close to a prerequisite for the strategic
   outcome. A unilateral version leaks (causal), and the aligned version bites (qualitative, draft). This is
   "comparable or superior outcome", not "lower cost": no study prices it.
4. **The cost half is untested everywhere.** No study measures the fiscal or economic cost of a coordinated
   industrial strategy against unilateral or open-market alternatives. The two pieces of evidence that coordination
   can cut fiscal transfers (aircraft caps, local subsidy restraint) are draft or abstract-only, and the local one is
   domestic, where a common sovereign enforces restraint.
5. **Open markets are the hardest benchmark for NEIS to beat on cost and the easiest to beat on spillover
   provision.** Learning spillovers mean open markets under-provide support, and the German solar case shows a
   home industry lost under an open stance in a subsidised price war. No study measures the strategic cost of open
   markets under coercion. NEIS should state that interoperability is justified *relative to open markets* only at
   nodes where (a) inputs are hard to diversify (China supplies over 60% of world exports
   [lafrognejoussier2022supply-f4, draft]), (b) learning spills across borders, or (c) the instrument is a denial
   instrument. Those are the node attributes the AIB already scores; the evidence supports using them as the
   conditions for coordination.
6. **Coordination is not self-enforcing.** Gains are asymmetric under unilateral policy (26% to 93% retention) and
   within coordinated schemes (ITA, IPCEI). Defection pays early in learning curves. Coordinated schemes without
   revision rules have failed. Suggested confidence for C14 stays **low**: one causal strategic-outcome mechanism, and
   no cost evidence. C13 stays **low**: the evidence is against self-sufficiency, not for allied-only specialisation
   over open trade.

**Suggested formulation for review.** "At nodes where inputs are hard to diversify, learning spills across
borders, or policy aims to deny access, uncoordinated national policies leak or impose costs on partners, and
national self-sufficiency is the costliest option studied. Coordinated allied measures can achieve strategic
outcomes that unilateral ones do not, at least for export controls. Whether they do so at lower collective cost has
not been measured."

### 10.5 Implications for AIB Sectoral Compacts

These are evidence-conditioned design questions, not validated rules.

| Implication | Evidence | Strength |
|---|---|---|
| Specify each compact's counterfactual per node: open market and unilateral action, not only "no compact". The AIB coordination dividend is a model output and should not be presented as evidence. | Section 6 item 11; 10.4 point 5 | Methodological |
| State who pays and who gains per node. Gains have been asymmetric in every measured case, and no burden-sharing mechanism has been evaluated. | [barwick2025drive-f4]; [gnutzmannmkrtchyan2018peeling-f3, draft]; [schmitz2025costs-f2, draft] | Structural plus draft; the mechanism is a gap |
| Give the coordinating body resources or binding commitments. A coordinator controlling about 10% of funds could not steer national spending toward a shared target. | [eca2025eu-f1, eca2025eu-f4] | Audit, one case |
| Do not rely on exclusion alone to route supply to allies. Replacement of China came from cost-competitive, China-integrated countries, not aligned ones. | [freund2024us-f3, freund2024us-f4, draft] | Associational |
| Trusted-partner carve-outs change who is deterred (screening); open origin and recognition rules avoid diversion. | [eichenauer2024mild-f4]; [chen2008regionalism-f4]; [conconi2018final-f2, draft] | Causal (screening); associational |
| Consider subsidy notification or restraint clauses in SC-SEMIS and SC-BATTERIES, where matching and duplicated capacity are reported. Evidence that restraint saves money is weak. | [evenett2024return-f1, draft]; [sia2024emerging-f3, draft]; [irwin2004airbus-f1, draft]; [mast2020race-f2, abstract-only] | Weak |
| SC-MAGNETS and SC-BATTERIES: a unilateral single-firm price floor shifts the dominant supplier's price leverage onto one budget. Pooled price insurance or joint stockpiles are untested proposals and should come with evaluation. | [deese2026concentrating-f4, deese2026concentrating-f5, draft] | Modelled and argument |
| Expect compacts to be most valuable and least stable early in learning curves, when defection pays. | [barwick2025drive-f5, barwick2025drive-f6] | Structural, one sector |
| Include adjustment and revision rules. Joint arrangements without them failed. | [gilbert1996international-f1, irwin1996trade-f1, both draft] | Historical cases |

### 10.6 Gaps and verification priorities for this section

Gaps: (1) any cost-of-outcome comparison of coordinated vs unilateral industrial strategy, at any node;
(2) burden-sharing and side-payment mechanisms; (3) coercion-specific resilience of allied vs open sourcing;
(4) within-country distribution under coordination; (5) the R1 vs R3 comparison (allied-only vs national supply). Leads
outside the corpus, not extracted: Lashkaripour and Lugovskyy (2023); Head, Mayer and Melitz (2024); the
Airbus-Boeing WTO disputes after 1992; the China-shock incidence literature.

Findings that carry a conclusion above and most need a researcher check (source locations from the extraction):

| Finding | Status | Why it matters | Where to check |
|---|---|---|---|
| irwin2004airbus-f1, -f3 | draft | Only case of allies capping subsidies to each other | Section 3.1, Table 5a cols 1-4, pp. 236-238 |
| mast2020race-f2 | abstract-only | Only estimate that subsidy restraint saves money without moving firms | Obtain full text; abstract reports 30% |
| gnutzmannmkrtchyan2018peeling-f1, -f3 | draft | Binding commitment beyond unilateral cuts; initiators' gains | Section 6.3-6.4, Table 2, p. 270 |
| eichenauer2024mild-f4 | source_checked | Trusted-partner carve-out in screening | Table 7, p. 37; text p. 36 |
| freund2024us-f4 | draft | Alignment did not route supply to allies | Section 4, Table 2 cols 4-6, p. 7 |
| evenett2024return-f1 | draft | Subsidy-matching rate | Table 1, p. 6; footnote 1 |
| lafrognejoussier2022supply-f2, -f4 | draft | Diversification did not protect; concentrated inputs did harm | Section 4.1, Figs 4-6, pp. 186-190 |
| caselli2020diversification-f2 | draft | Open-market insurance | Section V, Tables 1-2, pp. 35-39 |
| deese2026concentrating-f1, -f4 | draft | Critical-minerals unilateral cost | pp. 5, 9-12 |
| schmitz2025costs-f2 | draft | Distribution within a coordinated scheme | pp. 345-346, Figure 3 |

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
| amiti2019impact | Amiti et al. (2019) | Difference-in-differences | Open access |
| bartelme2025textbook | Bartelme et al. (2025) | Structural model | Open access |
| bown2020united | Bown (2020) | Institutional case study | Open access |
| carvalho2021supply | Carvalho et al. (2021) | Natural experiment | Working paper read |
| caselli2020diversification | Caselli et al. (2020) | General equilibrium model | Working paper read |
| deese2026concentrating | Deese et al. (2026) | Project finance model | Open access |
| eca2025eu | European Court of Auditors (2025) | Government audit evaluation | Open access |
| eichenauer2024mild | Eichenauer and Wang (2024) | Difference-in-differences | Working paper read |
| ergen2026industrial | Ergen (2026) | Institutional case study | Open access |
| evenett2024return | Evenett et al. (2024) | Descriptive statistics | Working paper read |
| flaaen2020production | Flaaen et al. (2020) | Difference-in-differences | Working paper read |
| freund2024us | Freund et al. (2024) | Difference-in-differences | Licensed copy read |
| gnutzmannmkrtchyan2018peeling | Gnutzmann-Mkrtchyan and Henn (2018) | Natural experiment | Licensed copy read |
| goldberg2024industrial | Goldberg et al. (2024) | Structural model | Working paper read |
| gorg2004much | Gorg and Greenaway (2004) | Literature review | Working paper read |
| irwin2000did | Irwin (2000) | Structural model | Abstract only |
| irwin2004airbus | Irwin and Pavcnik (2004) | Structural model | Licensed copy read |
| juhasz2018temporary | Juhasz (2018) | Natural experiment | Open access |
| kee2025nickel | Kee and Xie (2025) | Difference-in-differences | Open access |
| khanna2022supply | Khanna et al. (2022) | Event study | Working paper read |
| lafrognejoussier2022supply | Lafrogne-Joussier et al. (2022) | Difference-in-differences | Open access |
| lewis2007fostering | Lewis and Wiser (2007) | Historical comparative | Working paper read |
| liu2026export | Liu et al. (2026) | Difference-in-differences | Abstract only |
| mast2020race | Mast (2020) | Structural model | Paywalled; abstract-level findings |
| negrine2025chips | Negrine et al. (2025) | Institutional case study | Working paper read |
| oecd2025how | OECD (2025) | Descriptive statistics | Open access |
| probst2020shortterm | Probst et al. (2020) | Natural experiment | Open access |
| schmitz2025costs | Schmitz et al. (2025) | Institutional case study | Open access |
| wang2026incidence | Wang and Houde (2026) | Structural model | Working paper read |

Rows below wang2013economic were added 2026-12-12 for section 10.
