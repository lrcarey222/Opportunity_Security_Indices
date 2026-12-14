# Conditional design guidance for NEIS

**Status: AI-provisional; not researcher-verified.** NEIS Industrial Policy Evidence Base, 2026-12-12, written after
extraction wave 5 (235 studies, 965 findings, 496 estimates). Nothing here is researcher-verified, no parameter is
approved for model calibration, and nothing should be cited externally as an NEIS conclusion until a named researcher
has checked the cited findings.

## 0. How to read this

**Question answered.** For each instrument family: which instruments moved outcomes against which constraint, under
which conditions, with which complements, and at what cost. It ranks no instrument in general. The answer is always
conditional on the binding constraint at a supply-chain node, which is how AIB and IPS already frame the choice.
Strategic significance already carries the public-policy rationale. This document therefore asks only whether an
instrument relieves the constraint, not whether intervention is justified.

**Attribution rule.** Instrument claims use only findings credited to that instrument (`single` or `primary`
attribution in `outputs/evidence_base/evidence_map.csv` and `instrument_outcome_synthesis.csv`). Findings about
multi-instrument cases are reported in section 4 as evidence about bundles. They are never apportioned to components.
Of 965 findings, 465 are credited to a single instrument. The rest are package, context or theory findings.

**Markers.** `[id]` = source_checked (an AI second pass checked it against the source). `[id†]` = draft_extraction,
never checked. `[id‡]` = read from an abstract only (Choi and Levchenko 2025 counts as abstract-level). Evidence
classes: QE = causal quasi-experimental, ST = causal structural, AS = associational, DS = descriptive, MD = modelled,
TH = theory, QL = qualitative, SY = synthesis.

**Evidence-strength scale used below.**
- *Moderate*: at least one source-checked causal study (QE/ST) in a relevant setting, and no well-identified contrary result.
- *Low*: a single causal study, causal results only in draft, or consistent associational or modelled evidence.
- *Very low*: descriptive, qualitative or audit evidence, or theory, from one or two cases.
- *Untested*: no credited finding in the corpus. This means the corpus is silent. It is **not** evidence that the instrument fails.

**Activity is not competitiveness.** Most credited findings measure activity: investment, capacity, jobs, deployment.
Few measure productivity, cost convergence or welfare. Where they do, the productivity result is often null even
when activity rose [criscuolo2019causal-f4; cerqua2014subsidies-f2‡; lagedesousa2018relaxing-f2†;
martin2011public-f2]. The guidance keeps the two apart throughout.

---

## 1. Prerequisites, complementarities and untested combinations

Curated records: `data/evidence_base/curated/policy_interactions.yml` (INT-) and `sequencing.yml` (SEQ-).

### 1.1 Necessary prerequisites (the instrument cannot work without X)

These records rest on failure cases in which the prerequisite was absent. None is a controlled comparison.

| Instrument | Prerequisite | Evidence | Strength |
|---|---|---|---|
| Generation/deployment credits (PTC/ITC) | Grid connection: transmission headroom, predictable upgrade costs, transformer supply | Projects assigned network-upgrade costs are 26 pp more likely to withdraw [johnston2026grid-f2†]; median request-to-operation time reached 61 months [rand2026queued-f2†]; transformer and switchgear prices nearly doubled since 2019 [cakirmelek2026investment-f4†] (INT-036, SEQ-022) | Low |
| Funded end assets (EV chargers) | Utility power at the site | NEVI produced 384 open ports in 3.5 years; transformers took up to two years [gao2025electric-f1; gao2025electric-f3] (SEQ-017) | Very low |
| FOAK demonstration grants | A durable revenue source for the output (carbon price, mandate, offtake, companion credit) | CCS coal demonstrations failed when carbon-market expectations collapsed [gao2021carbon-f5]; demonstrations came online as markets fell [nemet2018valley-f2†]; hydrogen hubs rested on 45V [doeoig2025regional-f4†] (INT-030, INT-031) | Low (CCS), very low (hubs) |
| Local-content rules | A large, predictable domestic market | Localisation worked in Spain and Quebec only alongside sizeable markets [lewis2007fostering-f4] (INT-032) | Very low |
| Capital grants for fabs | Skilled construction and fab labour | TSMC and Micron fab delays were attributed to worker shortages [crs2026semiconductor-f2†] (INT-035) | Very low |
| Loan guarantees for project finance | Bankable offtake | None of the 5 defaults had long-term offtake; no project with offtake defaulted [gao2015doe-f3†] (INT-012) | Very low (confounded with technology) |
| Domestic procurement preferences | Domestic supply that exists | BABA applied before inverter capacity existed led to reliance on waivers [barlow2024analysis-f3†] (SEQ-023) | Very low |
| Catch-up subsidies in semiconductors | Access to foreign technology | No non-US industry developed without it [goldberg2024industrial-f3] (SEQ-026) | Very low |

### 1.2 Demonstrated interactions (an estimated interaction effect)

The corpus contains **no estimated positive complementarity** in which two instruments together outperform the sum of
their parts. The interaction effects that have been estimated are negative or substitutive:
- A parallel, unconditioned credit undid the sourcing conditions on the main credit: leases rose 40-45 pp for
  ineligible EVs, and the loophole returned well under $1 of benefit per public dollar [allcott2024effects-f1;
  allcott2024effects-f5] (INT-026). Moderate.
- Adding a local-content requirement to solar auctions raised bids 5-6% per kWh [probst2020shortterm-f1] (INT-006).
  Moderate.
- Grant versus output credit as substitutes for the same cost gap: grant plants produced about 10% less
  [aldy2023investment-f1] (INT-007). Moderate for intensive-margin output. The published extension's extensive-margin
  result is abstract-only [aldy2023investment-f6‡].
- Rules of origin diverted input sourcing only where the downstream preference margin was positive
  [conconi2018final-f1; conconi2018final-f2†] (INT-022). Low.
- Input tariffs and retaliation offset output protection within the 2018 package [flaaen2026disentangling-f2;
  flaaen2026disentangling-f3]. The channels are additive, not an interaction term (INT-001). Moderate.
- A federal credit stacked on a binding state RPS showed no detectable price response [bistline2025inframarginal-f3]
  (INT-027). Low (associational).

### 1.3 Plausible but untested combinations

The following are mechanisms with some component evidence, but the joint effect has not been estimated:
- purchase subsidy plus charging network [li2017market-f3‡] (INT-013);
- R&D grants plus private VC [howell2017financing-f1; lerner1999government-f2‡] (INT-025);
- carbon price plus clean R&D, which is model-only [acemoglu2012environment-f3] (INT-009);
- stockpile plus supplier qualification (INT-016);
- promotion plus discipline [hausmann2003economic-f3] (INT-024);
- export ban plus open downstream markets (INT-037);
- AMC price top-up plus funded purchase commitments [bcg2015advance-f4†] (INT-040).

NEIS may design around these combinations but should label them as hypotheses.

---

## 2. Instrument families

### 2.1 Innovation

- **Small staged R&D grants (SBIR Phase 1 type).**
  - *Constraint:* `limited_access_to_finance` and `commercial_uncertainty` (IPS `high_capital_cost`,
    `technology_performance_risk`).
  - *Effects:* winning at the cutoff raised later VC by 9-10 pp, patents and revenue [howell2017financing-f1;
    howell2017financing-f2; howell2017financing-f3].
  - *Conditions:* effects are largest for young firms, immature technologies and periods of low VC. Phase 2 awards,
    though several times larger, showed no consistent effect [howell2017financing-f5]. Survival effects are null
    [howell2017financing-f4]. SBIR growth gains were confined to VC-active areas [lerner1999government-f2‡].
  - *Design:* open topics beat narrowly specified ones on adoption and VC [howell2025opening-f1†;
    howell2025opening-f3†]. Specified topics raised repeat SBIR winning [howell2025opening-f4†].
  - *Contrary evidence:* crowd-out of firm R&D appears in older selection-model work [wallsten2000effects-f1‡], and for
    large firms [lach2002subsidies-f5‡].
  - *Strength:* moderate (activity and finance outcomes). Untested for manufacturing scale-up.
- **Collaborative consortia.**
  - *Constraint:* `coordination_failure`.
  - *Effects:* consortia of technologically proximate firms, and those oriented to basic research, did better. Budget
    size did not matter [branstetter2002research-f3; branstetter2002research-f4; branstetter2002research-f6].
    SEMATECH members cut their own R&D intensity [irwin1996high-f1†].
  - *Strength:* low (associational).
- **Demonstration grants.**
  - *Evidence:* only audit evidence is credited [doeoig2013department-f1†; doeoig2013department-f4†]. Survival depended
    on revenue prerequisites (1.1). The public cost share was unrelated to outcomes [nemet2018valley-f3].
  - *Strength:* very low.
- **R&D tax incentives.** The corpus credits only the rationale: social returns are 2-3 times private returns
  [bloom2013identifying-f2]. The instrument's effect is untested here.

### 2.2 Capital investment and public finance

- **Capital grants and discretionary investment subsidies.**
  - *Constraint:* `high_upfront_capital` and `limited_access_to_finance`.
  - *Effects in lagging regions:* employment and investment rose: UK RSA raised area manufacturing employment about 10%
    per 10 pp of subsidy rate [criscuolo2019causal-f1]. East German GRW investment fell about 7% per 1 pp rate cut
    [siegloch2025spillover-f1†]. Productivity did not rise [criscuolo2019causal-f4; cerqua2014subsidies-f2‡].
  - *Conditions:* the effects came from small firms [criscuolo2019causal-f2†], in mature manufacturing with labour
    slack.
  - *Cost:* a few thousand pounds per job-year (RSA) [criscuolo2019causal-f5†]; about $15,000-28,000 per job (GRW)
    [siegloch2025spillover-f4†].
  - *Operating risk:* where the risk is operational, upfront grants underperform output support: about 10% less output
    and about 12% higher public cost per lifetime MWh than the PTC [aldy2023investment-f1; aldy2023investment-f3].
  - *Strength:* moderate for activity in lagging regions. Untested for frontier manufacturing.
  - *Delivery:* audits show weak oversight and missing metrics [doeoig2025grid-f2†; doeoig2012department-f2†].
- **Accelerated depreciation.**
  - *Constraint:* `high_cost_of_capital`.
  - *Effects:* investment rose 10-17% [zwick2017tax-f1]. Small and cash-poor firms responded about twice as strongly
    [zwick2017tax-f2].
  - *Condition:* firms without taxable income did not respond [zwick2017tax-f3†]. The incentive needs refundability or
    transferability to reach tax-loss firms (INT-008, theoretical).
  - *Strength:* moderate.
- **Loan guarantees and concessional loans.**
  - *Constraint:* `limited_access_to_finance`.
  - *Effects:* SBA guarantees added 3-4 jobs per $1m [brown2017finance-f1], at about $8,200-18,000 of net government
    cost per job [brown2017finance-f4]. Effects were smaller where local credit was plentiful [brown2017finance-f2].
  - *Contrary evidence:* in an Italian crisis-era guarantee, credit rose but investment did not, and bad debt rose
    [deblasio2018public-f1†; deblasio2018public-f3†; deblasio2018public-f4†]. BNDES repeat borrowers show no
    productivity gain [lagedesousa2018relaxing-f2†]. Allocation tracked political donations [lazzarini2015state-f4]
    and, in China's stimulus, state ownership [cong2019credit-f2†].
  - *DOE LPO:* 5 of 34 loans defaulted, with a lifetime subsidy cost of about $2.2bn [gao2015doe-f2]. Budget scoring
    understates risk relative to fair value [lucas2016credit-f2].
  - *Strength:* moderate (small-business finance). Very low for energy project finance.
- **Public venture capital.**
  - *Effects:* exits were better when government was a minority co-investor and worse when it was the majority
    [brander2015effects-f1; brander2015effects-f2].
  - *Condition:* no significant association in the US subsample [brander2015effects-f5†].
  - *Strength:* low (associational).
- **Firm-specific deals.**
  - *Constraint:* `coordination_failure`.
  - *Effects:* winning counties gained about 1,500 jobs in the targeted industry, with no countywide effect
    [slattery2020evaluating-f1; slattery2020evaluating-f2]. Incumbent TFP rose about 12% on average
    [greenstone2010identifying-f1]. But the case-level effects were negative in about 40% of openings
    [greenstone2010identifying-f4].
  - *Cost:* about $108,000 per promised job on average, ranging from $11,500 to $858,000 [slattery2020evaluating-f4].
    Inter-jurisdictional bidding raised the breaks without changing locations [mast2020race-f1‡; mast2020race-f2‡].
  - *Strength:* moderate (activity); mixed (spillovers).
- **Place-based bonuses (IRA energy communities).**
  - *Effects:* renewable capacity rose about 33% [balkir2026green-f1]. Netting out the pre-IRA pipeline cuts this by
    about two-thirds [balkir2026green-f3†]. Solar responded and wind did not [keuzenkamp2026effectiveness-f1;
    keuzenkamp2026effectiveness-f2].
  - *Cost:* about $5-11 per tCO2 for the bonus alone [keuzenkamp2026effectiveness-f6†]. In job terms it is high, at
    about $276,000 per additional solar vacancy [keuzenkamp2026effectiveness-f5].
  - *Strength:* moderate (deployment). These are deployment results, not manufacturing results.

### 2.3 Production and operating support

- **Output credits (PTC, 45X).**
  - *Constraint:* `operating_cost_disadvantage` and `limited_production_experience` (IPS `learning_curve_cost`).
  - *Evidence base:* the corpus has no post-hoc evaluation of 45X [crs2026section-f2†]. Evidence is indirect:
    - output conditioning raises output per unit of capacity [aldy2023investment-f1];
    - lapses cut wind additions sharply [barradale2010impact-f1†];
    - renewal uncertainty stalls PPAs [barradale2010impact-f2†];
    - about a third of wind subsidy was inframarginal [bistline2025inframarginal-f1].
  - *Condition design:* an emissions condition works only if it is enforceable. Hourly, deliverable, additional
    matching was the one tested rule that held, at about $0-1/kg [ricks2023minimizing-f2†; ricks2023minimizing-f6†].
  - *Strength:* low.
- **Feed-in tariffs.**
  - *Effects:* stable tariffs coincided with about 58-69% falls in the cost of capital [egli2018dynamic-f1†], and lower
    financing costs explain about 40% of the LCOE decline [egli2018dynamic-f3†]. Fixed prices lowered dominant firms'
    markups where those firms owned the renewables [fabra2023market-f1]. There was no association with innovation
    [bohringer2017impact-f2†].
  - *Cost:* abatement cost per tonne ran from several hundred to over €1,000 for early solar and about €54 for wind
    [abrell2019carbon-f1†; frondel2010economic-f2†].
  - *Strength:* low.
- **Contracts for difference.**
  - *Constraint:* `high_cost_of_capital` and `construction_risk`.
  - *Evidence:* only the Hinkley audit is credited. The strike price rises steeply with the required return
    [nao2017hinkley-f2†]. Bilateral negotiation without competition, on a first-of-a-kind design, raised expected
    top-ups [nao2017hinkley-f1†; nao2017hinkley-f3†].
  - *Strength:* very low.
- **Price floors.** Untested at instrument level. See 2.6.

### 2.4 Demand creation

- **Consumer purchase subsidies.**
  - *Constraint:* `demand_uncertainty` and `operating_cost_disadvantage`.
  - *Effects:* pass-through to buyers was close to full and demand is elastic [muehlegger2022subsidizing-f1;
    muehlegger2022subsidizing-f2]. Yet roughly 70-75% of buyers were inframarginal [xing2021what-f2†;
    allcott2024effects-f2†]. With learning, subsidies raise sales more and spill abroad: of the global gains from US EV
    subsidies, 49% stayed in the US and Canada and 28% went to Japanese and Korean battery suppliers
    [barwick2025drive-f3; barwick2025drive-f4].
  - *Cost:* $169,000 or more per manufacturing job, with about $1 of US benefit per public dollar
    [allcott2024effects-f3; allcott2024effects-f4]. That return does not survive a marginal cost of public funds of
    1.4 [allcott2024effects-f7†].
  - *Design:* income targeting raised additionality per dollar [xing2021what-f5†]. Attribute-based schedules beat
    notched ones [barwick2024attributebased-f2‡].
  - *Strength:* moderate.
- **Advance market commitments.**
  - *Constraint:* `demand_uncertainty` and `insufficient_scale`.
  - *Effects:* incumbents expanded capacity [bcg2015advance-f2†; dalberg2021gavi-f2†]. R&D was not accelerated
    [bcg2015advance-f1†], and price competition was weak [dalberg2021gavi-f3†].
  - *Conditions:* this works for late-stage, specifiable products sold to a single funded buyer (SEQ-028).
  - *Strength:* very low.
- **Auctions and procurement preferences.**
  - *Evidence:* auction objective sets are often incoherent [fleck2023achieving-f1†]. Procurement-preference outcomes
    depended on bureaucrat effectiveness [best2023individuals-f3†].
  - *Strength:* very low.

### 2.5 Trade and economic security

- **Tariffs.**
  - *Constraint:* `foreign_trade_distortion` (IPS `import_price_competition`).
  - *Effects:* China's share of tariffed US imports fell, but total imports barely did [freund2024us-f1†;
    freund2024us-f2†]. Replacement suppliers were integrated with China [freund2024us-f3†].
  - *Downstream costs:* tariffs raise costs downstream, for example for GOES, laminations and transformers
    [bis2021effect-f1†; bis2021effect-f2†].
  - *Historical case:* temporary blockade protection built persistent capacity where the prerequisites were widespread
    [juhasz2018temporary-f1; juhasz2018temporary-f2]. The income effects faded over the long run
    [juhasz2018temporary-f4].
  - *Strength:* low (modern direct effects); moderate (historical infant industry).
- **Safeguards and anti-dumping.**
  - *Country-specific duties:* these shifted imports to new origins [flaaen2020production-f1†].
  - *Washer safeguard:* this raised prices 11-12% [flaaen2020production-f3†], at about $817,000 per job
    [flaaen2020production-f5†].
  - *Strength:* low.
- **Input-tariff liberalisation.** Cutting input tariffs raised plant productivity, mainly among importers
  [amiti2007trade-f1]. Moderate. This is the converse caution for upstream protection.
- **Local-content requirements.**
  - *Cost:* a 5-6% bid premium, equal to about $69-88m per GW [probst2020shortterm-f1; probst2020shortterm-f2].
    Exports and the cost gap did not change [probst2020shortterm-f5].
  - *China's battery whitelist:* this paid domestically during steep learning [barwick2025drive-f5]. Applied
    2021-2024, it would have lost money [barwick2025drive-f6].
  - *Design:* cost-share scoring rewards modules over critical parts [barlow2024analysis-f2†].
  - *Strength:* moderate (cost); low (capabilities).
- **Rules of origin.**
  - *Effects:* they divert sourcing [conconi2018final-f1], but only under a positive preference margin
    [conconi2018final-f2†]. Raising the requirement can reduce use of the preference [head2024laffer-f2†].
  - *Strength:* moderate (diversion).
- **Export controls.**
  - *Constraint:* external constraints and `concentrated_upstream_supply`.
  - *Effects on US suppliers:* they lost Chinese customers without replacement and suffered a 2.5% abnormal return
    [crosignani2026securing-f1; crosignani2026securing-f2; crosignani2026securing-f3]. Targets replaced them with
    domestic suppliers [crosignani2026securing-f5].
  - *Unilateral controls:* these leaked through third-country fabs [bown2020united-f1†].
  - *Strength:* moderate (costs to the controller's suppliers); untested (security benefit).
- **Investment screening.** Inbound M&A fell 12-16% [eichenauer2024mild-f1], only temporarily
  [eichenauer2024mild-f2†], and deals shifted from minority to majority stakes [eichenauer2024mild-f3]. Moderate for
  deal flow.

### 2.6 Critical minerals (cross-family)

- **Instrument-level evidence is thin.**
  - *Stockpiles:* the evidence is audit-based. DOD shortfalls rose from 37 to 99 materials [gao2024national-f1]. The
    need was $18.5bn against $218.5m appropriated [gao2024national-f2†], and there were no release criteria
    [gao2024national-f3†]. Modelled state purchases raise prices and draw in illegal supply
    [brown2018simulating-f1‡]. Very low.
  - *Diversification subsidies:* the evidence is theory only [grossman2023supply-f1†; grossman2023supply-f2].
- **Producer-side lessons.**
  - China's 2010-11 curbs spurred non-Chinese mine openings that did not survive the price collapse
    [mancheri2019effect-f1]. Smuggling surged [mancheri2019effect-f2]. Licensing replaced quotas after the WTO ruling
    [mancheri2019effect-f5†].
  - Indonesia's nickel ban raised downstream domestic value added but shrank firms [kee2025nickel-f1; kee2025nickel-f2].
    Downstream firms still import [kee2025nickel-f4].
  - The binding constraint is `commodity_price_volatility` driven by a dominant producer that can reverse policy
    (SEQ-027). Capacity support without downside price protection did not survive.
- **Price floors and offtake: package evidence only.**
  - The MP Materials package has a modelled NPV of about $1.5bn, mostly from the price floor [deese2026concentrating-f1†].
    That is about 90% of capex [deese2026concentrating-f3†].
  - Historical commodity agreements collapsed when floors could not be revised [gilbert1996international-f1†]. They did
    not clearly reduce variability [gilbert1996international-f3†].
  - Design proposals (competitive strike prices, volume caps, milestones) are untested
    [deese2026concentrating-f5†].
- **Verdict.** The constraint is well evidenced. Whether a price floor or offtake relieves it is untested.

### 2.7 Infrastructure and ecosystems

- **Shared electricity and transport infrastructure.** No manufacturing-specific credited evidence exists.
  - *Bundle:* TVA power and transport raised manufacturing employment for decades [kline2014local-f1], with gains of
    about 0.3% in national manufacturing productivity [kline2014local-f5]. Its non-agglomerating gains reversed when
    transfers ended [kline2014local-f2].
  - *Transmission:* generators in areas with high RTEP spending were 8-11 pp less likely to face high
    upgrade costs [johnston2026grid-f4†].
  - *Strength:* low (bundle); untested (instrument).
- **Cluster coordination.** French LPS did not reverse firms' TFP decline [martin2011public-f2] and targeted declining
  firms [martin2011public-f1]. Low.
- **Supplier development.** Supplier sales rose about 16% after one year, but exporting did not change
  [arraiz2013supplier-f1†; arraiz2013supplier-f4†]. Low.
- **Workforce.** Training effects are small in the first year and grow later [card2018what-f2†]. Sector-focused
  programmes show large earnings gains in RCTs [katz2022why-f1‡]. Low for manufacturing workforce constraints
  specifically.

### 2.8 International coordination

- **Plurilateral agreements.** Binding tariff elimination under the ITA raised trade for passive signatories but not
  for initiators [gnutzmannmkrtchyan2018peeling-f1†; gnutzmannmkrtchyan2018peeling-f3†]. Low.
- **Mutual recognition.** Open MRAs raised imports from members and outsiders alike. Restrictive rules of origin
  reversed this for outsiders [chen2008regionalism-f4; chen2008regionalism-f3]. Low.
- **Coordinated public finance (IPCEI).**
  - *Effects:* approval was slow [schmitz2025costs-f1†], participation favoured high-capacity states
    [schmitz2025costs-f2†], and firms shifted to simpler national routes [schmitz2025costs-f5†].
  - *Strength:* very low. It is still the only direct evidence on burden-sharing design.
- **Subsidy-discipline agreements.** The Airbus-Boeing agreement had no detectable differential price effect
  [irwin2004airbus-f2†]. Low.
- **Unilateral subsidies have international incidence.** Part of the gains leak abroad [barwick2025drive-f4].
  China's shipbuilding expansion came about 70% from business stealing from Japan and Korea
  [barwick2025industrial-f2]. This is the clearest corpus evidence that uncoordinated support is zero-sum among
  allies.

---

## 3. Costs: what the corpus can say per unit

Cost per unit is comparable only within an outcome, horizon and counterfactual. These numbers span different
settings. Do not rank instruments by them.

- **Per job, small-firm and lagging-region programmes:**
  - SBA guarantees: $8,200-18,000 [brown2017finance-f4].
  - GRW: $15,000-28,000 [siegloch2025spillover-f4†].
  - RSA: a few thousand pounds per year [criscuolo2019causal-f5†].
- **Per job, large and firm-specific programmes:**
  - Mean discretionary deal: $108,000 [slattery2020evaluating-f4].
  - CHIPS grants: about $136,000 per job-year; $280,000 including the tax credit (bundle) [wu2026where-f4].
  - EV credits: $169,000 or more per manufacturing job [allcott2024effects-f3].
  - Washer safeguard: about $817,000 [flaaen2020production-f5†].
- **Per tonne of CO2:**
  - Energy-community bonus: $5-11 [keuzenkamp2026effectiveness-f6†].
  - Early solar FiT: several hundred to over €1,000 [abrell2019carbon-f1†].
  - IRA credits: $224-535 (bundle) [fisher2025budgetary-f3‡].
- **Per unit of output:**
  - LCR auctions: $69-88m per GW [probst2020shortterm-f2].
  - 1603 grant versus PTC: about +12% per MWh [aldy2023investment-f3].
- **Economic cost beyond the budget:**
  - inframarginal payments: 28-72% of modelled power investment would occur anyway (bundle)
    [bistline2025inframarginal-f4];
  - downstream input-cost pass-through [flaaen2026disentangling-f5];
  - wage capitalisation that erodes incumbents' profits [greenstone2010identifying-f3].

---

## 4. Package evidence: what bundles did

These results are about bundles. They do not say which component worked.

- **Korea HCI (credit, tax, trade and entry tools; temporary).**
  - *Activity and competitiveness:* output, employment, RCA and export share rose, and labour productivity rose 14-17%
    [lane2025manufacturing-f1; lane2025manufacturing-f2; lane2025manufacturing-f3]. Downstream users gained
    [lane2025manufacturing-f5].
  - *Productivity:* plant-level weighted TFP did not differ [kim2021plantlevel-f3]. Subsidised firms grew for decades
    [choi2025longterm-f1‡].
  - *Reading:* this is the strongest corpus evidence that a temporary, export-disciplined package can build
    competitiveness. It comes with a capability and discipline context the US does not replicate.
- **China shipbuilding (production, investment and entry subsidies).**
  - *Activity:* investment rose about 140% and world share more than 40% [barwick2025industrial-f1].
  - *Returns:* profit gains equalled about 18% of outlays [barwick2025industrial-f3]. Entry subsidies were wasteful
    [barwick2025industrial-f4]. Counter-cyclical, targeted support doubled the return [barwick2025industrial-f5†].
    There was no learning-by-doing [barwick2025industrial-f6].
- **CHIPS (grants plus tax credit).**
  - Semiconductor employment rose from Senate passage onward [erten2025employment-f1†]. There was no detectable
    countywide effect [erten2025employment-f4†].
  - Awards cover a median 14.2% of capex [gao2025semiconductors-f2†].
- **TVA and Empowerment Zones.**
  - TVA: see 2.7.
  - EZ: zone employment rose 12-21%, with deadweight of about 13% of the employment credit's cost
    [busso2013assessing-f1; busso2013assessing-f4].
- **German solar (demand subsidies plus manufacturing grants).**
  - Demand subsidies induced global cost reductions [gerarden2023demanding-f2], mostly benefiting adoption abroad
    [gerarden2023demanding-f3†].
  - Domestic manufacturers failed in waves with no supply-side response [ergen2026industrial-f2;
    ergen2026industrial-f5]. Demand creation alone did not secure domestic manufacturing.
- **2018 US tariffs.** Output protection gains were offset by input-cost and retaliation losses
  [flaaen2026disentangling-f1; flaaen2026disentangling-f2; flaaen2026disentangling-f3]. There was no net
  industrial-production effect [flaaen2026disentangling-f4].
- **Political durability.**
  - Most IRA credits were terminated or restricted within three years [jct2025estimated-f1].
  - Electoral returns to investment are contested: [morton2026electoral-f1†] against
    [muller2025big-f1†; miao2026green-f1†].

---

## 5. Design rules and their evidence strength

1. **Target the binding constraint, and verify that it binds.** Moderate.
   - Additionality is consistently higher where the constraint binds: scarce local credit [brown2017finance-f2],
     tight financing [heiland2021export-f2†], small or cash-poor firms [zwick2017tax-f2; criscuolo2019causal-f2†],
     young firms and immature technologies [howell2017financing-f1].
   - Uniform support paid where the constraint did not bind is largely inframarginal [bistline2025inframarginal-f1;
     xing2021what-f2†].
   - Spending on the bottleneck can beat spending on the end product [li2017market-f3‡].
   - In NEIS terms, the AIB node-level constraint, not the technology, should select the instrument.
2. **Condition on the outcome you want, and close parallel channels.** Moderate for channel closure, low otherwise.
   - Output conditioning beat upfront capital where the risk was operational [aldy2023investment-f1].
   - An unconditioned parallel credit undid the conditions [allcott2024effects-f1].
   - An unconditioned tax cut produced payouts, not investment [yagan2015capital-f3†].
   - Conditions work only if they are enforceable [ricks2023minimizing-f1†].
   - Upside-sharing and milestones in CHIPS exist but have not been evaluated [gao2025semiconductors-f3†]. Untested.
3. **Make support temporary but credible.** Low-moderate.
   - Temporary support persisted where there were agglomeration or learning economies
     [juhasz2018temporary-f2; lane2025manufacturing-f2 (bundle)]. It did not persist otherwise
     [kline2014local-f2].
   - On-off lapses destroyed value [barradale2010impact-f1†; lewis2007fostering-f2]. Stable terms lowered the cost of
     capital [egli2018dynamic-f1†].
   - Pre-announced phase-down schedules reconcile the two (SEQ-020). This is untested as a design.
   - Durability is itself uncertain [jct2025estimated-f1].
4. **Preserve competition.** Low-moderate.
   - Dispersed, competition-preserving allocation is associated with higher TFP [aghion2015industrial-f1].
   - Entry subsidies fragmented industry [barwick2025industrial-f4].
   - Bilateral negotiation raised costs [nao2017hinkley-f3†].
   - Discretionary allocation invites capture [lazzarini2015state-f4]. Small amounts of capture erase modelled gains
     [garciamacia2025industrial-f2].
   - Jurisdictional bidding wastes money [mast2020race-f2‡].
5. **Match cash-flow timing to the recipient.** Low.
   - Non-refundable deductions missed tax-loss firms [zwick2017tax-f3†].
   - Counter-cyclical support earned higher returns [barwick2025industrial-f5†]. Public VC is less harmful in cold
     markets [brander2015effects-f3].
   - Point-of-sale transfer of the EV credit was widely used once available [tigta2025inflation-f2†]. The
     additionality of transferability and elective pay is untested.
6. **Share risk, do not absorb it.** Low.
   - Minority public stakes are associated with better outcomes [brander2015effects-f1].
   - High guarantee shares coincide with more bad debt [deblasio2018public-f3†].
   - Budget scoring hides market risk [lucas2016credit-f2].
7. **Fit ambition to delivery capacity.** Very low for effects; strong descriptive pattern.
   - Programmes launched without metrics, staff or release rules underdelivered [doeoig2025grid-f2†;
     gao2025electric-f2; gao2024national-f3†; gao2020opportunity-f1†].
   - Procurement outcomes varied with bureaucrat effectiveness [best2023individuals-f3†].

---

## 6. Summary table

Strength codes: M moderate, L low, VL very low, U untested. Activity outcomes unless stated.

| Instrument | Constraint (barrier / IPS) | Conditions where it worked | Prerequisite (P) / complement (C) | Strength | Key findings |
|---|---|---|---|---|---|
| Staged R&D grant (Phase 1) | limited_access_to_finance / high_capital_cost | Young firms, immature tech, low-VC periods, open topics | C (untested): private VC | M | howell2017financing-f1, -f5; howell2025opening-f1† |
| Research consortium | coordination_failure | Tech-proximate members, basic orientation | - | L | branstetter2002research-f3, -f4; irwin1996high-f1† |
| Demonstration grant | technical_uncertainty / technology_performance_risk | - | P: durable revenue for output | VL | gao2021carbon-f5; nemet2018valley-f3 |
| Capital grant | high_upfront_capital / high_capital_cost | Lagging regions, small firms, labour slack; not productivity | P: skilled labour | M (activity), U (frontier) | criscuolo2019causal-f1, -f4; aldy2023investment-f1 |
| Accelerated depreciation | high_cost_of_capital | Small, cash-poor, taxable firms | P: refundability for tax-loss firms | M | zwick2017tax-f1, -f2, -f3† |
| Loan guarantee | limited_access_to_finance | Scarce local credit; small firms | P (VL): offtake for project finance | M (SME), VL (energy) | brown2017finance-f1, -f2; deblasio2018public-f4†; gao2015doe-f3† |
| Public VC | limited_access_to_finance | Minority stake, private co-investors, cold markets | - | L | brander2015effects-f1, -f2, -f5† |
| Firm-specific deal | coordination_failure / first_mover_coordination | Large plants; spillovers via worker and technology flows | - | M (jobs), mixed (spillovers) | slattery2020evaluating-f1, -f4; greenstone2010identifying-f4 |
| Place-based bonus | infrastructure_constraint (deployment) | Solar yes, wind no; pipeline adjustment needed | - | M (deployment) | balkir2026green-f1, -f3†; keuzenkamp2026effectiveness-f2 |
| Output credit (PTC/45X) | operating_cost_disadvantage / learning_curve_cost | Stable renewal; enforceable conditions | P: grid connection | L | aldy2023investment-f1; barradale2010impact-f1†; crs2026section-f2† |
| Feed-in tariff | high_cost_of_capital | Stable, non-retroactive terms | Conflict: uniform tariff + socialised grid cost (INT-029) | L | egli2018dynamic-f1†; abrell2019carbon-f1† |
| CfD | high_cost_of_capital, construction_risk | Competitive allocation (untested in corpus) | - | VL | nao2017hinkley-f2†, -f3† |
| Price floor / offtake (minerals) | commodity_price_volatility / price_volatility_forward_markets | Revisable floors (historical lesson) | - | U (package only) | deese2026concentrating-f1†; gilbert1996international-f1† |
| Consumer subsidy | demand_uncertainty / demand_creation | Income-targeted; steep learning | C (untested): charging; conflict: unconditioned parallel credit | M | muehlegger2022subsidizing-f2; allcott2024effects-f1, -f3; xing2021what-f2† |
| AMC | demand_uncertainty, insufficient_scale | Late-stage, specifiable products, single funded buyer | C (untested): purchase co-financing | VL | bcg2015advance-f1†, -f2† |
| Tariff | foreign_trade_distortion / import_price_competition | Temporary, widespread prerequisites (historical) | Conflict: downstream users (INT-002) | L (modern), M (historical) | freund2024us-f2†; juhasz2018temporary-f2; bis2021effect-f2† |
| Local content | insufficient_scale / learning_curve_cost | Steep learning, large demand | P: large domestic market | M (cost), L (capability) | probst2020shortterm-f1, -f5; barwick2025drive-f6 |
| Rules of origin | concentrated_upstream_supply / import_dependence | Positive preference margin | - | M (diversion) | conconi2018final-f1, -f2† |
| Export control | external constraints | Allied alignment (untested) | - | M (supplier cost), U (security) | crosignani2026securing-f2, -f5; bown2020united-f1† |
| Investment screening | foreign_trade_distortion | Effect fades as regime known | - | M (deal flow) | eichenauer2024mild-f1, -f3 |
| Strategic stockpile | concentrated_upstream_supply / import_dependence | Release rules, data | C (untested): supplier qualification | VL | gao2024national-f1, -f3† |
| Shared infrastructure | infrastructure_constraint / network_coordination | Agglomerating sectors (bundle) | - | L (bundle), U (instrument) | kline2014local-f1, -f2; johnston2026grid-f4† |
| Workforce/supplier development | workforce_capability_gap, weak_supplier_ecosystem | Sector focus; effects grow after a year | Prerequisite for capital grants | L | card2018what-f2†; arraiz2013supplier-f1† |
| Plurilateral/MRA | coordination_failure, supplier_qualification_cost | Open (non-exclusive) design; passive joiners | - | L | chen2008regionalism-f4; gnutzmannmkrtchyan2018peeling-f1† |
| Coordinated public finance (IPCEI) | coordination_failure | Fast approval (not observed) | - | VL | schmitz2025costs-f1†, -f5† |

**For the Portfolio Allocation Model.** None of the cost or effect numbers above is approved for calibration. Use them
only as provisional ranges until a named researcher verifies the source locations through the review queue.
