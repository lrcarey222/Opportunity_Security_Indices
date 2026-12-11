# Instrument effectiveness review (brief sections 14, 17, 19, 23)

**Status: AI-provisional; not researcher-verified.** NEIS Industrial Policy Evidence Base v0.1.0, 2026-12-09; updated 2026-12-10 after extraction waves 2-3 (section 9). Written by
an AI pass over the compiled corpus. No statement here has been checked by a NEIS researcher, and no part of it should
be cited externally as an NEIS conclusion until it has been.

## 0. How to read this document

**What it is.** A reading of what the 0.1.0 corpus (57 studies, 242 findings, 116 effect estimates) says about which
instruments changed what, for whom, and at what cost. It is meant to *test* claims, including NEIS's own (the claim
registry C01-C14), and it says so when the corpus contradicts a claim or cannot speak to it.

**What it is not.** A systematic review. The corpus is a purposive seed corpus, so absence of evidence here often
means absence from the corpus, not absence from the literature. It ranks no instruments in general.

**Citations.** Every substantive statement cites finding ids in brackets with the study in author-year form. Two
Barwick et al. 2025 studies are distinguished as *Barwick et al. 2025 (batteries)* = `barwick2025drive` and
*Barwick et al. 2025 (shipbuilding)* = `barwick2025industrial`.

**Verification markers.** Unmarked finding ids are `source_checked` (an independent AI pass checked them against the
source; still not researcher-verified). `(draft)` = `draft_extraction`, never checked against the source. `(abstract)` =
`abstract_reviewed`, read from an abstract only. Studies whose full text was not read: Choi & Levchenko 2025,
Coe & Helpman 1995, Gholz & Hughes 2021, Juhász & Lane 2024, Kremer et al. 2020, Lerner 1999, Li et al. 2017, Lovering
et al. 2016, Rotunno & Ruta 2024, Wallsten 2000. Choi & Levchenko 2025 findings are marked source_checked but were
checked against the abstract and CEPR revision only; treat them as abstract-level.

**Evidence classes** (from `causal_designation`): QE = causal quasi-experimental (DiD, IV, RD, natural experiment);
ST = causal structural (estimated model counterfactual); AS = associational; DS = descriptive; MD = modelled or
calibrated; TH = theory; QL = qualitative; SY = review/synthesis. A finding is about **activity** (investment, capacity,
output, jobs) or about **productivity, competitiveness or welfare**; this document keeps them apart, and it keeps apart
**policy presence/fit**, **effectiveness** (did the outcome move), **additionality** (was the activity extra) and **net
benefit** (did benefits exceed costs). It also separates a **private barrier** (what stops a firm) from a **public
rationale** (why society should pay to remove it).

**The synthesis categories and two artefacts you must know about.** `instrument_outcome_synthesis.csv` and
`evidence_map.csv` assign one of supported / conditional / mixed / null / adverse / theoretical_only to each
instrument x outcome-category and instrument x barrier cell by counting findings. Two properties of that engine
matter when reading the categories quoted below:

1. **Every finding of a policy case is attributed to every instrument tagged on that case.** Comparative and package
   findings therefore leak across instruments. Example: Aldy et al. 2023 compares the Section 1603 grant with the PTC;
   its finding that grant-funded wind farms produce less [aldy2023investment-f1, aldy2023investment-f2] is filed as
   *adverse* under **both** `capital_grant` and `production_tax_credit`, so the synthesis shows
   `production_tax_credit x industrial = adverse` when the study's result favours the PTC. Likewise Korea's HCI package
   (Lane 2025) appears under `concessional_loan`, `investment_tax_credit` and `trade_liberalization`, and the EU vaccine
   audit appears under `export_control`. Instrument-level categories for multi-instrument cases are package-level
   evidence, not instrument effects.
2. **Barrier cells record the barrier the policy case was tagged as addressing**, not a test that the barrier existed or
   was removed. A "mixed" cell under `high_cost_of_capital` means mixed findings from programmes aimed at that barrier.

Where this review's reading differs from the engine's category, both are given.

**Overall shape of the corpus.** Of 167 instrument x barrier cells, none is "supported"; most are "mixed". Of 159
instrument x outcome cells, two are "supported" (`investment_tax_credit x fiscal` and
`regional_development_program x fiscal`) and both rest on 2-3 findings, mostly modelled welfare or cost-per-job
calculations. The gap map lists 228 NEIS-rated instrument x barrier cells with no evidence at all. Most policy cases are
in mature industries; only a handful are at first-commercial or early-replication stage (section 6).

---

## 1. Section 14: evidence by instrument family

Format: instrument | outcome categories with engine category (findings / causal findings) | what the corpus shows.

### 1.1 Innovation

| Instrument | Engine categories | Reading |
|---|---|---|
| applied_rd_grant | industrial **mixed** (12/4); investment **mixed** (2/2); fiscal, distributional, energy **theoretical_only** | Small early-stage grants changed behaviour: a DOE SBIR Phase 1 award at the cutoff raised later VC by about 9-10 points from a 10% base, plus patents and revenue (QE) [howell2017financing-f1, howell2017financing-f2, howell2017financing-f3] (Howell 2017). The larger Phase 2 award showed no effect [howell2017financing-f5], and no effect on citation-weighted patents [howell2017financing-f6 (draft)]. Public R&D subsidies for efficient transport showed no association with clean patents (AS) [aghion2016carbon-f3] (Aghion et al. 2016). ARPA-E awards are associated with more joint patent-and-paper output than other DOE offices (AS, no counterfactual) [goldstein2018simultaneous-f1] (Goldstein & Narayanamurti 2018). Welfare gains from targeting R&D support exist only in a model and turn negative with modest capture [garciamacia2025industrial-f1, garciamacia2025industrial-f2] (Garcia-Macia & Sollaci 2025). |
| basic_research_funding | industrial **mixed** (8/0) | No causal evidence. A cost decomposition attributes about 59% of the 1980-2012 PV module cost decline to public and private R&D (MD; attribution assumed) [kavlak2018evaluating-f2] (Kavlak et al. 2018). |
| rd_tax_incentive | fiscal **conditional** (7/3); industrial **conditional** (4/1) | The corpus here measures the **public rationale**, not the instrument: R&D spillovers raise neighbours' productivity (QE) and the social return is about 2-3 times the private return (ST) [bloom2013identifying-f1, bloom2013identifying-f2] (Bloom et al. 2013). No study evaluates an R&D tax credit's effect on R&D. |
| collaborative_research_program | industrial **mixed**; institutional **theoretical_only** | Qualitative only: DARPA's programme-manager model coordinated platforms but produced little that firms valued commercially [fuchs2010rethinking-f1, fuchs2010rethinking-f4] (Fuchs 2010). |
| technology_transfer | **adverse** (fiscal, industrial, institutional) | Tag artefact: these are Grubler 2010's French nuclear findings on cost escalation. The study's own reading is that licensing a proven foreign design enabled fast scale-up and the later switch to an all-domestic design coincided with the steepest escalation [grubler2010costs-f1, grubler2010costs-f3 (draft)]. Not evidence against technology transfer. |
| technology_demonstration_grant, foak_project_support, public_research_lab, shared_testing_certification | none | **Gap.** No corpus evidence for the instruments most relevant to first-of-a-kind clean manufacturing. |

### 1.2 Capital investment and public finance

| Instrument | Engine categories | Reading |
|---|---|---|
| accelerated_depreciation | investment **mixed** (3/3) | Bonus depreciation raised eligible investment of exposed firms by about 10% (2001-04) and 17% (2008-10) (QE) [zwick2017tax-f1]; small and cash-poor firms respond about twice as strongly [zwick2017tax-f2]; firms without taxable income do not respond [zwick2017tax-f3 (draft)] (Zwick & Mahon 2017). Activity outcome only; no productivity or welfare result. |
| capital_grant | investment **mixed** (4/3); industrial **mixed** (5/5); fiscal **mixed**; distributional **conditional** | UK RSA grants: 10-point higher subsidy rate raised area manufacturing employment about 10% (QE) [criscuolo2019causal-f1] and incumbent investment and output [criscuolo2019causal-f3], with **no TFP effect** [criscuolo2019causal-f4] and no response among large firms [criscuolo2019causal-f2 (draft)] (Criscuolo et al. 2019). Upfront grants produced about 10% less output per unit of wind capacity than the per-MWh credit (QE) [aldy2023investment-f1] (Aldy et al. 2023). |
| investment_tax_credit | industrial **mixed** (12/7); fiscal **supported** (2/2) | Mostly package evidence (Korea HCI, German solar demand support, China). The "supported" fiscal cell rests on two modelled social-return findings [gerarden2023demanding-f4, liu2019industrial-f2] (Gerarden 2023; Liu 2019); it is not an evaluation of an ITC's cost-effectiveness. |
| concessional_loan / development_finance | industrial **mixed** (17/7); fiscal **conditional**; investment **null**; institutional **adverse** | BNDES loans to Brazilian listed firms cut financing costs [lazzarini2015state-f1 (draft)] but did not consistently change capex, profitability or valuation (AS), and went more to firms that donated to winning candidates [lazzarini2015state-f2, lazzarini2015state-f3 (draft), lazzarini2015state-f4] (Lazzarini et al. 2015). The positive industrial findings are Korea's HCI package [lane2025manufacturing-f1, lane2025manufacturing-f2] (Lane 2025), not loans alone. |
| loan_guarantee | fiscal **mixed** (3/0); investment **conditional** (1/0) | DOE LPO portfolio: 19 of 30 projects built and 21 operating by 2014; 5 of 34 loans defaulted; lifetime credit subsidy cost about $2.2bn, about 3-4% of disbursements (DS, no counterfactual) [gao2015doe-f1, gao2015doe-f2] (U.S. GAO 2015). All defaults lacked long-term offtake [gao2015doe-f3 (draft)]. Nothing on additionality. |
| public_equity | institutional **adverse** (2/0) | Descriptive/qualitative only [grubler2010costs-f4 (draft), lazzarini2015state-f4]. |
| firm_specific_incentive_deal | industrial **mixed** (7/6); fiscal **mixed**; distributional **mixed** | Winning a "million-dollar plant" raised incumbent plants' TFP about 12% after five years (QE) [greenstone2010identifying-f1], but the effect is negative in about 40% of cases [greenstone2010identifying-f4] (Greenstone et al. 2010). Subsidy-selected deals add about 1,500 jobs in the deal's industry with no detectable wider employment effect, at a mean $108,000 per promised job (10th-90th percentile about $11,500-$858,000) [slattery2020evaluating-f1, slattery2020evaluating-f2, slattery2020evaluating-f4] (Slattery & Zidar 2020). |
| place_based_incentive | distributional **mixed** (9/7); industrial, fiscal, investment **mixed** | See section 4. |
| public_venture_capital, first_loss_capital, blended_finance, export_credit, political_risk_insurance | none | **Gap.** |

### 1.3 Production and operating support

| Instrument | Engine categories | Reading |
|---|---|---|
| output_subsidy | industrial **mixed** (10/2); fiscal **mixed**; investment **conditional** | In a structural model of Chinese shipbuilding, production subsidies raised revenue by more than their cost (153% revenue return), entry subsidies did not (66%), and the adopted mix returned lifetime profits worth only 18% of outlays, with excess capacity and no learning-by-doing (ST) [barwick2025industrial-f3, barwick2025industrial-f4, barwick2025industrial-f6] (Barwick et al. 2025 (shipbuilding)). Theory argues export-contingent support sorts firms better than protection [hausmann2003economic-f2] (Hausmann & Rodrik 2003). |
| production_tax_credit | industrial **adverse** (2/2) [artefact]; fiscal, investment **theoretical_only** | The adverse label is the grant-vs-PTC artefact (section 0). Read correctly, the corpus's only direct comparison favours output-conditional support on output per unit of capacity [aldy2023investment-f1, aldy2023investment-f2] and on public cost per MWh (+12% for the grant) [aldy2023investment-f3]; the published abstract extends this to cost-effectiveness across output targets [aldy2023investment-f6 (abstract)]. Note the output subsidy also induced production at negative prices [aldy2023investment-f5 (draft)]. |
| feed_in_tariff | industrial **mixed**; energy, fiscal **conditional** | German demand subsidies raised global solar adoption and induced manufacturer efficiency investment, most of it outside Germany (ST) [gerarden2023demanding-f1, gerarden2023demanding-f2, gerarden2023demanding-f3 (draft)] (Gerarden 2023). |
| operating_cost_subsidy | fiscal **mixed**; industrial **theoretical_only** | Model of optimal sector subsidies: gains average about 1.08% of GDP, 0.59% for the US, under best-case assumptions (ST) [bartelme2025textbook-f2] (Bartelme et al. 2025). An upper bound on what perfectly targeted subsidies could achieve, not an evaluation. |
| price_floor, contract_for_difference, revenue_guarantee, conditional_operating_support | none | **Gap** (9, 9, 9 and 4 NEIS-rated barrier cells with no evidence). |

### 1.4 Demand and market creation

| Instrument | Engine categories | Reading |
|---|---|---|
| consumer_subsidy | energy **mixed** (5/5); industrial **mixed** (4/4); fiscal, international, distributional **mixed** | California EV rebates were fully passed through to buyers and raised sales about 15% per $1,000 (QE) [muehlegger2022subsidizing-f1, muehlegger2022subsidizing-f2], but reaching state targets this way would cost $9-14bn [muehlegger2022subsidizing-f3 (draft)] (Muehlegger & Rapson 2022). With battery learning, subsidies raise cumulative EV sales far more than without it [barwick2025drive-f3] (Barwick et al. 2025 (batteries)). |
| demand_aggregation / joint_procurement / advance_market_commitment | institutional **adverse** / **mixed**; international **conditional**; security **mixed** | Evidence is two cases: Italy's optional central purchasing agency saved switching bodies about 28% (DS) [bandiera2009active-f4] (Bandiera et al. 2009), and EU COVID-19 vaccine joint procurement secured enough doses but started late, lacked enforceable delivery priority and concentrated on one supplier (DS/QL audit) [eca2022eu-f1, eca2022eu-f2, eca2022eu-f3, eca2022eu-f4] (European Court of Auditors 2022). The pneumococcal AMC pilot is abstract-only and has no counterfactual [kremer2020advance-f1 (abstract)]. |
| competitive_auction / local_content conditions | energy **adverse**; investment, security **null** | India's solar auctions with local content: see section 5, query 6 [probst2020shortterm-f1]. |
| carbon_pricing | industrial **mixed**; others **theoretical_only** | Higher fuel prices are associated with more clean and fewer dirty auto patents (AS) [aghion2016carbon-f1, aghion2016carbon-f2]; the tax-plus-research-subsidy complementarity is theory [acemoglu2012environment-f3] (Acemoglu et al. 2012). |
| mandate, public_procurement | **theoretical_only** / **conditional** | No evaluation. |
| long_term_offtake, capacity_reservation, performance_standard, market_design_reform | none | **Gap.** |

### 1.5 Trade and economic security

| Instrument | Engine categories | Reading |
|---|---|---|
| tariff / safeguard / antidumping_cvd | energy (prices) **adverse** (5/5); international **adverse**; distributional **mixed**; industrial **mixed**/**null** | 2018 US tariffs were fully passed through to US buyers (QE) [fajgelbaum2020return-f1]; buyer losses of about 0.27% of GDP were largely offset by tariff revenue and producer gains, leaving a small aggregate loss whose interval includes zero (ST) [fajgelbaum2020return-f4, fajgelbaum2020return-f5] (Fajgelbaum et al. 2020). Input-cost and retaliation channels cut manufacturing employment more than protection added, and output did not rise (QE) [flaaen2026disentangling-f1, flaaen2026disentangling-f2, flaaen2026disentangling-f3, flaaen2026disentangling-f4] (Flaaen & Pierce 2026). Solar AD/CVD duties lowered US residential solar demand 17-18% with negligible gains to US manufacturers (ST) [wang2026incidence-f1, wang2026incidence-f2] (Wang & Houde 2026). |
| import_quota (incl. de facto blockade) | industrial **conditional** (5/2) | Napoleonic blockade protection raised French mechanised spinning capacity persistently (QE) [juhasz2018temporary-f1, juhasz2018temporary-f2] (Juhász 2018); modelled national solar markets raise module prices sharply [helveston2022quantifying-f1] (Helveston et al. 2022). |
| trade_liberalization | industrial **mixed** (9/8) | Input-tariff cuts raised Indonesian importers' TFP about 12% per 10-point cut (QE) [amiti2007trade-f1] (Amiti & Konings 2007). The rest is Korea HCI package tagging. |
| local_content_requirement | energy, fiscal **adverse**; industrial **mixed**; investment, security **null** | See query 6. |
| rules_of_origin | international **mixed** (8/3) | Strict NAFTA rules cut Mexico's imports of restricted inputs from non-members (QE) [conconi2018final-f1] (Conconi et al. 2018); restrictive origin rules in EU recognition agreements divert trade from outsiders (AS) [chen2008regionalism-f3] (Chen & Mattoo 2008). |
| strategic_stockpile / supplier_diversification_support | **adverse** (security, fiscal, institutional; 0 causal) | One audit: US National Defense Stockpile shortfalls rose from 37 to 99 materials, no release mechanism worked, and demand data were missing [gao2024national-f1, gao2024national-f3 (draft), gao2024national-f4] (U.S. GAO 2024). This is evidence on implementation, not on whether stockpiles reduce disruption costs. |
| export_control | **mixed/adverse** | Tag artefact (EU vaccine export authorisation inside the procurement case). No evaluation of export controls. |
| investment_screening, trusted_supplier_requirement, tariff_rate_quota | none | **Gap.** |

### 1.6 Infrastructure and ecosystems

| Instrument | Engine categories | Reading |
|---|---|---|
| electricity / logistics infrastructure; regional_development_program | distributional **mixed** (9/9); fiscal **supported** (3/2); industrial **null**; investment **mixed** | TVA: manufacturing employment grew about 5.9% per decade faster and kept growing after transfers ended, agricultural gains reversed, national gains came only from direct infrastructure productivity (QE + ST) [kline2014local-f1, kline2014local-f2, kline2014local-f4, kline2014local-f5] (Kline & Moretti 2014). The "supported" fiscal cell = TVA benefit-cost [kline2014local-f5], Empowerment Zone deadweight loss of 13% [busso2013assessing-f4] and RSA cost per job [criscuolo2019causal-f5 (draft)]. |
| industrial_park_sez | industrial **conditional**; international **mixed** | Chinese SEZs raised FDI per capita, with diversion from nearby zones [wang2013economic-f1, wang2013economic-f6 (draft)] (Wang 2013). |
| cluster_coordination, shared_industrial_infrastructure, supplier_development, manufacturing_extension, workforce_development, permitting_reform, charging_infrastructure | none (charging: abstract only) | **Gap.** Only Li et al. 2017 (abstract) touches charging [li2017market-f3 (abstract)]. |

### 1.7 International coordination

| Instrument | Engine categories | Reading |
|---|---|---|
| mutual_recognition_standards | international **mixed** (5/0) | Harmonisation raises trade among members and diverts it from outsiders; recognition without restrictive origin rules raises imports from everyone (AS) [chen2008regionalism-f1, chen2008regionalism-f2, chen2008regionalism-f4]. |
| reciprocal_market_access | **theoretical_only** | Theory: discriminatory clubs undermine efficient reciprocity [bagwell1999economic-f3 (draft), bagwell1999economic-f4 (draft)] (Bagwell & Staiger 1999). |
| joint_procurement | as demand_aggregation above | EU vaccines [eca2022eu-f1, eca2022eu-f4]. |
| joint_stockpile, coordinated_public_finance, complementary_production_incentives, coordinated_trade_restrictions, sectoral_agreement, technology_partnership, plurilateral_industrial_agreement, international_rd_collaboration | none | **Gap.** The corpus has evidence that uncoordinated subsidies spill across allies (section 5, query 9) but none on coordinated instruments. |

### 1.8 Packages and comparators (cross_cutting)

`sectoral_policy_package x industrial` is **mixed** (15/9): Korea's HCI drive raised targeted industries' output, export
share and labour productivity (QE) [lane2025manufacturing-f1, lane2025manufacturing-f2, lane2025manufacturing-f3]
(Lane 2025), whereas an earlier survey found no faster TFP growth in Japan's and Korea's promoted sectors (SY)
[pack2006case-f1] (Pack & Saggi 2006); Chinese shipbuilding support built capacity at low return
[barwick2025industrial-f1, barwick2025industrial-f3]; France built a nuclear industry while costs rose
[grubler2010costs-f1, grubler2010costs-f2]. Package evidence cannot attribute effects to individual instruments.

---

## 2. Section 14: additionality, deadweight, displacement, persistence

### 2.1 The five additionality questions

| Question | What the corpus can answer | Evidence |
|---|---|---|
| 1. Did the policy change behaviour? | Often yes, for activity margins | Investment [zwick2017tax-f1; criscuolo2019causal-f3]; VC and patents [howell2017financing-f1, howell2017financing-f2]; EV sales [muehlegger2022subsidizing-f2]; input sourcing [conconi2018final-f1]; capacity [juhasz2018temporary-f1]; FDI [wang2013economic-f1]. Counter-cases: no capex change from BNDES loans [lazzarini2015state-f2]; no response from loss-making firms [zwick2017tax-f3 (draft)] or large firms [criscuolo2019causal-f2 (draft)]; no effect from SBIR Phase 2 [howell2017financing-f5]. |
| 2. Was the activity additional (not retimed, relocated or taken from others)? | Rarely measured; answers diverge | No detectable substitution from neighbouring UK areas [criscuolo2019causal-f1]; no crowding out of domestic capital by SEZ FDI [wang2013economic-f2 (draft)] but diversion of FDI from nearby zones [wang2013economic-f6 (draft)]; TVA agglomeration gains offset by losses elsewhere [kline2014local-f4]; about 70% of China's subsidised ship output was business stolen from Japan and Korea [barwick2025industrial-f2]; bonus-depreciation responses are consistent with retiming as well as new investment (design note on [zwick2017tax-f1]); only 4 of 199 grant-claiming wind farms look marginal [aldy2023investment-f4 (draft)]. |
| 3. Did it meet its objective? | Mixed | Met: Korean targeted industries gained RCA and export share and became more likely to reach RCA above one (QE; may partly reflect latent advantage) [lane2025manufacturing-f2]; EU secured its contracted vaccine volume, with no counterfactual (DS) [eca2022eu-f1]. Not met: India's LCR did not raise exports, market share or close the cost gap [probst2020shortterm-f5, probst2020shortterm-f6 (draft)]; 2018 tariffs did not raise manufacturing output [flaaen2026disentangling-f4]; US stockpile shortfalls grew [gao2024national-f1]. |
| 4. Did benefits exceed costs? | Few studies; mostly modelled | Yes, all in structural or calibrated models: TVA ($23.8-36.5bn vs $17.3bn) [kline2014local-f5]; Korean HCI per calibrated model [choi2025longterm-f3] (abstract-only study, magnitude unstable across versions); US EV subsidies ($16.5bn global gain for $13.1bn) [barwick2025drive-f4]. No: Chinese shipbuilding (18% profit return) [barwick2025industrial-f3]; India LCR ($69-88m public cost per GW) [probst2020shortterm-f2]; solar duties [wang2026incidence-f2, wang2026incidence-f3 (draft)]. Indistinguishable from zero: 2018 tariffs in aggregate [fajgelbaum2020return-f5]. Upper bound for even optimal policy: 0.59% of US GDP [bartelme2025textbook-f2]. |
| 5. Was there a cheaper instrument? | A few direct comparisons | Output-based credit vs upfront grant [aldy2023investment-f1, aldy2023investment-f3]; production vs entry subsidies [barwick2025industrial-f4]; SBIR Phase 1 vs Phase 2 [howell2017financing-f5]; charging subsidy vs purchase credit [li2017market-f3 (abstract)]; diversification subsidy vs reshoring subsidy (theory) [grossman2023supply-f1 (draft)]; mandates suggested over subsidies [muehlegger2022subsidizing-f3 (draft)]. |

Questions 2, 4 and 5 are where the corpus is thinnest. A study showing that an instrument changed behaviour is not
evidence that it was additional, worth its cost, or the cheapest option.

### 2.2 Deadweight

Two terms are often confused. **Inframarginal deadweight** (paying for activity that would have happened anyway) and
**efficiency cost** (the excess burden of raising and spending the money).

* Inframarginal: large UK firms took RSA grants with no measurable employment response [criscuolo2019causal-f2 (draft)];
  large US firms respond to bonus depreciation weakly, non-taxable firms not at all [zwick2017tax-f2,
  zwick2017tax-f3 (draft)]; most grant-claiming wind farms were profitable under either regime
  [aldy2023investment-f4 (draft)]; SBIR grants crowd out firm-funded R&D about dollar for dollar
  [wallsten2000effects-f1 (abstract)] against no crowd-out and VC crowd-in in Howell's RD [howell2017financing-f1].
  Two independent QE studies agree that small or constrained firms respond more [zwick2017tax-f2,
  criscuolo2019causal-f2 (draft)]; both are activity outcomes.
* Efficiency cost: Empowerment Zone wage credit about 13% of flow cost, up to about 48% under pessimistic assumptions
  [busso2013assessing-f4] (Busso et al. 2013).
* Price per unit of activity: $108,000 mean per promised job in incentive deals (10th-90th percentile about $11,500 to
  $858,000), higher in poorer places [slattery2020evaluating-f4]; "a few thousand pounds per job-year" for RSA under
  IV, much higher under OLS [criscuolo2019causal-f5 (draft)].

### 2.3 Displacement

Local or sectoral gains and national gains diverge. Positive local employment effects [busso2013assessing-f1,
criscuolo2019causal-f1, slattery2020evaluating-f1] sit beside zero net national agglomeration gain from TVA
[kline2014local-f4], no countywide spillover from deals [slattery2020evaluating-f2], FDI diversion between Chinese
zones [wang2013economic-f6 (draft)], and international business stealing [barwick2025industrial-f2;
barwick2025drive-f5]. The corpus has **no** study of displacement between US states competing for the same clean-tech
plant, the case NEIS most needs.

### 2.4 Persistence after withdrawal

| Case | Persisted | Faded or reversed |
|---|---|---|
| TVA (1933-1950s transfers) | Manufacturing employment kept growing faster [kline2014local-f1] | Agricultural gains reversed [kline2014local-f2] |
| French blockade protection (1803-15) | Spinning capacity grew for decades, though tariffs on cotton goods continued after 1815 [juhasz2018temporary-f2] | Value added per capita effect zero by 1896 [juhasz2018temporary-f4] |
| Korea HCI (1973-79) | Exports and RCA rose mainly after the drive ended [lane2025manufacturing-f2]; firms grew for about 30 years [choi2025longterm-f1] (abstract-only study) | - |
| Chinese shipbuilding (2006-13 support) | Temporary support beat permanent support in the model [barwick2025industrial-f5 (draft)] | No learning [barwick2025industrial-f6] |

Every persistence case concerns a **globally mature technology new to the country** (section 6) and every one is
historical. The theory that temporary clean-innovation support suffices only when clean and dirty inputs are strong
substitutes [acemoglu2012environment-f1, acemoglu2012environment-f2] has no empirical test in the corpus. The
sequencing note that temporary support can beat open-ended support rests on these four cases.

### 2.5 Creating an industry versus a sustainable industry

Policy repeatedly created capacity; whether the capacity became competitive without support varied:

* Created and competitive (by export share or RCA): Korea HCI [lane2025manufacturing-f1, lane2025manufacturing-f2];
  French cotton-manufacture exports rose after the wars, in levels and relative to Britain [juhasz2018temporary-f5 (draft)], though the value-added effect later faded [juhasz2018temporary-f4].
* Created, not competitive or not efficient: Chinese shipbuilding drew in inefficient entrants and excess capacity
  [barwick2025industrial-f3, barwick2025industrial-f4]; India's module output grew but exports did not and the 14% cost
  gap did not narrow [probst2020shortterm-f4 (draft), probst2020shortterm-f5]; France built a complete nuclear supply
  chain while real construction costs per kW rose about 3.5-fold [grubler2010costs-f1, grubler2010costs-f2], a
  measure that Lovering et al. 2016 contest [lovering2016historical-f1 (abstract)].
* Created inputs without productivity: RSA grants expanded inputs and output, not TFP [criscuolo2019causal-f4];
  Japanese and Korean promoted sectors showed no faster TFP growth in older studies [pack2006case-f1].

The distinction matters for NEIS claim C03 ("industrial policy can create new comparative advantages"): the corpus
has one strong positive case (Lane 2025), one positive persistence case in capacity that fades in value added (Juhász
2018), and several cases of capacity without competitiveness.

---

## 3. Section 17: design characteristics that moved outcomes

Ordered by strength of evidence. "Tested" means the study compared designs; "argued" means it did not.

| Feature | Evidence | Strength |
|---|---|---|
| **Performance conditionality (pay for output, not capacity)** | Output credit beat upfront grant on output per MW and public cost per MWh [aldy2023investment-f1, aldy2023investment-f2, aldy2023investment-f3]; production subsidies beat entry subsidies [barwick2025industrial-f4]; sourcing conditions work only when strict and attached to a valuable preference [conconi2018final-f1, conconi2018final-f2 (draft), conconi2018final-f3 (draft)]. Counter: output subsidies induced production in negative-price hours [aldy2023investment-f5 (draft)]; discipline as the East Asian difference is anecdotal [hausmann2003economic-f3]. | Tested (QE, ST) in two sectors; promote-then-prune is argued |
| **Cash-flow timing and refundability** | Firms without current tax liability did not respond to bonus depreciation; the authors conclude immediate payoffs work best [zwick2017tax-f3 (draft)]. The 1603 grant existed because tax equity markets froze (curation note on [aldy2023investment-f4 (draft)]). Inference to IRA direct pay/transferability is NEIS's, not the study's. | One QE study, draft |
| **Firm size and age** | Small firms respond about twice as strongly to bonus depreciation [zwick2017tax-f2]; large UK firms do not respond to grants [criscuolo2019causal-f2 (draft)]; VC effect of SBIR declines with firm age [howell2017financing-f1]. Contradiction: social returns to R&D are *lower* for small firms [bloom2013identifying-f3 (draft)]; Empowerment Zone gains absent at the smallest establishments [busso2013assessing-f5]. Size is a poor proxy for constraint. | Tested (QE) but outcome-dependent |
| **Temporariness / duration** | Section 2.4; India's three years of LCR did not close the gap [probst2020shortterm-f5]; protection pays only early on the learning curve [barwick2025drive-f6]. | Historical QE + ST |
| **Competition and allocation** | Subsidies spread across competing firms associated with higher TFP but less reallocation; age-weighted dispersion positive on both (AS) [aghion2015industrial-f1, aghion2015industrial-f4]; an optional agency that must compete for users saved 28% [bandiera2009active-f4]; discretionary development-bank lending followed political donations [lazzarini2015state-f4]; tariff product selection followed electoral competitiveness [fajgelbaum2020return-f6 (draft)]; capture weight of about 0.3 turns targeting gains into losses (MD) [garciamacia2025industrial-f2]; repeat SBIR awards bring no gain [lerner1999government-f3 (abstract)]. Most waste in Italian procurement is passive, not rent-seeking [bandiera2009active-f3]. | AS + MD; capture vs capacity is itself contested |
| **Targeting precision** | Input tariffs hurt more than output tariffs help [amiti2007trade-f1, flaaen2026disentangling-f2]; upstream "distortion-central" sectors are the right targets (ST) [liu2019industrial-f1, liu2019industrial-f2]; optimal-sector rankings are fragile to trade elasticities [bartelme2025textbook-f4 (draft)]; R&D subsidies aimed at efficiency moved grey, not clean, innovation [aghion2016carbon-f3]; targeting the 50 most profitable shipyards gave the highest return [barwick2025industrial-f5 (draft)]. | Mixed classes |
| **Eligibility and origin rules** | Open German demand support let foreign makers capture induced innovation [gerarden2023demanding-f3 (draft)]; open recognition creates trade for outsiders, restrictive origin rules divert it [chen2008regionalism-f3, chen2008regionalism-f4]; residence conditions channelled wage gains to residents [busso2013assessing-f2 (draft)]. | AS + ST |
| **Risk-sharing with contracted demand** | No LPO project with long-term offtake defaulted; all five defaults lacked it [gao2015doe-f3 (draft)]; upfront payments sharing development risk accompanied sufficient vaccine supply [eca2022eu-f1]. | DS, small n, confounded by technology |
| **Review, benchmarking and exit** | Missing reviews let French cost overruns go unreported [grubler2010costs-f4 (draft)]; EU procurement had no built-in evaluation [eca2022eu-f6]; NDS reporting omitted shortfall risks [gao2024national-f3 (draft)]; "letting losers go" argued as the decisive capability [juhasz2024new-f2]. | QL/DS + argument; no test |
| **Generosity** | Larger SBIR Phase 2 awards had no per-dollar advantage [howell2017financing-f5]; stockpile funding 80 times below need [gao2024national-f2 (draft)]; bigger preference margins drive larger sourcing shifts [conconi2018final-f3 (draft)]. | Mixed |
| **Administrative burden; milestones** | Stricter in-person EV rebate rules made no detectable difference (low power) [muehlegger2022subsidizing-f4 (draft)]; DARPA go/no-go milestones changed who was funded, with no outcome comparison [fuchs2010rethinking-f3 (draft)]. | Weak |

**Instrument stacking.** Combining entry, production and investment subsidies *lowered* the return in Chinese
shipbuilding because distortions are convex [barwick2025industrial-f4], while consumer subsidies and battery learning
were strongly complementary [barwick2025drive-f3]. Both are structural models by overlapping authors. Claim C07
("complementary packages can outperform isolated interventions") is therefore contested within the corpus: the
direction depends on whether the instruments act on different margins (demand plus supply-side learning) or the same
margin (several subsidies to the same producers).

---

## 4. Section 19: place-based policy and clusters

**Keep two questions apart.** (a) Does clustering generate benefits (agglomeration, spillovers)? (b) Does a policy that
tries to create or attract a cluster produce net benefits? Evidence for (a) is not evidence for (b).

**(a) Benefits of clustering.**
* Large plant openings raised incumbent TFP in winning counties about 12% after five years (QE), via shared workers and
  technology rather than buyer-supplier flows [greenstone2010identifying-f1, greenstone2010identifying-f2]. The
  authors treat this as an upper bound for typical openings, and it is negative in about 40% of cases
  [greenstone2010identifying-f4].
* Supplier productivity rises with foreign presence in downstream industries, through partially (not wholly) foreign
  owned affiliates (AS) [javorcik2004does-f1, javorcik2004does-f3] (Javorcik 2004). The channel contradicts
  Greenstone et al.'s, so siting policy should not assume one channel.
* Sector-level external economies of scale average about 0.21 (ST) [bartelme2025textbook-f1].

**(b) Effectiveness of place-based and cluster policy.**
* Local activity: yes, in several QE studies. Empowerment Zones +12-21% employment [busso2013assessing-f1]; RSA
  grants +10% area manufacturing employment per 10-point subsidy [criscuolo2019causal-f1]; incentive deals about
  1,500 jobs in the target industry [slattery2020evaluating-f1]; Chinese SEZs raised FDI [wang2013economic-f1];
  TVA manufacturing growth persisted [kline2014local-f1]; historical WWII and reparations cases (SY)
  [juhasz2024new-f4].
* Productivity and spillovers from the policy: mostly no. RSA raised inputs, not TFP [criscuolo2019causal-f4];
  subsidy-selected deals show no wider spillovers [slattery2020evaluating-f2, slattery2020evaluating-f5]; house prices
  fell slightly in winning counties [slattery2020evaluating-f3 (draft)].
* National net benefit: only where the policy built productive infrastructure. TVA passes a benefit-cost test through
  direct infrastructure productivity while its agglomeration effect nets to zero nationally [kline2014local-f4,
  kline2014local-f5].
* Diminishing returns as zones proliferate [wang2013economic-f4 (abstract)]; poorer places pay more per job
  [slattery2020evaluating-f4].

**Reading for NEIS claim C10** ("place-based coordination can address investment barriers"): the corpus supports
place-based **infrastructure and capital support raising local activity**, and contradicts the **big-push or
agglomeration rationale at national scale** [kline2014local-f4]. It contains **no evaluation of cluster coordination
itself** (convening, shared testing, supplier development) or of shared industrial infrastructure such as hydrogen or
CCS hubs. The claim summary shows 4 supporting, 3 contradicting and 4 qualifying links; this review agrees the claim
needs narrowing to "place-based infrastructure can raise local activity; national gains require direct productivity
effects, not relocation".

---

## 5. Section 23: the nine example queries

Category scale: **supported / conditional / mixed / null / adverse / theoretical only / gap**. "Engine" = output of
`scripts/53_query_evidence.R --preset all`. Confidence is relative to this corpus and AI-provisional throughout.

### Query 1. Instruments for demand uncertainty in early commercial manufacturing

* **Category: Gap** (nearest evidence mixed and descriptive). Engine: mixed (3 studies, 14 findings).
* **Objective / barrier / context:** secure enough committed demand that a first commercial plant can finance and
  build; barrier `demand_uncertainty` at first-commercial or early-replication stage.
* **Supporting:** EU joint vaccine procurement secured enough supply [eca2022eu-f1]; demand subsidies interact with
  supply-side learning to raise volumes [barwick2025drive-f3] and induced manufacturer cost reduction
  [gerarden2023demanding-f2]; LPO projects with offtake did not default [gao2015doe-f3 (draft)]; AMC pilot coincided
  with vaccine development [kremer2020advance-f1 (abstract)].
* **Contradictory / limiting:** EU procurement started late, contracts lacked delivery priority, and the portfolio
  concentrated on one supplier [eca2022eu-f2, eca2022eu-f3, eca2022eu-f4]; EV purchase subsidies are expensive per
  extra vehicle [muehlegger2022subsidizing-f3 (draft)].
* **Complements:** capacity analysis and supply-side support alongside demand commitments [eca2022eu-f5 (draft)];
  credit support paired with offtake [gao2015doe-f3 (draft)].
* **Sequencing:** the EU signed demand contracts before analysing production capacity [eca2022eu-f5 (draft)]. The IPS
  rule `credit_before_demand` is consistent with the LPO pattern but the corpus does not test order.
* **Institutional requirements:** negotiating capacity and enforceable contract terms [eca2022eu-f4]; built-in
  evaluation [eca2022eu-f6].
* **International:** pooled procurement allowed donations to third countries [eca2022eu-f1].
* **Confidence: low.** **Limitations:** no study evaluates offtake, capacity reservation, CfDs or AMCs for
  manufacturing with a counterfactual; the vaccine case is a crisis with a single buyer; the demand-subsidy evidence is
  at industrial-scaling stage, not first-commercial.

### Query 2. Price floors (and offtake) for critical minerals

* **Category: Gap.** Engine: adverse (1 study), but that study is a stockpile audit, not a price floor.
* **Objective / barrier:** keep non-Chinese mining and processing investable when a dominant supplier can depress
  prices; barriers `concentrated_upstream_supply`, `demand_uncertainty`.
* **Supporting:** none.
* **Related, not evidence on price floors:** the US stockpile's shortfalls grew, it lacked demand data and a working
  release mechanism, and funding was about 80 times below the estimated need [gao2024national-f1,
  gao2024national-f2 (draft), gao2024national-f3 (draft), gao2024national-f4]; short-run input substitution after a
  disruption is near zero [boehm2019input-f2 (draft)]; Japan adjusted to China's 2010 rare-earth embargo over time
  [gholz2021market-f1 (abstract)].
* **Complements / sequencing (hypothesis only):** stockpiles as a short-run bridge while diversification works over
  longer horizons (curation note on [boehm2019input-f2 (draft), gholz2021market-f1 (abstract), gao2024national-f3
  (draft)]).
* **Institutional requirements:** release authority, demand data and appropriations, all weak in the US case
  [gao2024national-f3 (draft), gao2024national-f4].
* **International:** none in corpus.
* **Confidence: none on the question asked.** **Limitations:** no causal or structural evaluation of a minerals price
  floor, offtake or joint stockpile exists in the corpus. The gap map lists price_floor with 9 NEIS-rated barrier cells
  and no evidence.

### Query 3. Production subsidies and lasting competitiveness

* **Category: Mixed**, with a gap on production subsidies alone after withdrawal. Engine: mixed (4 studies, 8 findings).
* **Objective / barrier:** close an operating-cost gap long enough for domestic producers to become competitive without
  support; barriers `operating_cost_disadvantage`, `limited_production_experience`.
* **Supporting:** in a structural counterfactual, production subsidies raised Chinese shipbuilding industry revenue by
  more than their cost [barwick2025industrial-f4] (ST; revenue, not welfare; the adopted mix returned profits of only about
  18% of outlays [barwick2025industrial-f3]); output-conditional support produced more output per dollar than grants
  [aldy2023investment-f1, aldy2023investment-f3 (MD)]; a package including production support raised revealed
  comparative advantage, export share and labour productivity in Korean targeted industries (QE; package, so not
  attributable to production support; no welfare test) [lane2025manufacturing-f2, lane2025manufacturing-f3]; Korean subsidised firms grew for 30 years [choi2025longterm-f1]
  (abstract-only study).
* **Contradictory:** the adopted Chinese mix returned 18% of outlays as profit and found no learning-by-doing
  [barwick2025industrial-f3, barwick2025industrial-f6]; promoted sectors in Japan and Korea showed no faster TFP growth
  in older work [pack2006case-f1, pack2006case-f2]; capital grants raised output without TFP [criscuolo2019causal-f4].
  The Korea disagreement is partly method (contemporaneous TFP and link counts vs long-run outcomes and network
  statistics) and should not be averaged.
* **Complements:** competition-preserving allocation [aghion2015industrial-f1]; trade policy that offsets terms-of-trade
  losses [bartelme2025textbook-f5].
* **Sequencing:** temporary and counter-cyclical support outperformed permanent, boom-time support in the shipbuilding
  model [barwick2025industrial-f5 (draft)]; Korean export gains appeared after the drive ended
  [lane2025manufacturing-f2].
* **Institutional requirements:** capacity to identify low-cost firms and withdraw support; China's White List favoured
  SOEs over efficient yards [barwick2025industrial-f5 (draft)]; HCI success likely hinged on bureaucratic capacity
  (Lane's conclusion, curation note on [lane2025manufacturing-f1]).
* **International:** about 70% of China's gain was taken from Japanese and Korean yards [barwick2025industrial-f2].
* **Confidence: low to moderate.** **Limitations:** no study isolates a production subsidy's effect on competitiveness
  after withdrawal; "competitiveness" is measured as RCA or export share in one case and as profits in another;
  shipbuilding is a mature, cyclical industry.

### Query 4. Policy combinations for EV manufacturing

* **Category: Conditional** (structural-model evidence; no ex post evaluation of EV manufacturing packages). Engine:
  mixed (4 studies, 20 findings).
* **Objective / barrier:** build domestic EV and battery manufacturing; barriers `demand_uncertainty`,
  `limited_production_experience`, `insufficient_scale`.
* **Supporting:** consumer subsidies plus battery learning raise cumulative EV sales by about 170%, 60% more than the
  sum of the separate effects [barwick2025drive-f3]; rebates fully passed through and raised sales [muehlegger2022subsidizing-f1,
  muehlegger2022subsidizing-f2]; the federal credit accounted for about 40% of 2011-13 EV sales, and a charging
  subsidy could have been twice as effective per dollar [li2017market-f2 (abstract), li2017market-f3 (abstract)];
  fuel prices push clean patenting [aghion2016carbon-f1].
* **Contradictory:** stacking subsidies on the same producers lowered returns in shipbuilding [barwick2025industrial-f4];
  R&D subsidies showed no clean-patent association [aghion2016carbon-f3]; firm-level battery learning is about 7.5% per
  doubling, far below industry curves [barwick2025drive-f1 (draft)].
* **Complements:** charging infrastructure with purchase support (abstract only) [li2017market-f1 (abstract)].
* **Sequencing:** China's battery whitelist paid off domestically only while learning was steep; five years later it
  would have lost money [barwick2025drive-f6] (ST counterfactual). Even during steep learning the gain was domestic
  only: Chinese consumers lost and the global net effect was negative [barwick2025drive-f5]. This qualifies the IPS rule
  `learning_before_protection`: in this model, protection paid off for the protecting country *during* steep learning,
  not after it; it is not evidence of a global or allied benefit.
* **Institutional requirements:** ATVM loan cost estimates swung from $3.2bn to $0.4bn on one borrower
  [gao2015doe-f4 (draft)]; high-variance portfolios need risk management.
* **International:** about 28% of the gains from US subsidies went to Japanese and Korean battery suppliers
  [barwick2025drive-f4]; China's whitelist imposed about $5.9bn of losses outside China [barwick2025drive-f5].
* **Confidence: low to moderate.** **Limitations:** one structural model drives most of the answer; the learning
  estimate is draft; no study evaluates domestic-content-linked EV credits or manufacturing credits (45X type).

### Query 5. Downstream effects of upstream tariffs

* **Category: Adverse** (causal, consistent across settings). Engine: evidence_gap (0 findings), **a query bug, not a
  gap**: in `eb_query` (R/evidence_base/eb_synthesis.R) `filters$outcome` partially matches the `outcome_category` key,
  so any outcome-category filter returns nothing. The corpus has eight or more relevant causal findings.
* **Objective / barrier:** protect upstream producers (steel, aluminium, solar cells) from `foreign_trade_distortion`.
* **Supporting the adverse reading:** US industries exposed to input tariffs lost about 1.1% employment per
  interquartile shift, more than protection added, and their producer prices rose about 4.1% [flaaen2026disentangling-f2,
  flaaen2026disentangling-f5]; output did not rise [flaaen2026disentangling-f4]; tariffs were fully passed through to
  US buyers [fajgelbaum2020return-f1]; solar duties were passed through at more than 100% to installed-system prices and
  cut deployment 17-18% [wang2026incidence-f1, wang2026incidence-f4]; cutting input tariffs raised importers' TFP
  [amiti2007trade-f1].
* **Contradictory / qualifying:** protection itself raised protected-industry employment slightly
  [flaaen2026disentangling-f1]; aggregate 2018 welfare loss is small with an interval including zero
  [fajgelbaum2020return-f5]; upstream *promotion* (subsidies, not tariffs) in Korea helped downstream users
  [lane2025manufacturing-f5], while cross-country steel policies are reported to hurt downstream exports
  [juhasz2024new-f6 (draft), secondary citation of Blonigen 2016 (outside corpus, not extracted)].
* **Complements:** domestic capacity support before or with restrictions; solar duties before domestic support gave
  producers almost nothing [wang2026incidence-f2]; exempting inputs without domestic supply (curation note on
  [amiti2007trade-f1, flaaen2026disentangling-f2]).
* **Sequencing:** consistent with IPS `demand_before_protection` and C08; tested only as "restriction without support",
  never as "restriction after support".
* **Institutional:** tariff selection tracked electoral competitiveness [fajgelbaum2020return-f6 (draft)].
* **International:** retaliation cut US exports of targeted products about 10% and employment in exposed industries
  [fajgelbaum2020return-f2, flaaen2026disentangling-f3].
* **Confidence: moderate** (highest of the nine). **Limitations:** short-run (to 2019) US evidence plus one
  developing-economy liberalisation; no evidence on narrow, input-exempt or partner-exempt tariffs.

### Query 6. Local-content requirements and capabilities

* **Category: Mixed** (adverse on cost, null on short-run capability, conditional domestic gain in one model). Engine:
  mixed (3 studies, 12 findings).
* **Objective / barrier:** build domestic supplier capability; barriers `limited_production_experience`,
  `insufficient_scale`.
* **Supporting:** China's battery whitelist raised Chinese welfare by about $3.7bn, mostly supplier profit, while
  learning was steep [barwick2025drive-f5]; strict origin rules redirect sourcing to partners [conconi2018final-f1].
* **Contradictory:** India's LCR auctions bid 5-6% higher per kWh, cost $69-88m per GW, and did not raise exports,
  domestic market share or close the cost gap [probst2020shortterm-f1, probst2020shortterm-f2, probst2020shortterm-f5,
  probst2020shortterm-f6 (draft)]; national supply would have raised module prices 54-107% [helveston2022quantifying-f1];
  the whitelist cut global welfare and would have hurt China if applied later [barwick2025drive-f5,
  barwick2025drive-f6]; an all-domestic reactor design coincided with cost escalation [grubler2010costs-f3 (draft)].
* **Null:** realisation rates equal with and without LCR [probst2020shortterm-f3 (draft)].
* **Complements:** scale (a large domestic market) and steep learning are what distinguish China from India (curation
  note on [probst2020shortterm-f1, barwick2025drive-f5]); local sourcing ties for FDI [javorcik2004does-f3].
* **Sequencing:** timing relative to the learning curve [barwick2025drive-f6, probst2020shortterm-f5].
* **Institutional:** not measured.
* **International:** whitelist imposed losses on partners [barwick2025drive-f5]; restrictive origin rules divert trade
  from poorer outsiders [chen2008regionalism-f3, chen2008regionalism-f5 (draft)].
* **Confidence: low to moderate.** **Limitations:** India covers three years; capability outcomes (patents, supplier
  quality) are barely measured; no evidence on trusted-partner content rules.

### Query 7. Clusters around shared infrastructure

* **Category: Conditional** for infrastructure-led regional programmes; **Gap** for cluster coordination and shared
  industrial infrastructure per se. Engine: mixed (4 studies, 19 findings).
* **Objective / barrier:** `infrastructure_constraint`, `coordination_failure`.
* **Supporting:** TVA raised manufacturing growth persistently and passed a national benefit-cost test through direct
  infrastructure productivity [kline2014local-f1, kline2014local-f5]; SEZs raised FDI without crowding out domestic
  capital [wang2013economic-f1, wang2013economic-f2 (draft)].
* **Contradictory:** no national agglomeration dividend [kline2014local-f4]; diversion from nearby zones and
  diminishing returns [wang2013economic-f6 (draft), wang2013economic-f4 (abstract)]; agricultural gains reversed
  [kline2014local-f2].
* **Complements / sequencing:** durable effects only where agglomeration forces exist [kline2014local-f1,
  kline2014local-f2]; early zones benefited most [wang2013economic-f4 (abstract)].
* **Institutional:** federal coordination of interjurisdictional bidding is suggested by uneven costs per job
  [slattery2020evaluating-f4], not tested.
* **International:** none.
* **Confidence: low to moderate.** **Limitations:** TVA and Chinese SEZs are bundles (power, transport, land, tax) whose
  components are not separated; no study of a modern shared-infrastructure hub.

### Query 8. Public finance and investment additionality

* **Category: Mixed** (additional for small, young, taxable or constrained firms; not for large incumbents or
  development-bank clients). Engine: mixed (5 studies, 8 findings).
* **Objective / barrier:** `high_cost_of_capital`, `limited_access_to_finance`, `high_upfront_capital`.
* **Supporting:** [zwick2017tax-f1, zwick2017tax-f2]; [criscuolo2019causal-f3]; [howell2017financing-f1].
* **Contradictory:** [lazzarini2015state-f2]; [criscuolo2019causal-f2 (draft)]; [zwick2017tax-f3 (draft)];
  [howell2017financing-f5]; [wallsten2000effects-f1 (abstract)] against [howell2017financing-f1] (different outcome
  and estimand, so not strictly inconsistent); [aldy2023investment-f4 (draft)].
* **Complements:** follow-on private VC [lerner1999government-f2 (abstract), howell2017financing-f1]; offtake for loans
  [gao2015doe-f3 (draft)].
* **Sequencing:** small first award, then private finance [howell2017financing-f1, howell2017financing-f5].
* **Institutional:** political capture of discretionary lending [lazzarini2015state-f4]; LPO relied heavily on
  contractors and fees covered about 78% of costs [gao2015doe-f5 (draft)].
* **International:** none.
* **Confidence: moderate on the heterogeneity pattern, low on loans and guarantees.** **Limitations:** no counterfactual
  study of a loan, guarantee or green bank in energy manufacturing; LPO evidence is descriptive.

### Query 9. Allied sourcing versus domestic production

* **Category: Theoretical only** for resilience (plus modelled counterfactuals); **conditional** on cost. No ex post
  comparison exists. Engine: mixed (4 studies, 6 findings).
* **Objective / barrier:** reduce disruption exposure at acceptable cost; barrier `concentrated_upstream_supply`.
* **Supporting diversification/allied sourcing:** a subsidy to diversification dominates reshoring under CES demand
  (TH) [grossman2023supply-f1 (draft)]; renationalising supply chains gives no average resilience gain in a 64-country
  model and lowers real consumption [bonadio2021global-f1, bonadio2021global-f5 (draft)]; renationalising any single
  sector changes little [bonadio2021global-f3]; in a modelled counterfactual with installations held fixed, global solar
  markets saved about $67bn against national markets [helveston2022quantifying-f1] (MD).
* **Contradictory / qualifying:** in general two instruments are needed and the optimal diversification policy can be
  a tax [grossman2023supply-f2, grossman2023supply-f3]; countries with milder shocks than partners would gain from
  renationalisation [bonadio2021global-f2]; short-run input substitution is near zero, so disruptions bite
  [boehm2019input-f1, boehm2019input-f2 (draft)].
* **Complements:** origin rules shift sourcing to partners [conconi2018final-f1]; joint procurement [eca2022eu-f1].
* **Sequencing:** time horizon decisive (curation note on [boehm2019input-f2 (draft), gholz2021market-f1 (abstract)]).
* **Institutional:** not measured.
* **International:** uncoordinated national subsidies shift output among allies rather than from rivals
  [barwick2025industrial-f2, barwick2025drive-f5]; partner clubs divert trade from outsiders
  [chen2008regionalism-f2]; smaller economies gain little from unilateral innovation targeting
  [garciamacia2025industrial-f3].
* **Confidence: low.** **Limitations:** resilience is measured in pandemic-lockdown models, not coercion or targeted
  cut-offs; the allied-vs-rival distinction NEIS uses is not modelled in any study.

### Summary of the nine

| Query | Category | Confidence |
|---|---|---|
| 1 Demand uncertainty, early commercial | Gap | Low |
| 2 Minerals price floors | Gap | None |
| 3 Production subsidies, lasting competitiveness | Mixed | Low-moderate |
| 4 EV policy combinations | Conditional | Low-moderate |
| 5 Upstream tariffs, downstream effects | Adverse | Moderate |
| 6 Local content and capabilities | Mixed | Low-moderate |
| 7 Clusters around shared infrastructure | Conditional / Gap | Low-moderate |
| 8 Public finance additionality | Mixed | Moderate (pattern) / low (loans) |
| 9 Allied vs domestic sourcing | Theoretical only | Low |

---

## 6. How effectiveness varies with maturity (claim C06)

**Claim C06:** "Policy effectiveness varies with technological and commercial maturity." Claim summary: 6 supports,
0 contradicts, 5 qualifies (4 causal supports).

**What supports it.** SBIR Phase 1 effects concentrate in immature technologies and the youngest firms
[howell2017financing-f1]; the larger later award does nothing [howell2017financing-f5]; local-content protection paid
off for China only early on the battery learning curve, in a structural counterfactual, and was globally net negative even
then [barwick2025drive-f6, barwick2025drive-f5]; a late entrant in a mature PV market did not catch
up under protection [probst2020shortterm-f5]; PV cost drivers shifted from R&D to scale economies after 2001
[kavlak2018evaluating-f3 (draft)]; no learning-by-doing in mature shipbuilding [barwick2025industrial-f6]; DARPA was
valued for long-horizon but not near-term commercial work [fuchs2010rethinking-f4]; LPO defaults clustered in
manufacturing scale-up with merchant risk [gao2015doe-f3 (draft)].

**What the corpus cannot show.** (1) **Stage coverage is thin.** Of 63 policy cases, most are `mature_competition` on
at least one maturity dimension; first-commercial and early-replication cases are few (for example Aghion et al. 2016, EU vaccines,
DOE LPO, Kremer AMC, Li EV, Grubler, Lovering, Barwick batteries, Juhász 2018, Muehlegger). (2) **The catch-up evidence
is about globally mature technology new to a country** (Korea HCI, French spinning, China SEZs, India solar). That is
directly relevant to US battery and solar manufacturing, but says nothing about globally new technology (advanced
nuclear, clean steel, long-duration storage). (3) **Maturity is confounded with country, period and instrument.** No
study varies maturity holding the instrument fixed except Howell's phase comparison and Barwick's counterfactual timing.

**Reading.** The direction of C06 is supported, but the corpus cannot say *how* a given instrument's effectiveness
varies by stage. It supports only two specific statements: early-stage grants for young firms work through private
finance [howell2017financing-f1], and protection pays (if at all) only while the protected producers are on a steep
learning curve [barwick2025drive-f6; juhasz2018temporary-f2]. The IPS maturity-fit ratings
(`fit_instrument_maturity.csv`) are therefore mostly untested by this corpus.

---

## 7. Contradictions register (do not average)

| Topic | Side A | Side B | Why they may differ |
|---|---|---|---|
| Korea HCI productivity | No faster TFP in promoted sectors [pack2006case-f1, pack2006case-f2] | Output, RCA, labour productivity rose [lane2025manufacturing-f1, lane2025manufacturing-f2, lane2025manufacturing-f3]; upstream targeting raised output [liu2019industrial-f2] | Method, outcome and horizon |
| HCI supplier spillovers | No backward-linkage effect [lane2025manufacturing-f6] | Upstream firms benefited [choi2025longterm-f2] (abstract-only study) | Industry vs firm level; unchecked |
| SBIR additionality | Dollar-for-dollar crowd-out of firm R&D [wallsten2000effects-f1 (abstract)] | No crowd-out, VC crowd-in [howell2017financing-f1] | Outcome, era, agency, estimand |
| Stacking instruments | Convex distortions lower returns [barwick2025industrial-f4] | 60% super-additive effect [barwick2025drive-f3] | Same margin vs different margins |
| Spillover channel | Labour and technology, not supply links [greenstone2010identifying-f2] | Supplier (backward) links [javorcik2004does-f1] | Country, design |
| Nuclear learning | 3.5-fold real escalation in France [grubler2010costs-f2] | Milder escalation outside the US [lovering2016historical-f1 (abstract)] | Cost metric (disputed) |
| Battery/PV learning | 7.5% per doubling, firm level [barwick2025drive-f1 (draft)]; learning-by-doing 7% of PV decline [kavlak2018evaluating-f2] | 20-33% aggregate learning rates [helveston2022quantifying-f4 (draft)] | Aggregate curves bundle scale, R&D, policy |
| Small-firm targeting | Larger behavioural response [zwick2017tax-f2, howell2017financing-f1] | Lower social return [bloom2013identifying-f3 (draft)] | Finance vs spillover rationale |
| Place-based gains | Local employment gains [busso2013assessing-f1, criscuolo2019causal-f1] | Zero national agglomeration gain [kline2014local-f4] | Local vs national accounting |
| Clean innovation policy mix | Tax plus R&D subsidy beats tax alone (theory) [acemoglu2012environment-f3] | R&D subsidy shows no clean-patent association [aghion2016carbon-f3] | Theory vs poorly targeted subsidy |
| Protection timing (IPS rule) | IPS `learning_before_protection` | Protection paid off domestically during steep learning in one structural model (globally net negative) [barwick2025drive-f5, barwick2025drive-f6]; protection-induced infant capacity persisted [juhasz2018temporary-f2] | Rule wording may need revision; domestic vs global accounting |

---

## 8. Evidence gaps and leads

**Gaps that matter most for NEIS products** (no corpus evidence, or none causal): contracts for difference, price
floors and revenue guarantees; long-term offtake and capacity reservation; FOAK and demonstration support; public
venture capital, first-loss and blended finance; export credit; investment screening and trusted-supplier
requirements; joint stockpiles and any coordinated allied instrument; cluster coordination, shared industrial
infrastructure, supplier development and workforce programmes; state-to-state displacement of clean-tech plants;
evaluation of IRA-era credits (45X, 48C, domestic-content bonus) - too recent for the corpus.

**Leads already logged** (`data/evidence_base/discovery/citation_leads.csv`; outside corpus, not extracted): Lashkaripour
& Lugovskyy 2023 (terms-of-trade losses from unilateral industrial policy); Kalouptsidi 2018 (Chinese shipbuilding
subsidies); Goldstein et al. 2020 (ARPA-E start-up outcomes); Johnson 2015 (India solar LCR); Ottaviano & Sousa 2014
(public loans); Allison 2012 (DOE LPO review); Neumark & Kolko 2010 (California enterprise zones); Aitken & Harrison
1999 (FDI spillovers). Blonigen 2016 on steel policy and downstream exports is cited secondhand in
[juhasz2024new-f6 (draft)].

**Before any of this is used externally:** a researcher should verify the draft findings this review leans on most
(criscuolo2019causal-f2, zwick2017tax-f3, gao2015doe-f3, barwick2025drive-f1, barwick2025industrial-f5,
wang2013economic-f2/f6, probst2020shortterm-f6) and obtain full texts for Choi & Levchenko 2025, Li et al. 2017,
Wallsten 2000 and Lovering et al. 2016.

## 9. Updates after extraction waves 2-3 (2026-12-10)

**Scope.** The corpus grew to 177 studies and 735 findings (285 source-checked, 399 draft, 51 abstract-only; 384
effect estimates, 342 source-checked by an AI pass). Nothing is researcher-verified. Sections 1-8 above are unchanged;
this section records only where the new evidence changes the picture. Many new studies are audits (GAO, inspectors
general, CRS, European Court of Auditors, Cour des comptes, NAO): they are implementation and fiscal evidence, not
evidence of effectiveness. Marks follow section 0; (draft) and (abstract) findings count for less. No instrument is
ranked against another.

### 9.1 Instrument families

**Public credit and loan guarantees.** The corpus now has causal evidence on guarantees, not just LPO description.
SBA-backed loans raised recipient employment about 3-4 jobs per $1m over three years [brown2017finance-f1], more where
local small-business credit was scarce [brown2017finance-f2]; agency job claims overstate causal jobs three- to
five-fold [brown2017finance-f3]. An Italian public guarantee raised credit growth at the eligibility margin
[deblasio2018public-f1 (draft)] with no detectable effect on investment or sales; the credit financed inventories and
trade credit [deblasio2018public-f4 (draft)], and bad-loan risk rose [deblasio2018public-f3 (draft)]. State-directed
credit in China's stimulus went disproportionately to state-owned and low-productivity firms
[cong2019credit-f2, cong2019credit-f3 (draft)]. Fiscal cost: FCRA scoring omits market risk; fair-value subsidy for the
2010 federal credit cohort was about $70.6bn [lucas2016credit-f1 (draft), lucas2016credit-f2] (M), so credit looks
cheaper than grants on the budget. Delivery: LPO cannot use most of its post-IRA authority before it expires, with
reviews 19-41 percent longer than in 2006-2011 [gao2025doe-f1, gao2025doe-f2 (draft)] (D). Net: credit additionality
is conditional on a real credit constraint; investment additionality is still not measured (P-public_finance_additionality
remains a data gap).

**Government venture capital.** Minority public co-investment alongside private VC is associated with more exits,
majority public funding with fewer, and the penalty appears only when private VC is abundant
[brander2015effects-f1, brander2015effects-f2, brander2015effects-f3] (A); privately managed government-supported funds
do better than government-owned ones [brander2015effects-f4] (A); no significant US effect [brander2015effects-f5
(draft)]. Associational only. Public equity injections (TARP) favoured politically connected applicants, who then
performed worse [duchin2012politics-f1, duchin2012politics-f3 (draft)] (A).

**Export credit and development finance.** After ExIm's 2015 lapse, exports of the ten most dependent industries fell
about 2.2-2.6 percent, about $0.55 of exports per dollar of support [kurban2022does-f1] (C), concentrated in rail and
ships; aerospace, the largest beneficiary, showed no loss [kurban2022does-f2] (C), and support did not go to
financially constrained industries [kurban2022does-f3] (A). German export guarantees are associated with higher
exports, more so where finance is weak [felbermayr2013export-f1, felbermayr2013export-f2 (abstract)] (A). Chinese
OOF-style lending shows no instrumented growth effect for recipients; Western OOF and IBRD lending also null in the
short run, while US and DAC ODA raised growth at longer horizons [dreher2021aid-f2, dreher2021aid-f3 (draft)] (C).

**Cluster policy and supplier development.** First coordination-programme evaluations. Bavaria: innovation
probability up about 4.6 points in triple differences [falck2010industrial-f1 (draft)] but null against the same
industries elsewhere [falck2010industrial-f2 (draft)]; private R&D fell about 19 percent [falck2010industrial-f3
(draft)]; coordination and skills obstacles fell, finance obstacles did not [falck2010industrial-f4 (draft)]. French
poles: SME R&D up [bellego2014impact-f1 (draft)], roughly equal to the extra public money and entangled with the R&D
tax credit [bellego2014impact-f2, bellego2014impact-f6 (draft)], no patent or turnover effect by 2009
[bellego2014impact-f3 (draft)]. French LPS: selected declining firms and regions [martin2011public-f1] (A), no TFP gain
[martin2011public-f2] (C), no attraction of firms [martin2011public-f4 (draft)]. Chilean supplier development: supplier
sales up about 9-16 percent [arraiz2013supplier-f1 (draft)], sponsor sales and export probability up later
[arraiz2013supplier-f5 (draft)], suppliers did not become exporters [arraiz2013supplier-f4 (draft)]. Research
consortia: patenting up about 5 percent in fixed effects, basic-research orientation the only robust design correlate
[branstetter2002research-f1, branstetter2002research-f4] (A); SEMATECH members cut R&D intensity
[irwin1996high-f1 (draft)] (C). Pattern: inputs (R&D, sales of linked firms) respond more reliably than outputs or
productivity.

**Commodity agreements and stockpiles.** Historical commodity agreements: coffee quotas raised prices
[gilbert1996international-f4 (draft)], but tin collapsed defending too high a price without a downward-revision rule
[gilbert1996international-f1 (draft)], variability was barely reduced for cocoa and tin [gilbert1996international-f3
(draft)], and real prices fell about 40 percent after the clauses ended [gilbert1996international-f2 (draft)] (D, Q).
China's rare earth curbs spurred non-Chinese mines that did not survive the price fall [mancheri2019effect-f1] (Q).
These are design lessons for price floors and joint stockpiles, not evaluations of them.

**CfDs, auctions and revenue design.** Fixed prices lowered dominant firms' markups and stopped wind producers'
arbitrage in Spain [fabra2023market-f1, fabra2023market-f2] (C); which revenue design is better depends on who owns
renewable output [fabra2023market-f3] (T). Stable 20-year revenue coincided with a 58-69 percent fall in cost of
capital for wind and PV [egli2018dynamic-f1 (draft)] (D). Offshore wind auction prices fell towards subsidy-free
[jansen2020offshore-f1, jansen2020offshore-f2 (draft)], but zero bids with long delivery windows act as options to
build [jansen2020offshore-f4 (draft)]. Hinkley's CfD left construction risk with investors, raising the strike price
[nao2017hinkley-f2 (draft)], and expected top-ups rose about fivefold as wholesale prices fell [nao2017hinkley-f1
(draft)] (D). Auction designs often do not match stated objectives [fleck2023achieving-f1, fleck2023achieving-f2
(draft)]. German FiTs locked in about EUR 35bn for 2000-2008 PV [frondel2010economic-f1 (draft)] (M).

**Local content and content-conditioned demand.** Content-conditioned IRA EV credits raised domestic benefit per
dollar relative to the pre-IRA credit (MVPF about 1.96) [allcott2024effects-f4] (S), raised domestic assembly only
modestly [allcott2024effects-f3] (S), cut environmental benefits [allcott2024effects-f6] (S), and were undone by the
lease channel [allcott2024effects-f1] (C). Wind localisation rules attracted factories only in large markets
[lewis2007fostering-f3, lewis2007fostering-f4] (Q). Cost-weighted content tests reward modules over security-critical
inverters [barlow2024analysis-f2 (draft)] (Q). Rules of origin raise regional sourcing up to an opt-out threshold
[head2024laffer-f1 (draft)] (T); USMCA preference use fell as requirements rose [head2024laffer-f2 (draft)]. Higher
turbine localisation went with lower Chinese wind bid prices, roughly halved with year controls
[qiu2012price-f2 (draft)] (A). Indonesia's nickel export ban raised downstream value added about 5.6 percent
[kee2025nickel-f1] (C) with allocative losses [kee2025nickel-f2] (C).

**EV demand-side rules.** About 70 percent of 2014 federal credit buyers would have bought anyway, and measured
static benefits were well below cost [xing2021what-f2, xing2021what-f4 (draft)] (S); income caps with low-income
top-ups kept sales at about 11 percent lower cost per EV [xing2021what-f5 (draft)] (S). Attribute-based design matters:
China's range notches led firms to downsize vehicles [barwick2024attributebased-f2 (abstract)]; battery-capacity
scaling performed best among designs compared [barwick2024attributebased-f3 (abstract)]. IRA credits do not survive a
marginal cost of public funds of 1.4 [allcott2024effects-f7 (draft)].

**Tax-break competition and spatial adders.** More competing localities raise firm-specific tax breaks, and
restricting who may bid barely moves locations while lowering exemptions [mast2020race-f1, mast2020race-f2
(abstract)] (C, S). IRA Energy Community adders redirected solar investment [keuzenkamp2026effectiveness-f1] (C) and
capacity [balkir2026green-f1] (C), worked for ITC-claiming solar but not PTC-claiming wind
[keuzenkamp2026effectiveness-f2] (C), with no detectable employment effect [keuzenkamp2026effectiveness-f3] (C) and
about two-thirds of the response from pre-planned projects [balkir2026green-f3 (draft)].

**Semiconductor capital grants (CHIPS) and EU Chips Act.** Evidence is early and mostly descriptive: county
semiconductor employment rose from announcement [erten2025employment-f1 (draft)] (C), net local semiconductor
employment did not rise at Arizona fabs [wu2026where-f1] (C), and grants cost about $136,000-280,000 per job-year
[wu2026where-f4] (C/D). Delays came from labour shortages and missing customer demand [crs2026semiconductor-f2,
crs2026semiconductor-f3 (draft)] (Q); milestones were renegotiated [gao2026semiconductors-f2 (draft)] (D). EU capacity
rose while share fell [eca2025eu-f2] (D).

### 9.2 Section 23 queries: refreshed answers

Only what changed is recorded; the original answers in section 5 stand otherwise.

* **Query 1 (demand uncertainty).** Category: Gap for manufacturing; mixed descriptive elsewhere. New: the vaccine AMC
  induced incumbent capacity expansion [bcg2015advance-f2 (draft)] but no R&D acceleration [bcg2015advance-f1
  (draft)], alongside separate purchase co-financing [bcg2015advance-f4 (draft)]; Intel delayed Ohio for lack of
  customers despite capital grants [crs2026semiconductor-f3 (draft)]; fixed-price revenue cut market power in Spain
  [fabra2023market-f1] (C). Confidence: low.
* **Query 2 (minerals price floors).** Category: Gap (unchanged). New design lessons only: commodity agreements broke
  down over rigid price targets and gain-sharing [gilbert1996international-f1, gilbert1996international-f4 (draft)],
  and producer curbs strand importer-country entrants when prices fall [mancheri2019effect-f1]. Confidence: very low
  (none direct).
* **Query 3 (production subsidies, lasting competitiveness).** Category: Mixed (unchanged). New: Korean HCI output up
  without industry TFP gains [kim2021plantlevel-f1, kim2021plantlevel-f3] (C); no average cross-country shift in
  comparative advantage [rotunno2024trade-f4 (draft)] (A); German PV makers collapsed despite demand support and
  regional aid [ergen2026industrial-f1, ergen2026industrial-f2] (D); Airbus viable in a model [neven1995european-f2
  (draft)]. Confidence: low-moderate.
* **Query 4 (EV policy combinations).** Category: Conditional (unchanged). New causal evidence that the combination of
  content rules and an unconditioned lease credit undid the rules [allcott2024effects-f1] (C), and that content
  conditions trade domestic benefit against climate benefit [allcott2024effects-f4, allcott2024effects-f6] (S);
  credit expiry coincided with a battery-capex fall (descriptive, confounded) [tavarez2026clean-f2,
  tavarez2026clean-f3 (draft)]. Confidence: low-moderate.
* **Query 5 (upstream tariffs, downstream effects).** Category: Adverse (unchanged, strengthened). 2018 tariffs passed
  through in full [amiti2019impact-f1 (draft)] and raised producer prices in tariffed-input industries
  [amiti2019impact-f4 (draft)] (C); GOES tariffs raised costs for transformer makers [nguyen2022electric-f2 (draft)]
  (Q); chip price floors raised costs for computer makers [irwin1996trade-f3 (draft)] (D). Confidence: moderate.
* **Query 6 (local content and capabilities).** Category: Mixed (unchanged). New: content conditions raised domestic
  assembly modestly [allcott2024effects-f3] (S); localisation worked only with a large market
  [lewis2007fostering-f4] (Q); about 80 percent of inverters still imported after BABA and the IRA
  [barlow2024analysis-f1 (draft)] (D). Confidence: low-moderate.
* **Query 7 (clusters around shared infrastructure).** Category: Mixed (was Conditional / Gap). Coordination
  programmes now evaluated (9.1): inputs up, outputs mostly null. Shared transmission spending is associated with
  50-68 percent lower odds of high interconnection costs [johnston2026grid-f4 (draft)] (A). Tech Hubs were funded at
  about 11 percent of authorisation [crs2026tech-f1 (draft)] (D). Confidence: low-moderate.
* **Query 8 (public finance additionality).** Category: Mixed (unchanged); now conditional on a credit constraint.
  Guarantees raise credit and jobs where credit is scarce [brown2017finance-f2] (C) but not investment in the Italian
  case [deblasio2018public-f4 (draft)]; export credit about $0.55 of exports per dollar [kurban2022does-f1] (C);
  fair-value accounting raises credit's fiscal cost [lucas2016credit-f1 (draft)]. Confidence: moderate for credit
  volume and jobs; low for investment.
* **Query 9 (allied versus domestic sourcing).** Category: Mixed, partial empirical (was Theoretical only). Learning
  spills across borders [goldberg2024industrial-f2] (S); restricting EV sourcing raised the cost of the climate
  objective [allcott2024effects-f6] (S); a bloc content rule shifted jobs to the US at partners' larger expense
  [head2024laffer-f4 (abstract)]; allied firms made over 45 percent of 2022-23 clean manufacturing announcements
  [cea2024investing-f1 (draft)] (D). Confidence: low.

| Query | Category (2026-12-10) | Confidence |
|---|---|---|
| 1 Demand uncertainty, early commercial | Gap (manufacturing); mixed descriptive elsewhere | Low |
| 2 Minerals price floors | Gap | Very low (design lessons only) |
| 3 Production subsidies, lasting competitiveness | Mixed | Low-moderate |
| 4 EV policy combinations | Conditional | Low-moderate |
| 5 Upstream tariffs, downstream effects | Adverse | Moderate |
| 6 Local content and capabilities | Mixed | Low-moderate |
| 7 Clusters around shared infrastructure | Mixed | Low-moderate |
| 8 Public finance additionality | Mixed (conditional on credit constraint) | Moderate (credit, jobs) / low (investment) |
| 9 Allied vs domestic sourcing | Mixed (partial empirical) | Low |

### 9.3 Gaps after waves 2-3

Partly filled (no longer empty, still weak): public venture capital, export credit, cluster coordination, supplier
development, CfDs and revenue design, FOAK and demonstration support (descriptive base rates), investment screening,
commodity agreements. Still empty or only descriptive: price floors for minerals, long-term offtake and capacity
reservation for manufacturing, joint stockpiles, first-loss and blended finance, causal evaluations of 45X, 48C and
the domestic-content bonus, and any measure of a security benefit. Contradictions added to section 7: German PV versus
wind on the deployment-to-industry link [ergen2026industrial-f2, lewis2007fostering-f1]; the Bavarian cluster result
depends on the comparison group [falck2010industrial-f1, falck2010industrial-f2]; nuclear cost data contested
[koomey2017reply-f2].
