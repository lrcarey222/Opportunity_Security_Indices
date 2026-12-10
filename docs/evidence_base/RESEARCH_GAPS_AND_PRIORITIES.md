# Research gaps and priorities

**Status: AI-provisional; not researcher-verified.** Evidence Base v0.1.0 (2026-12-09). Counts are from the compiled
tables in `outputs/evidence_base/` on 2026-12-10. The corpus is a purposive seed corpus, not a systematic review, so
"no evidence" below means "none in this corpus", not "none exists".

## 1. Where the evidence base stands

| Item | Count | Note |
|---|---|---|
| Studies | 57 | 12 have findings read only from an abstract (10 with no full text read; 2 whose published versions were read at abstract level) |
| Findings | 242 | 74 favourable, 58 adverse, 35 null, 43 mixed, 32 mechanism only |
| Finding verification | 152 source_checked, 64 draft_extraction, 26 abstract_reviewed | **0 researcher-verified** |
| Effect estimates | 116 | 100 source_checked, 16 draft_extraction; **0 researcher-verified, 0 approved for model calibration** |
| NEIS claims (C01-C14) | 14 | Curated confidences in `curated/claims.yml` (2026-12-10): 1 moderate (C05), 10 low, 3 very_low, none high. The compiled `claim_summary.csv` (built 2026-12-09) predates the curation and still shows `insufficient_evidence` until the build is rerun |
| PAM parameters model-ready | 0 | No mechanism has three or more comparable estimates, so nothing can be pooled |

The task brief cites 13 abstract-only studies; the compiled records show 12 studies with `abstract_reviewed` content.
The difference should be reconciled when the verification backlog is worked.

## 2. Instrument x barrier gaps (from `gap_map.csv`)

The IPS ontology rates 295 Evidence Base instrument x barrier pairs as a fit. Of these, **228 have no evidence at all**,
23 have only non-causal evidence, 28 rest on a single study and 16 are "covered" (two or more studies with causal
evidence).

| Family | IPS-rated pairs | No evidence | No causal evidence | Single study | Covered |
|---|---|---|---|---|---|
| capital_finance | 90 | 60 | 9 | 11 | 10 |
| production_support | 52 | 47 | 2 | 3 | 0 |
| infrastructure_ecosystems | 46 | 40 | 0 | 5 | 1 |
| innovation | 38 | 33 | 2 | 1 | 2 |
| demand_creation | 41 | 29 | 5 | 7 | 0 |
| trade_security | 28 | 19 | 5 | 1 | 3 |
| **Total** | **295** | **228** | **23** | **28** | **16** |

The 16 covered pairs are all variants of capital grants, concessional loans, investment tax credits, place-based
incentives, public equity, regional programmes, applied R&D grants, R&D tax incentives, and tariffs, quotas and
safeguards against `foreign_trade_distortion`. **No production-support or demand-creation pair is covered.**

Barriers with the most rated-but-unevidenced pairs: `construction_risk` (21), `limited_production_experience` (18),
`operating_cost_disadvantage` (18), `high_upfront_capital` (15), `high_cost_of_capital` (15), `performance_risk` (15),
`limited_access_to_finance` (14), `concentrated_upstream_supply` (14), `commercial_uncertainty` (13),
`weak_supplier_ecosystem` (13).

Instruments with **zero synthesis-grade studies** (27): blended finance, export credit, first-loss capital, political
risk insurance, public venture capital; capacity reservation, long-term offtake, market design reform, performance standards;
charging infrastructure, cluster coordination, manufacturing
extension, permitting reform, shared industrial infrastructure, supplier development, workforce development; FOAK
project support, public research labs, shared testing and certification, technology demonstration grants; conditional
operating support, contracts for difference, price floors, revenue guarantees; investment screening, tariff-rate
quotas, trusted-supplier requirements. (Counts are the gap map's `n_studies`. Abstract-only findings sit below `synthesis_min_status: draft_extraction` and
are not counted: the abstract-only Kremer, Levin and Snyder (2020) AMC study touches long-term offtake and Li et al.
(2017) touches charging infrastructure, so these two are "no synthesis-grade evidence" rather than strictly nothing.)

**Most consequential gaps for NEIS products:**

1. **Production support (47 of 52 pairs empty; price floors, CfDs, revenue guarantees with nothing).** These are the
   instruments NEIS discusses for minerals processing, hydrogen, and manufacturing scale-up, and the IRA production
   credits are the largest US industrial-policy outlay. IPS fit ratings and the policy module treat them as strong
   fits on expert priors alone.
2. **`construction_risk` (21 empty pairs).** The binding barrier for nuclear, large grid assets, FOAK plants and
   mines. Only descriptive evidence touches it [grubler2010costs-f2; gao2015doe-f3, draft].
3. **`concentrated_upstream_supply` (14 empty pairs)** and the Secure posture. Yards & Fences and the AIB supply-depth
   work prescribe stockpiles, trusted-supplier rules, investment screening and supplier diversification; none has
   effectiveness evidence (see section 3).
4. **De-risking finance (first-loss, public VC, blended finance, export credit, political risk insurance: zero
   studies).** Central to AIB development-partnership and compact recommendations and to PAM public-finance
   additionality.
5. **Ecosystem instruments (supplier development, cluster coordination, workforce, manufacturing extension: zero
   studies).** Central to place-based and corridor proposals.

## 3. Missing instrument families

**International coordination.** The proposed `international_coordination` family (11 subtypes in
`instrument_crosswalk.csv`) has no IPS archetype, so it does not appear in the gap map at all. Only three subtypes have
any evidence: joint procurement (EU vaccines, descriptive audit [eca2022eu-f1 to f6]), mutual recognition of standards
(associational [chen2008regionalism-f1 to f5]) and reciprocal market access (theory [bagwell1999economic-f1 to f4,
draft]). Joint stockpiles, coordinated public finance, international R&D collaboration, complementary production
incentives, coordinated trade restrictions, sectoral agreements, technology partnerships and plurilateral industrial
agreements have none. Claims C13 (allied specialisation) and C14 (interoperability), which carry the AIB Explorer and
the partnership and compact memos, therefore rest mainly on modelled leakage results [barwick2025drive-f4;
gerarden2023demanding-f3, draft; helveston2022quantifying-f1] and theory.

**Critical-minerals instruments.** Strategic stockpiles: one descriptive audit about institutional prerequisites
[gao2024national-f1 to f4]. Export restrictions: one abstract-only case [gholz2021market-f1, f2]. Price floors,
offtake-backed finance, joint stockpiles, processing subsidies, recycling: nothing. See
`sectors/critical_minerals_rare_earths.md`.

## 4. Missing sector evidence

| Sector | Sector-specific findings | QE or STR findings | Largest gap |
|---|---|---|---|
| Batteries and EVs | 19 | 12 (QE on demand in one US state; STR) | Any evaluation of manufacturing support (45X, 48C, megadeals, DOE grants) |
| Critical minerals | 6 | 0 | Any evaluation of any instrument; price floors; stockpile releases |
| Grid equipment | 0 (infrastructure only: 6) | 0 for equipment | Everything: procurement, standardisation, capacity, domestic content |
| Nuclear and advanced thermal | 6 | 0 | Causal cost-learning evidence; FOAK and advanced-reactor support; fuel cycle; any advanced thermal technology |
| Solar and wind | 30 | 14 | Manufacturing credits; wind beyond one study; offshore wind |
| Horizontal | about 170 | most | Null replications of the main success cases; workforce; de-risking finance |

## 5. Abstract-only studies needing full-text extraction

| Study | Findings | Why it matters | Priority |
|---|---|---|---|
| Gholz and Hughes (2021) | gholz2021market-f1, f2 | Only evidence on a dominant supplier's mineral export restriction; tests the concentration-as-exposure assumption | 1 |
| Li et al. (2017) | li2017market-f1, f2, f3 | Only evidence on charging versus purchase subsidies | 1 |
| Lovering, Yip and Nordhaus (2016) | lovering2016historical-f1, f2 | Half of the nuclear cost-learning contradiction | 1 |
| Wallsten (2000) | wallsten2000effects-f1, f2, f3 | Half of the SBIR additionality contradiction | 1 |
| Choi and Levchenko (2025) | choi2025longterm-f1, f2, f3 (checked against abstracts only) | Conflicts with Lane on upstream spillovers [lane2025manufacturing-f6]; magnitudes vary across versions | 2 |
| Rotunno and Ruta (2024) | rotunno2024trade-f1, f2, f3 | Cross-border spillovers of subsidies by instrument; bears on C13/C14 | 2 |
| Kremer, Levin and Snyder (2020) | kremer2020advance-f1, f2 | Only AMC evidence; the designers' own account. Pair with the independent Gavi evaluation lead | 2 |
| Lerner (1999) | lerner1999government-f1, f2, f3 | SBIR growth effects and the VC-area condition | 3 |
| Coe and Helpman (1995) | coe1995international-f1, f2, f3 | Cross-border R&D spillovers; contested by three null/critique leads | 3 |
| Juhász and Lane (2024) | juhasz2024political-f1, f2 | Political-economy framing for C12 | 3 |
| Aldy, Gerarden and Sweeney (published version) | aldy2023investment-f6 | Range of targets where output subsidies win | 2 |
| Wang (2013, published version) | wang2013economic-f4, f5 | Diminishing returns as zones proliferate | 3 |

The 26 `abstract_reviewed` findings are exactly those listed in the Findings column above (aldy2023investment-f6;
coe1995international-f1 to f3; gholz2021market-f1, f2; juhasz2024political-f1, f2; kremer2020advance-f1, f2;
lerner1999government-f1 to f3; li2017market-f1 to f3; lovering2016historical-f1, f2; rotunno2024trade-f1 to f3;
wallsten2000effects-f1 to f3; wang2013economic-f4, f5). Choi and Levchenko's three findings are recorded as
`source_checked`, but only against abstracts; they should be treated as abstract-level.

## 6. Citation leads (`citation_leads.csv`, 44 leads, all `discovered`)

Prioritised by whether they are null or contradict a corpus finding that NEIS relies on. Batch C descriptions are
written "as I recall it" by the extracting agent and must be confirmed before screening relies on them.

| Rank | Lead | Expected direction | Tests |
|---|---|---|---|
| 1 | Kim, Lee and Shin (2021), Korean HCI plant-level | Adverse (aggregate TFP did not rise) | lane2025manufacturing-f1 to f4; C02, C03 |
| 2 | Lee (1996); Beason and Weinstein (1996) | Null | Primary nulls behind pack2006case-f1; C02, C03 |
| 3 | Koomey, Hultman and Grubler (2017); Escobar Rangel and Leveque (2015); Berthelemy and Escobar Rangel (2015) | Contradicting / qualifying | grubler2010costs-f2 vs lovering2016historical-f1 |
| 4 | Barrot and Sauvagnat (2016); Carvalho et al. (2021); Caselli et al. (2020) | Qualifying (only specific inputs propagate; trade diversifies) | Concentration-based exposure scores; boehm2019input-f1; bonadio2021global-f1 |
| 5 | Mancheri et al. (2019) | Qualifying | gholz2021market-f1 (open substitute for paywalled case) |
| 6 | Irwin (2000); Hanlon (2019) | Null / mixed infant-industry | juhasz2018temporary-f2; C03, C08 |
| 7 | Lashkaripour and Lugovskyy (2023) (listed twice, batches A and B) | Unilateral gains undone by terms of trade | bartelme2025textbook-f2; C13, C14 |
| 8 | Nemet (2006); Nemet (2009); Hoppmann et al. (2013); Peters et al. (2012) | Null/negative on deployment-induced innovation | gerarden2023demanding-f2; kavlak2018evaluating-f4; C09 |
| 9 | Xing, Leard and Li (2019); Borenstein and Davis (2015) | Inframarginal buyers; regressive incidence | li2017market-f2; muehlegger2022subsidizing-f2 |
| 10 | Johnson (2015) | Limited gains from India's earlier LCR phase | probst2020shortterm-f4 |
| 11 | Flaaen, Hortacsu and Tintelnot (2020); Handley, Kamal and Monarch (2020); Head, Mayer and Melitz (2024); Amiti, Redding and Weinstein (2019) | Adverse / qualifying on trade measures and origin rules | C08; conconi2018final-f1 |
| 12 | Yagan (2015) | Null on capital tax cuts | zwick2017tax-f1 |
| 13 | Goldstein et al. (2020); Howell et al. (2021); Lach (2002); David, Hall and Toole (2000) | Null business outcomes; design-dependence; crowding out | goldstein2018simultaneous-f1; howell2017financing-f1; wallsten2000effects-f1 |
| 14 | Patrick (2016); Neumark and Kolko (2010); Lu, Wang and Zhu (2019); Aitken and Harrison (1999) | Null / adverse place-based and FDI | greenstone2010identifying-f1; busso2013assessing-f1; wang2013economic-f1; javorcik2004does-f1 |
| 15 | Ottaviano and Sousa (2014); Allison (2012); Gavi AMC outcomes and impact evaluation (2015; author attribution unverified) | Null / independent evaluations of public finance and AMC | lazzarini2015state-f2; gao2015doe; kremer2020advance-f1 |
| 16 | Kalouptsidi (2018); Keller (1998); Kao, Chiang and Chen (1999); Lichtenberg and van Pottelsberghe (1998); Bagwell and Staiger (2011); Best et al. (2017) | Corroborating or critique | barwick2025industrial; coe1995international; bagwell1999economic; bandiera2009active |

One lead (Gerarden 2023) is already in the corpus as `gerarden2023demanding` and should be marked as such.

## 7. Parameters lacking estimates (PAM)

No parameter is model-ready. Beyond the blanket verification block, these mechanisms named in
`PAM_EXPORT_SPECIFICATION.md` have **no usable estimate** in `effect_estimates.csv`:

| Mechanism | Status in corpus |
|---|---|
| Project completion probability | Only descriptive counts (about 97 percent built in Indian auctions [probst2020shortterm-f3, draft]; LPO completion [gao2015doe-f1]); no estimate records |
| Interaction effects | One structural result (subsidy x learning, about 60 percent super-additive [barwick2025drive-f3]) with no estimate record |
| Administrative costs | Descriptive LPO figure [gao2015doe-f5, draft], no estimate record |
| Public-finance additionality (loans, guarantees, equity) | No estimate; BNDES null is associational [lazzarini2015state-f2] |
| Investment additionality generally | Only indirect (large-firm employment response [criscuolo2019causal-e2], grant profitability counts [aldy2023investment-f4, draft]) |
| Disruption output loss | Modelled only [bonadio2021global-e1]; Boehm's output response has no estimate record |
| Learning rates | One battery elasticity, draft [barwick2025drive-e1]; no estimate record for PV, wind, nuclear or grid equipment |
| Production subsidy response | One study (US wind) [aldy2023investment-e1 to e3] |
| Infrastructure effects | One study (TVA) [kline2014local-e1 to e3] |
| Mineral price and supply elasticities, export-control damage | None |

Mechanisms with some estimates but fewer than three comparable ones: capital investment elasticity (Zwick, Criscuolo),
demand elasticity (Muehlegger; Wang and Houde), tariff pass-through (Fajgelbaum; Wang and Houde), input substitution
(Boehm, draft), knowledge spillovers (Bloom; Greenstone; Javorcik), cost trajectories (Kavlak; Helveston),
cross-border spillovers (Barwick et al.).

## 8. Verification backlog

1. **116 effect estimates** need researcher verification before any can reach `approved_for_model_calibration`. Start
   with the 16 still at `draft_extraction`: barwick2025drive-e1, bloom2013identifying-e3, boehm2019input-e1, e2,
   conconi2018final-e2, e3, gao2024national-e2, javorcik2004does-e2, kavlak2018evaluating-e2, wang2013economic-e1 to
   e3, wang2026incidence-e1 to e3, zwick2017tax-e3. Several of these sit under sector conclusions (battery learning,
   input substitution, solar tariff incidence).
2. Two estimates are verified further than their findings (validation warnings): barwick2025industrial-e4 and
   criscuolo2019causal-e2. Bring the findings to `source_checked` or explain.
3. **64 draft findings** need the independent second-pass check; **26 abstract findings** need full text (section 5).
4. Quality ratings are all `ai_provisional`; a researcher should re-rate at least internal validity and US
   applicability for the studies cited in the sector reviews.

## 9. The 15 most important research requirements

Ranked by (a) how much a NEIS product depends on the claim, (b) whether current evidence could reverse it, and (c) cost
of the next step. No ranking of instruments is implied.

| # | Requirement | Why it matters | NEIS product |
|---|---|---|---|
| 1 | Researcher-verify the 116 effect estimates, draft ones first | Nothing can be exported as a parameter until this happens; all PAM inputs are blocked | Portfolio Allocation Model; claim registry |
| 2 | Full-text extraction of the four priority-1 abstract-only studies (Gholz and Hughes; Li et al.; Lovering et al.; Wallsten) | Each is the only evidence on a sector question or half of a live contradiction | Sector reviews; C09, C11; IPS innovation and Secure cells |
| 3 | Test whether supply concentration predicts realised disruption damage (Barrot and Sauvagnat; Carvalho et al.; Caselli et al.; Mancheri et al.) | Concentration underpins exposure and need scores; the only corpus evidence (abstract-only) suggests it can overstate exposure, while Boehm shows short-run fragility | Opportunity and Security Indices; AIB supply depth; Yards & Fences Secure posture |
| 4 | Build evidence on critical-minerals instruments: stockpile releases, price floors, offtake-backed finance, buffer-stock history, joint stockpiles | Zero effectiveness evidence for instruments NEIS recommends in minerals memos and compacts | AIB Explorer (Critical Minerals compact); partnership and compact memos; PAM |
| 5 | Extract null and adverse leads on the main success cases (Kim, Lee and Shin; Lee; Beason and Weinstein; Irwin; Hanlon) | The corpus over-represents favourable HCI and infant-industry readings; C02 and C03 cannot be assessed fairly | Claim registry (C02, C03, C08); country briefs |
| 6 | Production-support evidence: price floors, CfDs, revenue guarantees, production tax credits beyond US wind, 45X | 47 of 52 rated pairs empty; the largest US outlays and the instruments most often proposed for scale-up | IPS; policy module; federal spending tracker context; PAM production subsidy response |
| 7 | International-coordination evidence (joint stockpiles, coordinated finance, sectoral and plurilateral agreements; Lashkaripour and Lugovskyy) | C13 and C14 rest on modelled leakage and theory; 8 of 11 subtypes have nothing | AIB Explorer; partnership memos; Strategic Compacts |
| 8 | Deployment-to-domestic-capability evidence (Nemet; Hoppmann et al.; Peters et al.; Johnson; 45X study) | C09 and the Accelerate posture assume deployment builds capability; corpus shows benefits leak abroad and an LCR that did not close the gap | Yards & Fences (Accelerate, deployment case tag); C09 |
| 9 | Grid-equipment sector search and extraction (transformer capacity, utility procurement, standardisation, domestic content, electrical-steel tariffs) | No sector evidence; the only transferable causal result (input tariffs) is adverse | AIB six-stage grid cells; IPS grid fit; Y&F fences on grid inputs |
| 10 | Resolve the nuclear cost-learning contradiction and add FOAK/advanced-reactor evidence | Determines whether any learning-based rationale applies to nuclear; `construction_risk` is the most uncovered barrier | Y&F nuclear cells; IPS nuclear fit; PAM learning rates and completion probability |
| 11 | De-risking finance: loan guarantees, first-loss, blended finance, export credit, political risk insurance (Allison 2012; LPO later cohorts) | Zero studies for five instruments; LPO evidence is a 2014 descriptive snapshot | AIB development partnerships; PAM public-finance additionality |
| 12 | Trade measures with and without capacity (washers, solar Section 201, input-tariff exporters, origin-rule Laffer curve) | C08 and fence recommendations depend on sequencing evidence that is static or single-episode | TRI module; fence tools; Y&F fences |
| 13 | Second-pass check of the 64 draft findings, prioritising those cited in sector conclusions | Several sector conclusions rest on draft findings (battery learning, Indian LCR share, solar welfare) | All products citing the Evidence Base |
| 14 | Resolve R&D-grant additionality (Wallsten vs Howell; Lach; Howell et al. 2021; Goldstein et al. 2020) | Innovation-family fit ratings assume additionality the corpus contests | IPS innovation instruments; PAM |
| 15 | Ecosystem instruments: supplier development, cluster coordination, workforce, manufacturing extension; and place-based nulls (Patrick; Neumark and Kolko; Lu, Wang and Zhu) | 40 of 46 infrastructure-ecosystem pairs empty; workforce has no evidence at all | Cluster and corridor work; IPS; country briefs |

## 10. What should not be done while these gaps stand

* Do not translate an IPS fit rating into an effectiveness statement; for 228 rated pairs there is no evidence either
  way.
* Do not transfer learning rates from solar modules or batteries to nuclear or grid equipment (see the sector reviews).
* Do not treat "no evidence" as "ineffective", or a favourable activity finding as evidence of productivity,
  additionality or net benefit.
* Do not pool estimates or calibrate PAM parameters from v0.1.0.
