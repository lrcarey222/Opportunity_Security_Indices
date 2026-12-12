# Research gaps and priorities

**Status: AI-provisional; not researcher-verified.** Evidence Base after extraction waves 2-3. Counts are from the
compiled tables in `outputs/evidence_base/` rebuilt on 2026-12-10 (sections 1, 2, 4, 8 and 9 recounted; other
sections keep their v0.1.0 text with short dated notes). The corpus is a purposive seed corpus, not a systematic
review, so "no evidence" below means "none in this corpus", not "none exists".

## 1. Where the evidence base stands

| Item | v0.1.0 (2026-12-09) | After waves 2-3 (2026-12-10) | Note |
|---|---|---|---|
| Studies | 57 | 177 | 22 studies now have at least one finding read only from an abstract |
| Findings | 242 | 735 | 171 favourable, 258 adverse, 87 null, 164 mixed, 55 mechanism only |
| Finding verification | 152 / 64 / 26 | 285 source_checked, 399 draft_extraction, 51 abstract_reviewed | **0 researcher-verified** |
| Effect estimates | 116 | 384 | 342 source_checked, 42 draft_extraction; **0 researcher-verified, 0 approved for model calibration** |
| Causal findings (QE, structural, experimental) | n/a | 237 | 164 QE, 71 structural, 2 experimental; 198 findings are descriptive |
| NEIS claims (C01-C14) | 14 | 14 | 339 new claim links (`linked_by: ai_extraction_wave2_3`); claim confidences are not re-curated in this document |
| PAM parameters model-ready | 0 | 0 | Nothing is researcher-verified, so nothing can be exported |

The adverse share rose from 24 to 35 percent of findings, mainly because waves 2-3 added audits of US programmes and
the null or contradicting leads requested in section 6.

## 2. Instrument x barrier gaps (from `gap_map.csv`)

The IPS ontology rates 295 Evidence Base instrument x barrier pairs as a fit. After waves 2-3, **141 have no evidence
at all** (was 228), 75 have only non-causal evidence (was 23), 26 rest on a single study (was 28) and 53 are "covered"
(two or more studies with causal evidence; was 16). Across all 607 pairs in `gap_map.csv` (rated or not): 141 no
evidence, 290 no causal evidence, 71 single study, 105 covered.

| Family | IPS-rated pairs | No evidence | No causal evidence | Single study | Covered |
|---|---|---|---|---|---|
| capital_finance | 90 | 45 | 8 | 9 | 28 |
| production_support | 52 | 26 | 20 | 4 | 2 |
| infrastructure_ecosystems | 46 | 26 | 8 | 5 | 7 |
| innovation | 38 | 20 | 14 | 1 | 3 |
| demand_creation | 41 | 14 | 20 | 2 | 5 |
| trade_security | 28 | 10 | 5 | 5 | 8 |
| **Total** | **295** | **141** | **75** | **26** | **53** |

Covered now includes, for the first time, production-support pairs (`production_tax_credit` and `feed_in_tariff`
against `operating_cost_disadvantage`) and demand-creation pairs (consumer subsidies, competitive auctions), plus
loan guarantees, export credit, development finance, public VC, cluster coordination, electricity infrastructure,
local content requirements and antidumping/CVD. "Covered" means at least two studies and some causal evidence; every
covered cell's synthesis category is still `mixed` or `conditional`, and most of the gain is audits and
descriptive studies, which move cells from "no evidence" to "no causal evidence" rather than to "covered".

Barriers with the most rated-but-unevidenced pairs now: `construction_risk` (16), `performance_risk` (15),
`limited_production_experience` (14), `limited_access_to_finance` (11), `operating_cost_disadvantage` (10),
`commercial_uncertainty` (9), then `high_upfront_capital`, `concentrated_upstream_supply`, `insufficient_scale` and
`weak_supplier_ecosystem` (8 each).

**Update 2026-12-10:** instruments with zero studies in any pair are now six: blended finance, first-loss capital,
political risk insurance, capacity reservation, manufacturing extension and conditional operating support. Price
floors, CfDs, revenue guarantees, investment screening, tariff-rate quotas, trusted-supplier requirements, supplier
development, workforce, FOAK support and demonstration grants now have at least one study, but most have no causal
evidence. The v0.1.0 list follows for reference.

v0.1.0 instruments with **zero synthesis-grade studies** (27): blended finance, export credit, first-loss capital, political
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

**Status of these five after waves 2-3 (2026-12-10):** (1) production support is still the weakest family with
causal evidence (2 of 52 pairs covered; no evaluation of 45X, CfDs or price floors, only audits and one historical
commodity-agreement review [gilbert1996international-f1, f3, draft]). (2) `construction_risk` remains the most
uncovered barrier, though overrun evidence is now extensive (DESC) [sovacool2014international-f1, draft;
nemet2018valley-f1]. (3) Concentrated upstream supply gained QE evidence on disruption propagation [barrot2016input-f2;
carvalho2021supply-f1] and on an export ban [kee2025nickel-f1], but none on stockpiles, screening for minerals or
diversification support. (4) De-risking finance gained loan-guarantee, export-credit and public-VC studies
[brown2017finance-f1; deblasio2018public-f4, draft; kurban2022does-f1; brander2015effects-f1]; first-loss, blended
finance and political risk insurance still have none. (5) Ecosystem instruments gained one supplier-development QE
study [arraiz2013supplier-f1, draft], cluster nulls [martin2011public-f2] and an abstract-only workforce review
[katz2022why-f1, abstract-only]; manufacturing extension still has none.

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

**Update 2026-12-10.** International coordination gained a little: binding tariff elimination under the ITA (QE)
[gnutzmannmkrtchyan2018peeling-f1, draft], the 1992 Airbus-Boeing subsidy agreement [irwin2004airbus-f2, draft],
informal allied chip-subsidy coordination [bown2024semiconductors-f5, draft] and foreign-investment screening
[eichenauer2024mild-f1]. Joint stockpiles, coordinated public finance and plurilateral industrial agreements still
have nothing. Critical minerals gained an export-ban QE study [kee2025nickel-f1, f2], full-text evidence on China's
restrictions [mancheri2019effect-f1 to f3] and a historical review of commodity agreements
[gilbert1996international-f1 to f4, draft]; price floors (consumer side), offtakes, stockpile releases and recycling
are still empty.

## 4. Missing sector evidence

Recounted 2026-12-10 by study technology tags (multi-sector studies count in each sector; not comparable with the
v0.1.0 "sector-specific" counts).

| Sector | Studies / findings | Causal findings (QE, STR, RCT) | Largest gap |
|---|---|---|---|
| Batteries and EVs | 35 / 143 | 33 (now including national US EV-credit structural evidence) | Any evaluation of manufacturing support (45X, 48C, megadeals, DOE grants) |
| Critical minerals | 13 / 47 | 3 (Indonesia nickel ban) | Stockpile releases, consumer price floors, offtake-backed finance, recycling |
| Grid equipment | 14 / 58 | 7 (none on equipment) | Any instrument evaluation for equipment: procurement, standardisation, GOES tariffs, domestic content |
| Nuclear and advanced thermal | 14 / 62 | 0 | Causal cost-learning evidence; FOAK and advanced-reactor support; fuel cycle; advanced thermal |
| Solar and wind | 43 / 181 | 29 | Manufacturing credits; offshore wind instruments; any durable manufacturing success case |
| Horizontal | most of the rest | most causal findings | Manufacturing extension; workforce (abstract-only); first-loss and blended finance |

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

**Update 2026-12-10.** 22 studies now carry `abstract_reviewed` findings (51 findings). Added in waves 2-3 and worth
full text first: Fisher and Loucks (2025), the only bounding re-estimate of IRA credit cost and the source of the
abatement-cost contradiction [fisher2025budgetary-f1 to f3]; Shimberg (2026), IRA employment [shimberg2026employment-f1,
f2]; Barwick et al. (2024), EV attribute subsidies [barwick2024attributebased-f1 to f3]; Beason and Weinstein (1996)
and Irwin (2000), success-case nulls [beason1996growth-f1, f2; irwin2000did-f1, f2]; Katz et al. (2022), the only
workforce evidence [katz2022why-f1 to f3]. Also abstract-only: CBO (2022) CHIPS score, Goldstein et al. (2020),
Felbermayr and Yalcin (2013), Mast (2020), Shi and Xiong (2026), Probst et al. (2021) and one Head, Mayer and Melitz finding. Gholz and
Hughes is now partly offset by the full-text Mancheri et al. case.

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

**Update 2026-12-10: leads extracted in waves 2-3** (mark them in `citation_leads.csv`): rank 1 (Kim, Lee and Shin:
`kim2021plantlevel`), rank 2 in part (Beason and Weinstein; Lee 1996 still outstanding), rank 3 (all three nuclear
studies), rank 4 (Barrot and Sauvagnat; Carvalho et al.; Caselli et al.), rank 5 (Mancheri et al.), rank 6 in part
(Irwin 2000; Hanlon outstanding), rank 9 in part (Xing et al., published 2021 version), rank 11 (Flaaen et al.; Amiti
et al.; Head, Mayer and Melitz; Handley et al. outstanding), rank 13 in part (Goldstein et al. 2020, abstract-only) and rank 15
in part (the 2015 independent AMC evaluation as `bcg2015advance`). Still outstanding: ranks 7, 8, 10, 12, 14 and 16.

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

Recounted 2026-12-10.

1. **384 effect estimates** need researcher verification before any can reach `approved_for_model_calibration`: 342
   are `source_checked` by the AI pass and await a researcher; 42 are still `draft_extraction` (the 16 v0.1.0 drafts
   listed in the previous version, plus new ones). Start with estimates under US causal conclusions (Energy Community,
   CHIPS labour markets, Allcott et al.) and sector bottom lines.
2. **399 draft findings** need the independent second pass. Many sit under the US review's activity and reversal
   statements (Clean Investment Monitor, CRS, OBBBA scoring, OIG and GAO reports) and under the CHIPS employment
   contradiction [erten2025employment-f1, draft].
3. **51 abstract-only findings** (22 studies) need full text (section 5).
4. Quality ratings are all `ai_provisional`; a researcher should re-rate at least internal validity and US
   applicability for studies cited in the sector reviews and the US review.
5. `scripts/50 --check` now reports 155 "estimate verified further than its finding" warnings (2 in v0.1.0): the AI
   pass checked estimates whose findings are still draft. Check those findings first; it is the cheapest backlog item.
6. The 339 claim links and 116 curation notes from waves 2-3 are AI-made and need researcher review before claim
   confidences change.

**Remaining Newsroom requests** (`discovery/newsroom_request_list.csv`, matched to the corpus by study id or DOI on
2026-12-10): of 190 listed studies, 88 are now in the corpus. Of 56 rows needing a Newsroom request, 22 are in the
corpus and **34 remain** (8 priority 1, 20 priority 2, 6 priority 3). Priority-1 requests still outstanding include
Lee (1996) (NR-001), Strategic Petroleum Reserve drawdowns (NR-006), commodity agreements (NR-009), manufacturing
extension evaluation (NR-014), subsidy competition for firms (NR-015), MDB mobilisation (NR-020), regional investment
grants (NR-021) and an interconnection study (NR-022). About 66 free-copy studies are also not yet extracted. The
match may miss records whose ids or DOIs differ; reconcile before reissuing the list.

## 9. The 15 most important research requirements

Revised 2026-12-10. Ranked by (a) how much a NEIS product depends on the claim, (b) whether current evidence could
reverse it, and (c) cost of the next step. No ranking of instruments is implied.

**Filled or largely filled by waves 2-3** (removed from the list): null leads on the main success cases (old #5:
Kim, Lee and Shin; Beason and Weinstein; Irwin 2000 extracted, Lee 1996 and Hanlon outstanding); trade measures with
and without capacity (old #12: Flaaen et al., Amiti et al., Head, Mayer and Melitz, Freund et al. extracted).
**Partly filled:** concentration versus realised disruption (old #3), critical-minerals instruments (old #4),
de-risking finance (old #11), ecosystem instruments (old #15), deployment-to-capability (old #8).

| # | Requirement | Why it matters | NEIS product |
|---|---|---|---|
| 1 | Researcher-verify the 384 effect estimates, starting with those under US causal and sector conclusions | Nothing can be exported as a parameter until this happens | Portfolio Allocation Model; claim registry |
| 2 | Second-pass check of the 399 draft findings, prioritising those cited in the US review and sector bottom lines | Most US activity, reversal and audit statements rest on draft findings | US brief; policy module; all products citing the Evidence Base |
| 3 | Ex-post evaluation of IRA manufacturing credits (45X, 48C), DOE manufacturing grants and LPO lending, with plant operation data | The largest US industrial outlays still have audits and trackers only; inframarginality is unknown | IPS US cells; policy module; federal spending tracker; PAM |
| 4 | Resolve the US contradictions: Energy Community QE versus descriptive baselines; Erten et al. versus Wu on CHIPS jobs; model abatement costs versus Fisher and Loucks (full text needed) | These decide whether place-based bonuses and fab grants raised local outcomes and whether IRA power credits passed a cost test | US brief; policy module; IPS US cells |
| 5 | Critical-minerals instruments: stockpile releases (NR-006), consumer price floors, offtake-backed finance, joint stockpiles | Still no effectiveness evidence; the only price-stabilisation evidence is adverse and historical | AIB Explorer (Critical Minerals compact); partnership and compact memos; PAM |
| 6 | Production support beyond the US PTC: CfDs, revenue guarantees, conditional operating support, price floors | 2 of 52 rated pairs covered; these are the instruments proposed for scale-up | IPS; policy module; PAM production subsidy response |
| 7 | Outcome tracking for IIJA and CHIPS awards (NEVI, GRIP, H2Hubs, fabs): operation, cancellation, reinstatement | Audits show delivery gaps and reversal; nothing yet measures operating assets | Federal spending tracker; US brief; change layer |
| 8 | Apply disruption-propagation evidence to exposure scoring (input specificity, upstream links) and find mineral-specific disruption cases | QE evidence now shows specific inputs propagate; the indices weight concentration | Opportunity and Security Indices; AIB supply depth; Y&F Secure posture |
| 9 | International-coordination evidence: joint stockpiles, coordinated finance, plurilateral agreements; Lashkaripour and Lugovskyy | C13 and C14 still rest on modelled leakage, theory and a few trade-agreement cases | AIB Explorer; partnership memos; Strategic Compacts |
| 10 | Deployment-to-domestic-capability (NR-075 to NR-079; Johnson) | Germany's demand-led solar build-up collapsed; C09 and the Accelerate posture need more than one case | Yards & Fences (Accelerate, deployment case tag); C09 |
| 11 | Grid-equipment instrument evaluation (procurement, standardisation, GOES tariffs, DPA transformer use) | Constraints are now described; no instrument is evaluated | AIB six-stage grid cells; IPS grid fit; Y&F fences |
| 12 | Full text for priority abstract-only studies (Li et al.; Lovering et al.; Wallsten; Fisher and Loucks; Shimberg; Katz et al.) | Each is the only or contested evidence on a live question | Sector reviews; US review; C09, C11 |
| 13 | Nuclear: causal cost-learning evidence and FOAK or advanced-reactor support | The contradiction narrowed to "learning only in standardised series" (ASSOC); `construction_risk` is the most uncovered barrier | Y&F nuclear cells; IPS nuclear fit; PAM learning rates and completion probability |
| 14 | Resolve R&D-grant and consortium additionality (Wallsten vs Howell; SEMATECH crowding out; Goldstein et al. full text; Lach) | Innovation-family fit ratings assume additionality the corpus contests | IPS innovation instruments; PAM |
| 15 | Ecosystem instruments: manufacturing extension (NR-014), workforce (full text), place-based nulls (Patrick; Neumark and Kolko) | Supplier development rests on one study; manufacturing extension has none | Cluster and corridor work; IPS; country briefs |

## 10. What should not be done while these gaps stand

* Do not translate an IPS fit rating into an effectiveness statement; for 141 rated pairs there is no evidence either
  way.
* Do not transfer learning rates from solar modules or batteries to nuclear or grid equipment (see the sector reviews).
* Do not treat "no evidence" as "ineffective", or a favourable activity finding as evidence of productivity,
  additionality or net benefit.
* Do not pool estimates or calibrate PAM parameters until estimates are researcher-verified.
