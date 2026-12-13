# Research gaps and priorities

**Status: AI-provisional; not researcher-verified.** Evidence Base after extraction wave 5 and the targeted
discovery round of 2026-12-12. Counts are from the compiled tables in `outputs/evidence_base/` as of 2026-12-12
(sections 1, 2, 4, 7, 8 and 9 recounted or revised; section 6b is new; other sections keep earlier text with dated
notes). The corpus is a purposive seed corpus, not a systematic review, so "no evidence" below means "none in this
corpus", not "none exists", and never "ineffective".

## 1. Where the evidence base stands

| Item | v0.1.0 (2026-12-09) | After waves 2-3 (2026-12-10) | After waves 4-5 and discovery (2026-12-12) | Note |
|---|---|---|---|---|
| Studies | 57 | 177 | 241 | 64 added (17 in wave 4, 41 in wave 5, 6 from the targeted discovery); 31 studies have at least one abstract-only finding |
| Findings | 242 | 735 | 993 | 220 favourable, 342 adverse, 129 null, 236 mixed, 66 mechanism only |
| Finding verification | 152 / 64 / 26 | 285 / 399 / 51 | 285 source_checked, 633 draft_extraction, 75 abstract_reviewed | **0 researcher-verified**; every wave 4-5 finding is draft or abstract-only |
| Effect estimates | 116 | 384 | 508 | 461 source_checked, 47 draft_extraction; **0 researcher-verified, 0 approved for model calibration** |
| Causal findings (QE, structural, experimental) | n/a | 237 | 314 | 237 QE, 75 structural, 2 experimental; 262 descriptive, 162 associational, 100 modelled |
| Instrument attribution | n/a | n/a | 488 package, 196 primary, 5 single, 304 unrecorded | 114 of 314 causal findings are package-attributed and cannot be credited to one instrument |
| NEIS claims (C01-C14) | 14 | 14 | 14, now typed | Normative principle, theoretical mechanism, methodological hypothesis or empirical claim, each with a tested formulation (`NEIS_CLAIM_ASSESSMENT.md`) |
| PAM parameters | 30 | 31 | 42 (37 observed_estimate, 5 data_gap) | **0 model-ready, 0 approved**; 11 added 2026-12-12 |

The adverse share is now 34 percent of findings (35 after waves 2-3). Waves 4-5 added causal nulls on place-based
and capital-tax instruments [neumark2010enterprise-f1; yagan2015capital-f1], on the electoral payoff of IRA
investment [muller2025big-f1; miao2026green-f1] and US audits, and the discovery round targeted manufacturing additionality, where the evidence is mainly favourable on activity and null
on productivity (section 9, row 2).

## 2. Instrument x barrier gaps (from `gap_map.csv`, attribution-aware)

**Method change, 2026-12-12.** The gap map now credits a finding to an instrument only when the finding's
`instrument_attribution` is `single` or `primary` (or its policy case has one instrument). A `package` finding,
whose effect belongs to a bundle, is reported as `package_evidence_only` and never decides an instrument's status
(`EVIDENCE_QUALITY_FRAMEWORK.md` section 5). This corrects the earlier counts, which credited bundle results
(Empowerment Zones, ARRA, IRA, CHIPS, Chinese SEZs) to every instrument in the bundle. The fall in "covered" pairs
below is therefore a correction, not lost evidence, and the 2026-12-10 counts are not comparable.

Package-only is a gap for **instrument-level** fit ratings. It is not a gap for package-level claims (C07, C10):
the bundle's effect is evidence about the bundle.

The IPS ontology rates 295 Evidence Base instrument x barrier pairs as a fit. **127 have no evidence at all, 102
have package evidence only, 37 have instrument-level evidence but none causal, 14 rest on a single study and 15 are
"covered"** (two or more studies crediting the instrument, some causal). Across all 661 pairs in `gap_map.csv`
(rated or not, now including the `international_coordination` and `cross_cutting` families): 127 no evidence, 394
package only, 85 no causal evidence, 30 single study, 25 covered.

| Family | IPS-rated pairs | No evidence | Package only | No causal evidence | Single study | Covered |
|---|---|---|---|---|---|---|
| capital_finance | 90 | 40 | 26 | 12 | 3 | 9 |
| production_support | 52 | 20 | 22 | 8 | 1 | 1 |
| infrastructure_ecosystems | 46 | 26 | 14 | 3 | 2 | 1 |
| demand_creation | 41 | 13 | 19 | 5 | 3 | 1 |
| innovation | 38 | 19 | 12 | 4 | 2 | 1 |
| trade_security | 28 | 9 | 9 | 5 | 3 | 2 |
| **Total** | **295** | **127** | **102** | **37** | **14** | **15** |

The 15 covered rated pairs are capital grants (high upfront capital; limited access to finance), concessional loans
(high cost of capital; limited access to finance), loan guarantees and development finance (limited access to
finance), place-based incentives (three barriers), applied R&D grants (technical uncertainty), cluster coordination
(coordination failure), consumer subsidies and feed-in tariffs (operating-cost disadvantage), and tariffs
(concentrated upstream supply; foreign trade distortion). Every one is synthesis category `mixed`; none is
`supported`. Nine of the 15 are capital finance or place-based instruments.

Barriers with the most rated pairs that have no evidence at all: `construction_risk` (15),
`limited_production_experience` (14), `performance_risk` (14), `operating_cost_disadvantage` (10),
`limited_access_to_finance` (10), `commercial_uncertainty` (9), `weak_supplier_ecosystem` (8),
`concentrated_upstream_supply` (7).

**Instruments with no instrument-level evidence (31).** Nothing at all (5): capacity reservation, conditional
operating support, first-loss capital, manufacturing extension, political risk insurance. Evaluated only inside
packages (26): output subsidies, operating-cost subsidies, price floors, revenue guarantees, long-term offtake,
demand aggregation, mandates, performance standards; FOAK project support, basic research funding, public research
labs, shared testing and certification, technology transfer; shared industrial infrastructure, industrial parks and
SEZs, logistics and transport infrastructure, permitting reform, regional development programmes, charging
infrastructure; blended finance; tariff-rate quotas, trusted-supplier requirements; joint stockpiles, joint
procurement, coordinated trade restrictions, international R&D collaboration. Contracts for difference, production
tax credits, export credit, public venture capital, AMCs, competitive auctions, local content requirements and
technology demonstration grants now have instrument-level findings but none causal.

**Most consequential gaps for NEIS products (revised 2026-12-12):**

1. **Production support.** Output subsidies, operating-cost subsidies, price floors and revenue guarantees are
   package-only; production tax credits and CfDs have no causal instrument-level evidence beyond the US wind
   comparison [aldy2023investment-f1]. 45X, the largest US manufacturing outlay, has no evaluation (only a CRS
   tracker and JCT score [crs2026section-e1, e2]).
2. **`construction_risk` and `performance_risk` (29 empty rated pairs).** The binding barriers for FOAK plants,
   nuclear, large grid assets and mines. Overrun evidence is descriptive [gilbert2017cost-f1; ccomptes2025filiere-e1, e2].
3. **Critical-minerals security instruments.** Strategic stockpiles have one instrument-level pair with no causal
   evidence; joint stockpiles, price floors and trusted-supplier rules are package-only. The quantitative evidence is
   a firm-level inventory buffer [lafrognejoussier2022supply-f3], modelled stockpile purchases with co-product price
   effects [brown2018simulating-f1] and a modelled valuation of one price-floor deal [deese2026concentrating-f1].
4. **De-risking finance.** First-loss capital and political risk insurance have nothing; blended finance is
   package-only; public VC evidence is associational and adverse [brander2010government-f1 to f3].
5. **Ecosystem and shared-infrastructure instruments.** Manufacturing extension has nothing; shared industrial
   infrastructure, SEZs and logistics infrastructure are package-only; supplier development rests on one study
   [arraiz2013supplier-f1, draft].

The pre-2026-12-12 counts and the v0.1.0 list of 27 zero-study instruments are in this file's git history
(commit 424fa91f).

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

**Update 2026-12-12.** The `international_coordination` family is now in the gap map (31 pairs; it has no
IPS ratings, so only pairs with findings appear): 21 have package evidence only (coordinated public finance,
coordinated trade restrictions, international R&D collaboration, joint procurement, joint stockpiles, sectoral
agreements), 7 have only non-causal evidence (coordinated public finance, mutual recognition, reciprocal market access) and 3 rest
on single studies (plurilateral industrial agreements, sectoral agreements). Waves 4-5 and the discovery round added
evidence on the *unilateral* side of the comparison rather than on coordination itself: same-product subsidy matching
among China, the EU and the US (descriptive; cannot separate reaction from common targeting)
[evenett2024return-f1, f2]; unilateral chip export controls that leaked through third-country suppliers
(qualitative) [bown2020united-f1] and, per an abstract, redirected innovation away from US-led technology routes
[liu2026export-f1 to f3, abstract only]; and allied subsidy co-location without coordination rules
[bown2024semiconductors-f5, draft]. No study compares coordinated strategies against unilateral intervention,
national self-sufficiency and open markets on the same outcome; that comparison is modelled only
[barwick2025drive-f4; bartelme2025textbook-f2]. Burden-sharing and incentive compatibility have no empirical
evidence. Critical minerals gained a modelled valuation of the DoD-MP Materials price-floor, offtake and equity
package [deese2026concentrating-f1 to f4] and a model of stockpile purchases under co-production
[brown2018simulating-f1]; stockpile releases, offtake-backed finance and recycling are still empty, and three
stockpiling studies are shortlisted (section 6b).

## 4. Missing sector evidence

Recounted 2026-12-12 by study technology tags (multi-sector studies count in each sector; critical minerals includes
rare earths; solar and wind counts studies tagged either). The package column counts causal findings that belong to
bundles.

| Sector | Studies / findings | Causal findings (of which package-attributed) | Added in waves 4-5 | Largest gap |
|---|---|---|---|---|
| Batteries and EVs | 41 / 167 | 39 (8) | IRA electoral studies, CRS 45X tracker, DOE OIG | Any evaluation of manufacturing support (45X, 48C, megadeals, DOE grants) |
| Critical minerals | 17 / 66 | 3 (0) | DoD-MP valuation (modelled), stockpile model, NIPO subsidy matching | Stockpile releases, price floors, offtake-backed finance, recycling: no causal evidence |
| Grid equipment | 20 / 82 | 13 (9) | Section 232 GOES/transformer report (descriptive), interconnection costs, DOE OIG | Any instrument evaluation for equipment: procurement, standardisation, GOES tariffs, domestic content |
| Nuclear and advanced thermal | 16 / 71 | 0 | Flamanville/EPR2 audit, global overrun data (descriptive) | Causal cost-learning evidence; FOAK and advanced-reactor support |
| Solar and wind | 56 / 237 | 46 (22) | German FiT abatement cost, Energy Community QE, IRA electoral studies | Manufacturing credits; any durable manufacturing success case |
| Semiconductors | 31 / 126 | 26 (11) | Japan JASM/Rapidus subsidies, SIA workforce projection, export-control studies | Ex-post evaluation of CHIPS fab grants beyond local labour markets |
| Green hydrogen | 13 / 53 | 0 | Electrolyser scale-up probabilities (modelled), GAO on OCED hubs | Any causal evidence; hub outcome tracking |
| Horizontal | most of the rest | most causal findings | Regional grants, enterprise zones, R&D crowding out, workforce meta-analysis | Manufacturing extension; first-loss and blended finance |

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

**Update 2026-12-12.** 31 studies now carry `abstract_reviewed` findings (75 findings). Added in waves 4-5 and the
discovery round, in priority order for full text:

| Study | Findings | Why it matters | Priority |
|---|---|---|---|
| Cerqua and Pellegrini (2014) | cerqua2014subsidies-f1 to f3 | Multiple-RDD test of capital subsidies separating activity from productivity; open access, so full text is cheap | 1 |
| Liu, Ruan and Zheng (2026), export controls | liu2026export-f1 to f3 | Only causal evidence that unilateral controls redirect innovation away from US-led routes; bears on C04, C14 and Secure fences | 1 |
| Brown and Eggert (2018), rare-earth policy model | brown2018simulating-f1 to f4 | Only model of stockpile purchases under co-production | 2 |
| Devereux, Griffith and Simpson (2007) | devereux2007firm-f1 to f3 | Grants least effective where no industrial base exists: a prerequisite, not a complementarity (C07, C10) | 2 |
| GAO (2024), OCED clean energy demonstrations | gao2024clean-f1 to f3 | Institutional capacity of the hydrogen-hub and CCS programmes (C12) | 2 |
| Lach (2002), published version | lach2002subsidies-f5 | Published average effect insignificant; the parameter uses the working paper (P-rd_subsidy_private_rd_crowd_in) | 2 |
| Brander, Egan and Hellmann (2010) | brander2010government-f1 to f3 | Canadian public-VC evidence (adverse, associational) | 3 |
| Doblinger, Surana and Anadon (2019) | doblinger2019governments-f1, f2 | Government alliances and start-up patenting (associational) | 3 |
| Pinkovskiy (2009) | pinkovskiy2009growth-f1, f2 | Replication of the Beason-Weinstein Japan null (C02, C03) | 3 |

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

**Update 2026-12-12: leads extracted in waves 4-5:** rank 12 (Yagan: `yagan2015capital`), rank 13 in part (Lach:
`lach2002subsidies`; David, Hall and Toole: `david2000public`), rank 14 in part (Neumark and Kolko; Lu, Wang and Zhu;
Aitken and Harrison; Patrick outstanding) and rank 16
in part (Best et al., published 2023 as `best2023individuals`). Still outstanding: ranks 7 (Lashkaripour and
Lugovskyy; its successor on trade policy and climate is shortlisted in section 6b), 8, 10, and parts of 2, 6, 13 to 16.

## 6b. Targeted discovery, 2026-12-12

The discovery round searched for evidence on the user's seven priority areas rather than expanding the corpus
generally. 35 items were shortlisted (priority 1 = extract next). Seven are now in the corpus: six extracted today
and one already extracted in wave 4. Titles are given because authorship of unextracted items has not been checked.

| Area | In the corpus | Shortlisted, not yet extracted (priority; access) | What it would test |
|---|---|---|---|
| (a) Manufacturing additionality and competitiveness | `siegloch2025spillover` (German regional grants, causal; cost per job, spillovers, no wage effect); `cerqua2014subsidies` (Law 488 multiple RDD; abstract only, full text open); `garin2025longrun` (WWII public plants, long-run earnings; draft) | "How are growth and productivity in private firms affected by public subsidy?" (2011, P1, paywalled); "Evaluating the impact of investment incentives: Italy's Law 488/1992" (2006, P2, timing and displacement); "The impact of state aid on the survival and financial viability of aided firms" (2017, P2); "Equilibrium Effects of Firm Subsidies" (AER 2019, P2, general-equilibrium crowd-out) | Whether capital subsidies raise productivity and survival, not only activity; displacement and GE crowd-out |
| (b) Critical-minerals security instruments | `deese2026concentrating` (DoD-MP package valuation; modelled, not peer reviewed) | "The Roles of Public and Private Storage in Managing Oil Import Disruptions" (1982, P2, theory, paywalled); "Strategic stockpiling of critical minerals as public policy: a bibliometric mapping" (2026, P2); "The allocation gap: allied stockpiling and Australia's critical minerals strategic reserve" (2026, P2) | Stockpile design and release rules, public versus private storage, allied allocation; none is an effectiveness evaluation |
| (c) Shared industrial infrastructure | none | "How Do Electricity Shortages Affect Industry? Evidence from India" (AER 2016, P2); "Highway to Success: the Golden Quadrilateral" (EJ 2016, P2); "Toward Economically Dynamic Special Economic Zones in Emerging Countries" (2019, P2); "Factors driving the decarbonisation of industrial clusters: a rapid evidence assessment" (2023, P2); "Powering Up Productivity: electrification and US manufacturing" (NBER 2020, P3); "The local impact of containerization" (JUE 2021, P3) | Productivity returns to power reliability, corridors and ports; SEZ and cluster-hub design conditions |
| (d) Complementarities and sequencing | `guerzoni2015demandside` (subsidies plus innovative procurement; associational, interaction not identified) | "Characterizing the policy mix and its impact on eco-innovation: a patent analysis" (2017, P2); "Policy mix or policy mess? cross-instrumental policy mix and eco-innovation in German firms" (2020, P2); "Are industrial policy instruments effective? A review of the evidence in OECD countries" (OECD STI paper 128, 2022, P2) | Whether any design identifies an interaction effect, as opposed to prerequisites |
| (e) Institutional design | none | "America, Jump-Started: World War II R&D" (AER 2023, P2); "The World War II Crisis Innovation Model" (Research Policy 2023, P2); "Two to Tango: public-private collaboration for productive development policies" (IDB 2016, P2); GAO-16-699 on critical raw materials supply risk (2016, P2); "Modern industrial policy and public-private councils at the subnational level: Mexico" (IDB 2016, P3); "Special Deals with Chinese Characteristics" (NBER Macro Annual 2020, P3) | Mission agencies, public-private councils, federal minerals coordination; first- and second-best US arrangements |
| (f) Political durability | `muller2025big` (IRA investment, no detectable 2024 electoral reward; preprint) | "How to Get Coal Country to Vote for Climate Policy: a just transition agreement" (APSR 2024, P2); "Winning coalitions for climate policy" (Science 2015, P2); "The politics of American clean energy and climate policy: why the IRA passed" (2026, P3) | Whether compensation or coalition design, rather than local investment alone, buys durability |
| (g) International coordination | `evenett2024return` (NIPO subsidy matching; descriptive) | "Can Trade Policy Mitigate Climate Change?" (Econometrica 2025, P1, paywalled); "Carbon Border Adjustments, Climate Clubs, and Subsidy Races When Climate Policies Vary" (JEP 2023, P2); "Economic costs of friendshoring" (World Economy 2024, P2) | Coordinated versus unilateral versus open-market outcomes; club design; costs of allied-only sourcing (C13, C14) |

What the extracted items change is summarised in section 9 and in the parameters added on 2026-12-12 (section 7).
Two discovery items need care before use: the CEEPR commentary is a modelled valuation whose authors recommend a
specific alternative design [deese2026concentrating-f5], and both IRA electoral studies are preprints.

## 7. Parameters lacking estimates (PAM)

No parameter is model-ready and none is approved. The registry (`data/evidence_base/curated/parameters.yml`) has 42
entries after 2026-12-12: 37 `observed_estimate` (a corpus estimate, values and units as reported) and 5 `data_gap`;
every one is `human_approval_status: not_reviewed`. Only a named researcher can approve a parameter.

**Added 2026-12-12** (all `observed_estimate`, `not_reviewed`; "package" = the effect belongs to a bundle):

| Parameter | Value as reported | Evidence | Attribution | Main caveat |
|---|---|---|---|---|
| P-cost_per_job_regional_grant | $22,667 per job (author cases $15,000-28,000) | Causal plus accounting [siegloch2025spillover-e2] | primary | Working-paper numbers; high-unemployment regions; activity only |
| P-place_based_productivity_effect | 0.015 log TFP against 0.579 log capital | Causal [lu2019place-e4, e1] | package | Above-scale firms; gain from net entry |
| P-public_plant_longrun_earnings | $1,172 per year (2020 $) | Causal [garin2025longrun-e1] | package | Draft estimate; manufacturing share converged by about 1990 |
| P-rd_subsidy_private_rd_crowd_in | 0.41 private R&D dollars per subsidy dollar | Associational [lach2002subsidies-e2] | unrecorded | Published version insignificant; DiD null |
| P-domestic_preference_welfare_cost_per_job | $132,142 per job | Modelled [bombardini2024increasing-e2] | primary | No uncertainty bands; current BAA rules, not a targeted preference |
| P-inventory_buffer_effect | 0.053 log exports (95% bounds 0.001-0.106) | Causal [lafrognejoussier2022supply-e3] | no policy | Firm inventories, not public stockpiles |
| P-mineral_price_floor_package_subsidy_intensity | 90% of capex (50-160 across price scenarios) | Modelled [deese2026concentrating-e2] | package | One deal; commentary, not peer reviewed |
| P-green_public_spending_employment | 25.5 jobs per year per $1m gross; net lower bound -3.3 | Causal with pre-trends [popp2021employment-e1, e2] | package | Gross is not net; slack economy |
| P-workforce_programme_employment_effect | 0.19 SD at 2+ years (0.04 within a year) | Synthesis [card2018what-e2, e1] | unrecorded | Pooled programme types; not manufacturing-specific |
| P-investment_electoral_effect | 0.153 pp (95% CI -0.10 to 0.41) | Causal [muller2025big-e1; miao2026green-e1] | package | Preprints; no detectable reward, not "no effect" |
| P-deployment_subsidy_abatement_cost | 812 EUR/t solar (500-1,298 across offset scenarios; wind 107-235) | Causal ex post [abrell2019carbon-e1, e2] | unrecorded | Static average cost; excludes learning spillovers |

**Updated with waves 4-5 comparators:** capital investment elasticity (a dividend-tax null, a different channel
[yagan2015capital-e1]); investment additionality (manufacturing comparators, none convertible to a share);
disruption effects (French lockdown exposure [lafrognejoussier2022supply-e1, e2]); project completion (commercial
abandonment and overrun base rates, by analogy only); capital-grant employment response (German and UK causal
designs agree on scale, about 1 percent of manufacturing employment per point of maximum grant rate
[siegloch2025spillover-e1; criscuolo2019causal-e1]); place-based zone employment (US estimates now span -0.012 to
0.179 [neumark2010enterprise-e1; busso2013assessing-e1]); local-content cost premium (no detectable price cost of a
procurement preference [best2023individuals-e2]); early-stage grants (open-topic design effect [howell2025opening-e1]).

**Still data gaps (5):** public-finance additionality (Waves 4-5 add productivity and associational evidence, not
investment per public dollar); interaction effects (the one policy-mix estimate does not identify an interaction
[guerzoni2015demandside-f4]); administrative costs; cross-border spillovers (subsidy matching is not a benefit share
[evenett2024return-f1]); cost trajectories. **Mechanisms with no parameter at all:** mineral price and supply
elasticities and export-control damage; effects of strategic stockpile releases; completion probability for
supported manufacturing plants; productivity or competitiveness effects of manufacturing production credits;
learning rates for nuclear, grid equipment and hydrogen; any coordination dividend from allied arrangements
(modelled only); burden-sharing shares.

## 8. Verification backlog

Recounted 2026-12-12.

1. **508 effect estimates** need researcher verification before any can reach `approved_for_model_calibration`: 461
   are `source_checked` by the AI pass and 47 are `draft_extraction`.
2. **274 estimates are checked further than their findings** (`verification_order` warnings in `scripts/50 --check`;
   155 on 2026-12-10). Every wave 4-5 finding is draft or abstract-only. Checking these findings is the cheapest item.
3. **633 draft findings** need the independent second pass; **75 abstract-only findings** (31 studies) need full text
   (section 5).
4. Quality ratings are all `ai_provisional`. The 191 wave 4-5 claim links were re-assessed by an AI pass (160 kept,
   21 changed, 10 dropped; `NEIS_CLAIM_ASSESSMENT.md`) and still need researcher review before confidences change.

**Researcher queue for the parameters and recommendations most exposed (ranked).** Locations are from
`effect_estimates.csv` and `findings.csv` (`source_location`, `check_note`). The review pack in
`outputs/evidence_base/review_pack/` was built on 2026-12-11; rebuild it (`scripts/60_evidence_review_pack.R`) so it
includes wave 5 and the discovery studies.

| # | Items | Location | Verify | Why it ranks here |
|---|---|---|---|---|
| 1 | siegloch2025spillover-e1, e2; f1, f4 | ECONtribute DP 210: Section 4.2 p. 15; Appendix Table C.3 p. 66; Section 6.1 pp. 25-26, Figure 6 | Re-check every number against the AEJ: Policy 2025 version (only the working paper was read); confirm the cost-per-job cases | Strongest causal manufacturing-additionality and cost-per-job evidence; C10, C11; two parameters |
| 2 | criscuolo2019causal-e1; f4 | Table 4 panel A col. 4, p. 42; Table 11 panel E, p. 49 | Confirm the IV coefficient and the TFP null | The other half of the grant-rate comparison; activity without productivity |
| 3 | lu2019place-e1 to e4; f2, f3 | Table 3 panel B cols. 1-6, p. 342; Table 7 panel B, p. 350 | Confirm the TFP sample (above-scale firms) and the net-entry decomposition | Only zone estimate measuring productivity next to activity |
| 4 | garin2025longrun-e1; f1, f2, f5 | Table I col. 3; Figures IV and VI; Section VIII.B | The estimate is draft: check against the article PDF (the AI check used an HTML excerpt) | Long-run competitiveness of public plant investment; distributional result |
| 5 | lafrognejoussier2022supply-e1 to e3; f2, f4 | Section 4.2, p. 191 and Figure 7 | Confirm the triple difference and the diversification null | Secure posture: buffers versus diversification; concentrated-input exposure scoring |
| 6 | deese2026concentrating-e1, e2; f1 to f3 | p. 5 (subsidy outcomes and scenario bounds); p. 10 (capex share) | Confirm scenario assumptions (12.5 percent market rate, price paths) and the capex denominator | Only quantitative evidence on a minerals price floor; Critical Minerals compact |
| 7 | muller2025big-e1; miao2026green-e1; morton2026electoral-e1 | Muller Table 1 col. 2, p. 11; Miao Table 3 col. 1, p. 16 | Check current preprint versions; resolve Morton's scale ambiguity | Political durability; the only quantitative evidence |
| 8 | bombardini2024increasing-e2, e3; best2023individuals-e1 to e3 | Bombardini Table 2 panel A, p. 32 | Confirm e3 (draft) and the local-public-goods variant | Cost of domestic-content fences and procurement preferences |
| 9 | popp2021employment-e1, e2; ashenfarb2024placebased-e1 to e3 | Popp Table 2, p. 25 | Confirm the pre-trend correction; check the Energy Community working-paper estimates for a newer version | Gross versus net job claims in US place-based and green spending |
| 10 | bistline2025inframarginal-e2; f2 | Table 3 col. 3, p. 21; Section 3.3, p. 22 | Confirm that the price response depends on queue controls | The only additionality share in the registry |

**Remaining Newsroom requests:** see `NEWSROOM_REQUEST_LIST_2.md` for the round-2 list built from screened citation
leads. The 2026-12-10 position on round 1 (34 requests outstanding, 8 priority 1) has not been recounted.

## 9. The 15 most important research requirements

Revised 2026-12-12 around the seven priority areas set for this review. Ranked by (a) how much a NEIS recommendation
or PAM parameter depends on the answer, (b) whether evidence could reverse it, and (c) the cost of the next step. No
ranking of instruments is implied, and a gap is never a finding that an instrument fails.

**What waves 4-5 and the discovery round changed.** (i) On manufacturing additionality, every causal study that
measures both activity and productivity finds activity gains and small or null productivity gains
[criscuolo2019causal-f4; lu2019place-f3; siegloch2025spillover-f1, f2; cerqua2014subsidies-f2, abstract only;
lagedesousa2018relaxing-f2, draft]. Productivity is rarely measured and the estimates are imprecise, so this
qualifies, rather than contradicts, the case for manufacturing support: it is evidence that activity effects should
not be read as competitiveness effects. (ii) Two independent causal designs agree on the employment response to
regional grant generosity (about 1 percent per point [siegloch2025spillover-e1; criscuolo2019causal-e1]). (iii) Local
investment did not produce a detectable electoral reward and did not prevent the 2025 repeal [muller2025big-f1;
miao2026green-f1; morton2026electoral-f4]. (iv) The only identified-design evidence on buffers favours inventories
over supplier diversification for short shocks [lafrognejoussier2022supply-f2, f3]. (v) Package findings now count
only for packages, which leaves most production-support, infrastructure and coordination instruments without
instrument-level evidence.

| # | Requirement | Why it matters | NEIS product |
|---|---|---|---|
| 1 | Researcher verification of the section 8 queue, then the 274 estimates checked ahead of their findings | No parameter can be approved and no claim confidence raised until this happens | PAM; claim registry; every product citing the Evidence Base |
| 2 | **Manufacturing additionality and competitiveness:** full text of Cerqua and Pellegrini; extract the four shortlisted additionality studies (6b-a); find any study measuring productivity, survival or export competitiveness of supported clean-tech plants | Activity-without-productivity is consistent but thinly measured; the PAM has no productivity parameter for manufacturing support | PAM; IPS manufacturing cells; C03, C10, C11 |
| 3 | **Ex-post evaluation of 45X, 48C, DOE manufacturing grants and LPO lending** with plant operation data (a data task, not a literature search) | The largest US outlays have trackers, scores and audits only [crs2026section-e1, e2] | IPS US cells; policy module; federal spending tracker |
| 4 | **Critical-minerals instruments:** stockpile design and release (three 6b items; SPR drawdowns, NR-006), price floors and offtakes (track the DoD-MP deal outcomes against [deese2026concentrating-f4]), recycling | No effectiveness evidence for any minerals security instrument; one modelled fiscal valuation | AIB Explorer (Critical Minerals compact); Y&F Secure posture; PAM |
| 5 | **Complementarities and sequencing:** any design that identifies an interaction (6b-d items), and separate coding of prerequisites (skills [popp2021employment-f3], industrial base [devereux2007firm-f2, abstract only], slack labour markets) from complementarities | C07 is supported only as necessary prerequisites; no package has been evaluated against its components | C07; IPS packages; policy module; PAM interaction effects |
| 6 | **Shared industrial infrastructure:** power reliability, corridors, ports, SEZ and cluster-hub design (six 6b-c items); outcome tracking for H2Hubs and GRIP | Shared infrastructure, SEZs and logistics are package-only; TVA and WWII plants are the only causal cases [kline2014local-f4; garin2025longrun-f1] | Corridor and cluster work; AIZ sub-national module; IPS infrastructure fit |
| 7 | **Institutional design:** mission agencies, public-private councils, roadmaps, budget integration of tax expenditures, evaluation capacity (six 6b-e items) | The corpus has audits of failure (unevaluated tax expenditures [gao2005government-f2]; OCED staffing and performance management [gao2024clean-f1, f2, abstract only]; uncoordinated duplicate awards [doeoig2013department-f3]) and one causal capacity result outside industrial policy [best2023individuals-f3], but nothing that ranks institutional options | `INSTITUTIONAL_EVIDENCE_REVIEW.md` first- and second-best US options; C12 |
| 8 | **Political durability and distribution:** compensation and coalition design (6b-f items); who gains and who pays [garin2025longrun-f3; abrell2019carbon-f3; siegloch2025spillover-f5, modelled] | Investment alone did not secure the IRA; durability is a design constraint NEIS has not parameterised | Policy module; US brief; C12 |
| 9 | **International coordination against its alternatives:** coordinated versus unilateral versus self-sufficiency versus open-market outcomes; burden-sharing and incentive compatibility; the three 6b-g items (one priority 1) | C13 and C14 rest on modelled leakage; the new evidence is on unilateral leakage and subsidy matching [bown2020united-f1; liu2026export-f1, abstract only; evenett2024return-f1] | AIB Explorer; partnership and compact memos; Strategic Compacts |
| 10 | Resolve the US contradictions: Energy Community QE versus descriptive baselines; Erten et al. versus Wu on CHIPS jobs; model abatement costs versus Fisher and Loucks (full text) | Decide whether place-based bonuses and fab grants raised local outcomes | US brief; policy module; IPS US cells |
| 11 | Production support beyond the US PTC: CfDs, revenue guarantees, conditional operating support, price floors | Package-only or no causal evidence; these are the scale-up instruments NEIS proposes | IPS; policy module; PAM production subsidy response |
| 12 | Apply disruption evidence to exposure scoring: input specificity and world concentration [lafrognejoussier2022supply-f4; barrot2016input-f2]; find mineral-specific disruption cases | Harm concentrates in hard-to-substitute inputs; the indices weight concentration | Opportunity and Security Indices; AIB supply depth |
| 13 | De-risking finance: first-loss, political risk insurance, blended finance; public VC beyond the Canadian associational evidence | Nothing or package-only; central to AIB development partnerships and PAM public-finance additionality | AIB development partnerships; PAM |
| 14 | `construction_risk` and `performance_risk`: FOAK, nuclear and grid-equipment instrument evaluations | 29 empty rated pairs; overrun evidence is descriptive | Y&F nuclear and grid cells; PAM completion probability |
| 15 | Workforce and ecosystem instruments: manufacturing extension (NR-014), sector workforce programmes (only a pooled meta-analysis [card2018what-f3] and modelled shortfalls [sia2023chipping-e1]) | Supplier development rests on one study; manufacturing extension has none | Cluster and corridor work; CHIPS workforce; IPS |

Removed from the list since 2026-12-10: R&D-grant additionality (partly filled by Lach and David, Hall and Toole;
still contested), deployment-to-capability (C09 re-assessed; Johnson and NR-075 to NR-079 outstanding), grid
equipment (merged into rows 6 and 14) and full-text priorities (now in section 5).

## 10. What should not be done while these gaps stand

* Do not translate an IPS fit rating into an effectiveness statement; for 127 rated pairs there is no evidence either
  way, and for 102 more the instrument was evaluated only inside a package.
* Do not credit a package finding (IRA, ARRA, CHIPS, Empowerment Zones, SEZs) to one of its instruments, and do not
  read package-only status as a lack of evidence about the package itself.
* Do not transfer learning rates from solar modules or batteries to nuclear or grid equipment (see the sector reviews).
* Do not treat "no evidence" as "ineffective", or a favourable activity finding as evidence of productivity,
  additionality or net benefit.
* Do not pool estimates or calibrate PAM parameters until estimates are researcher-verified, and do not mark any
  parameter `approved` without a named human approver.
* Do not read a statistically insignificant estimate (enterprise zones, IRA electoral effects, R&D-grant DiD) as a
  demonstrated zero; report the interval.
* Do not use the minerals price-floor valuation, the domestic-preference welfare cost or the electoral estimates as
  effectiveness parameters: the first two are modelled costs and the last are preprints on one election.
