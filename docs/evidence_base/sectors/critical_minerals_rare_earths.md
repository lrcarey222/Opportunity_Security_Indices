# Sector evidence review: rare earths and critical minerals

**Status: AI-provisional; not researcher-verified.** Evidence Base v0.1.0 (2026-12-09), purposive seed corpus of 57
studies, not a systematic review. Findings are `source_checked` (independent AI second pass) unless marked
**(draft)** = `draft_extraction`, not yet checked, or **(abstract-only)** = `abstract_reviewed`. Both marked kinds are
weaker evidence. Design labels: QE = quasi-experimental, STR = structural, ASSOC = associational, DESC = descriptive,
MOD = modelled, TH = theory, QUAL = qualitative.

## 1. Scope

Sub-topics: (a) strategic stockpiles; (b) export restrictions by a dominant supplier and the target's exposure;
(c) whether supply concentration measures vulnerability; (d) price floors, contracts for difference and long-term
offtake for mining and processing; (e) public finance for mines and refineries at home and abroad; (f) processing
capacity "catch-up" and overcapacity; (g) recycling; (h) allied coordination (joint stockpiles, minerals agreements,
content and origin rules).

## 2. What the corpus contains

This is the thinnest sector in the corpus. **Two studies, six findings, no quasi-experimental or structural
evidence, and four of the six findings are draft or abstract-only.**

| Study | Design | Findings | What it measures |
|---|---|---|---|
| GAO (2024), National Defense Stockpile audit | DESC / process audit | gao2024national-f1, f2 **(draft)**, f3 **(draft)**, f4 | Shortfall counts, funding gap, release authority, demand data |
| Gholz and Hughes (2021), 2010 rare-earth embargo on Japan | QUAL case | gholz2021market-f1, f2 **(both abstract-only)** | Target's adjustment to an export restriction |

There is **no evidence of any kind** in the corpus on: price floors, contracts for difference or revenue guarantees
for minerals; offtake-backed mine finance; processing or refining subsidies; recycling mandates or subsidies; joint or
allied stockpiles; critical-minerals agreements; investment screening of mining assets; or development-finance
support for foreign mines. The gap map rates `price_floor`, `contract_for_difference` and `revenue_guarantee` as IPS
matches for `commodity_price_volatility` and eight other barriers each, with zero studies behind any of them
(`gap_map.csv`).

## 3. What the evidence says

**Stockpiles: capacity, not effectiveness.** The number of materials the US Department of Defense found in shortfall
rose from 37 to 99 between the FY2019 and FY2023 reports while the stockpile held roughly the same 50 materials
[gao2024national-f1]; part of the rise reflects modelling more materials. DoD estimated $18.5bn would be needed to
close FY2023 shortfalls, more than 80 times the $218.5m appropriated over five years [gao2024national-f2, draft]. More
than two years after release authority was delegated, no release criteria existed and nothing had been released, even
when an agency sought stockpiled carbon fibre after trouble with a single Japanese supplier
[gao2024national-f3, draft]; GAO later marked that recommendation implemented. DoD lacked demand data for 115
materials [gao2024national-f4]. These are findings about *institutional prerequisites* (funding, release rules, demand
data), not about whether a stockpile reduces disruption costs. The corpus contains no evaluation of any stockpile
release.

**Export restriction by a dominant supplier.** Per the abstract, Japan adjusted to and avoided most of the bite of
China's 2010 rare-earth embargo, and the authors conclude China's ability to impose costs was limited
[gholz2021market-f1, abstract-only]. The authors argue that cost-of-sanctions measures omitting market structure are
invalid guides [gholz2021market-f2, abstract-only]. Reading this as "concentration metrics overstate exposure" is an
inference, not the authors' stated claim. The Japanese government measures and demand conditions in the paper have
not been read.

## 4. Contradictions and tensions

* **Horizon.** Short-run substitution of specialised disrupted inputs is close to zero (elasticity about 0.2 for
  Japanese-sourced materials after the 2011 earthquake, output falling in proportion within one to two months)
  [boehm2019input-f1; boehm2019input-f2, draft] (Boehm et al. 2019, QE and STR). Over longer periods the rare-earth
  market adjusted enough to blunt a dominant supplier's restriction [gholz2021market-f1, abstract-only]. These are
  compatible only if the time horizon is made explicit: the evidence points to stockpiles and buffers for the
  months-scale gap and to market adjustment, diversification or new supply over years. NEIS products that score
  "exposure" without a horizon are not supported by either study.
* **Concentration versus vulnerability.** NEIS supply-chain need and exposure scores use concentration. The only
  corpus evidence on whether concentration predicts realised damage is abstract-only and points the other way
  [gholz2021market-f2]. This is untested, not refuted.

## 5. Transferability test

| General finding | Transfers to critical minerals? | Why |
|---|---|---|
| Near-zero short-run input substitution [boehm2019input-f2, draft] | **Yes for the short run** | Magnet alloys, gallium or graphite anode material are specific inputs much like the Japanese intermediates Boehm studies. The elasticity is for 2011 auto and electronics affiliates; no mineral-specific estimate exists. |
| Renationalising supply chains gives no average resilience gain against lockdown shocks [bonadio2021global-f1, bonadio2021global-f3] (MOD) | **Mostly no** | Bonadio's shocks are country-wide lockdowns that are partly uncorrelated across partners. A deliberate supply cut by one dominant processor hits all importers at once. Bonadio's own mechanism [bonadio2021global-f2] implies diversification helps only when partners are not exposed to the same supplier, which is the critical-minerals case for allied, not merely foreign, sourcing. |
| Subsidising diversification dominates reshoring under CES demand, but the sign can flip and two instruments may be needed [grossman2023supply-f1, draft; grossman2023supply-f2, grossman2023supply-f3] (TH) | **The logic transfers; nothing is tested** | The model is generic. Its warning that firms may over- or under-invest in resilience depending on demand curvature applies, but there is no empirical evidence for minerals. |
| EU joint vaccine procurement secured supply but contracts lacked delivery priority, capacity analysis came after signing, and the portfolio collapsed onto one supplier [eca2022eu-f1, eca2022eu-f2, eca2022eu-f4, eca2022eu-f5, draft] (DESC/QUAL) | **Institutional lessons transfer; magnitudes do not** | Joint purchasing or joint stockpiling of minerals would face the same contract-design and capacity-analysis questions. But vaccines were differentiated products bought once in a crisis, while minerals are traded commodities with large price risk, which the EU case says nothing about. |
| Loan guarantees did not default where projects had long-term offtake [gao2015doe-f3, draft] (DESC) | **Partly** | The LPO projects with offtake were mainly generation with fixed-price power contracts. Mineral offtakes are often price-indexed and do not remove commodity price risk, so the mechanism (offtake removes revenue risk) holds only for fixed-price or floor-backed offtakes. |
| Entry subsidies produce excess capacity and depress world prices [barwick2025industrial-f2, barwick2025industrial-f4] (STR, shipbuilding) | **Plausibly, as a mechanism** | It matches the mechanism often attributed to Chinese processing overcapacity, but there is no mineral evidence in the corpus. Treat as hypothesis. |
| Complete tariff pass-through to buyers [fajgelbaum2020return-f1]; input tariffs raise downstream producer prices and cut employment [flaaen2026disentangling-f2, flaaen2026disentangling-f5] | **Yes for downstream users** | Tariffs on processed minerals are input tariffs for magnet, battery and electronics makers; the 2018 evidence (steel and aluminium) is the closest analogue and points to downstream costs. |
| Strict, high-margin origin rules redirect input sourcing [conconi2018final-f1] | **Plausibly** | The relevant design parameter for minerals agreements and content rules; untested for minerals. |

## 6. Gaps and leads

* **Price floors, CfDs and revenue guarantees for minerals: no corpus evidence.** Outside-corpus leads, not
  extracted: the collapse of the International Tin Council's buffer stock (1985) as the historical test of a commodity
  price-support scheme; the 2025 US Department of Defense price-floor and offtake agreement for NdPr with a domestic
  producer, which has no evaluation; commodity-agreement literature generally.
* **Stockpile effectiveness.** Candidates in `candidates.csv` (outside corpus, not extracted): "Critical stocks,
  critical stakes: the effectiveness of critical mineral stockpiles in mitigating supply risks" (2025); "Stockpiling of
  Critical Metals as a Risk Management Strategy for Importing Countries" (2022); "Collective security in a fragmented
  world: avoiding the scramble for critical minerals through coordinated stockpiles" (2026).
* **Export restrictions.** Mancheri et al. (2019) on how the rare-earth market adapted after 2010-11 (citation lead;
  an open counterpart to the paywalled Gholz and Hughes); full text of Gholz and Hughes (2021).
* **Concentration versus vulnerability.** Barrot and Sauvagnat (2016) on input specificity and Carvalho et al. (2021)
  on network propagation (citation leads) would test the concentration-as-exposure assumption.
* **Offtake finance and agreements.** "Offtake-Backed Finance for Critical-Minerals Projects" (2026) and "When Bans
  Don't Build Markets: Rethinking the DoD's Critical Mineral Strategy" (2026) in `candidates.csv` are recent, uncited
  and need quality screening before use.
* Recycling, processing subsidies and allied minerals agreements: no leads found in the discovery files.

## 7. Bottom line

The corpus cannot say whether any critical-minerals instrument works. It can say: (1) the US stockpile in 2019-2023
lacked the funding, release rules and demand data that any effectiveness would need (DESC audit); (2) short-run
substitution of specialised inputs is very low (QE/STR, other sectors), so short buffers matter more than long-run
market metrics suggest; and (3) one abstract-only case suggests a dominant supplier's restriction was blunted over
time. NEIS statements that price floors, offtakes, stockpiles or minerals agreements are effective are, on this
corpus, unsupported, not contradicted.

## 8. Additions after waves 2-3 (2026-12-10)

Waves 2-3 add the first causal instrument evaluation for the sector and full-text evidence on China's export
restrictions (13 minerals-tagged studies, 47 findings, 3 causal; disruption studies from other sectors are counted
in the horizontal review). Same marking conventions as above.

**Export ban for downstream processing (QE).** Indonesia's nickel ore ban raised the domestic value-added ratio of
steel-intensive exports by about 5.6 percent, but firm size in those industries fell [kee2025nickel-f1, f2]; a decade
later downstream firms still import high-quality steel [kee2025nickel-f4] and no domestic battery demand appeared
[kee2025nickel-f5, draft].

**Dominant-supplier restrictions.** China's 2010-11 export curbs spurred mine restarts in the US, Australia and Canada,
none of which became an alternative supply, and coincided with smuggling [mancheri2019effect-f1, f2] (QUAL/DESC). After
the WTO ruling quotas were replaced by licensing, so control persisted [mancheri2019effect-f3; mancheri2019effect-f5, draft]. Export
prices sat far above Chinese domestic prices during the quotas [seiler2021china-f1, draft]. This full-text evidence
qualifies the abstract-only Gholz and Hughes case: restrictions were blunted on price but not on control.

**Price stabilisation (first evidence).** Historical commodity agreements did not reliably reduce price variability,
and the tin buffer stock collapsed in 1985 because its support range could not be revised down
[gilbert1996international-f1, f3, draft] (QUAL/DESC). This is the only corpus evidence bearing on price floors.

**Disruption propagation (other sectors, QE).** Supplier shocks propagate mainly through specific, hard-to-substitute
inputs [barrot2016input-f2] and travel several links upstream [carvalho2021supply-f1; carvalho2021supply-f2, draft].
This supports weighting exposure by input specificity rather than concentration alone.

**US instruments (audit, descriptive).** 48C Round 1 certifications include rare-earth projects
[irs2025certifications-f1, draft]; CHIPS took equity in USA Rare Earth [gao2026semiconductors-f3, draft]; DPA Title III
went mostly to pandemic support, and its allied domestic-source definition was rarely used [gao2025defense-f1, f5,
draft].

**Transferability.** Indonesia's ban needed a dominant ore share; China's restrictions needed dominant refining. Neither
transfers to a US or allied position without that dominance. Commodity agreements are producer cartels, not consumer
price floors.

**Revised bottom line.** Added: one causal case where an export ban raised domestic value added but not scale or
downstream demand; full-text evidence that a dominant supplier's restriction kept control after formal quotas ended;
and adverse historical evidence on price stabilisation. Stockpiles, offtakes, price floors and minerals agreements
remain without effectiveness evidence.
