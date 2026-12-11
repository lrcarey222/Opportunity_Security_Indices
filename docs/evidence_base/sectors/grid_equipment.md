# Sector evidence review: grid equipment and electrical infrastructure

**Status: AI-provisional; not researcher-verified.** Evidence Base v0.1.0 (2026-12-09), purposive seed corpus of 57
studies, not a systematic review. Findings are `source_checked` (independent AI second pass) unless marked
**(draft)** = `draft_extraction`, not yet checked, or **(abstract-only)** = `abstract_reviewed`. Both marked kinds are
weaker evidence. Design labels: QE = quasi-experimental, STR = structural, ASSOC = associational, DESC = descriptive,
MOD = modelled, TH = theory, QUAL = qualitative.

## 1. Scope

Sub-topics: (a) manufacturing capacity for transformers, switchgear, HV cable and related equipment; (b) utility and
public procurement, including demand aggregation, framework agreements and capacity reservation; (c) design
standardisation; (d) domestic-content and trusted-supplier conditions; (e) tariffs on inputs (grain-oriented
electrical steel, copper, aluminium); (f) economic effects of transmission and electrification investment;
(g) finance for transmission; (h) workforce and permitting.

## 2. What the corpus contains

**No study in the corpus evaluates any policy for grid equipment manufacturing.** The only studies touching
electrical infrastructure are about the infrastructure itself, not the equipment supply chain:

| Study | Design | Findings | Relevance |
|---|---|---|---|
| Kline and Moretti (2014), Tennessee Valley Authority | QE (DiD with matched controls) + STR | kline2014local-f1 to f5 (f3 **draft**) | Electrification, dams and transport as a 1930s regional programme |
| GAO (2015), DOE loan programmes | DESC | gao2015doe-f3 **(draft)** | Portfolio includes transmission projects; none with offtake defaulted |

Everything else in this review is transfer from general findings. The gap map has 228 IPS-rated instrument x barrier
pairs without evidence; those most relevant to grid equipment include `capacity_reservation`, `demand_aggregation`,
`long_term_offtake`, `supplier_development`, `shared_testing_certification`, `performance_standard` and
`trusted_supplier_requirement`. Six of these seven instruments (all but `demand_aggregation`) have no synthesis-grade
studies (`gap_map.csv`).

## 3. What the evidence says (infrastructure, not equipment)

TVA counties' manufacturing employment grew about 5.9 percent per decade faster than comparable counties over
1940-2000 and kept growing after federal transfers ended [kline2014local-f1] (QE, selection on observables), while
agricultural gains reversed [kline2014local-f2]. Long-run wage and population effects were small and insignificant
[kline2014local-f3, draft]. The national gain came through the direct infrastructure productivity channel (about 0.3
percent of national manufacturing productivity; benefits of $23.8-36.5bn against $17.3bn of transfers)
[kline2014local-f5]; agglomeration gains in the region were offset by losses elsewhere [kline2014local-f4] (STR).
Activity outcome (employment) and a modelled net-benefit outcome are both present, but the setting is first-time
electrification of a poor region in the 1930s.

In the DOE loan portfolio, none of the 21 generation, transmission or other projects with long-term power purchase or
offtake agreements had defaulted by 2014, while all defaults lacked such agreements [gao2015doe-f3, draft] (DESC; few
defaults; confounded by technology type).

## 4. Transferability test

| General finding | Transfers to grid equipment? | Why |
|---|---|---|
| Input tariffs raise downstream producer prices (about 4.1 percent for an interquartile shift) and cut employment more than output protection adds [flaaen2026disentangling-f2, flaaen2026disentangling-f5, flaaen2026disentangling-f1] (Flaaen and Pierce 2026, QE) | **Yes, closely** | Transformers and cables are steel-, copper- and aluminium-intensive, and the 2018 Section 232 tariffs studied are on steel and aluminium. This is the most directly transferable causal evidence for the sector, and it is adverse to protecting inputs. |
| Input-tariff cuts raise productivity of importing plants [amiti2007trade-f1] (QE, Indonesia 1990s) | **Direction yes, magnitude no** | Mechanism (access to better or cheaper inputs) is generic; Indonesian plants in the 1990s are far from US equipment makers. |
| Centralised procurement saved about 28 percent for bodies that switched; most waste was passive, not corrupt [bandiera2009active-f4, bandiera2009active-f3] (DESC/STR, Italy) | **Weakly** | Bandiera studies standard goods (paper, fuel). Large power transformers are engineered to order, so price savings from aggregation would come mainly from design standardisation, which the study does not test. The finding that implementation capacity matters more than capture plausibly transfers to utility procurement. |
| Joint procurement needs capacity analysis before commitment and contract terms for delivery priority [eca2022eu-f4, eca2022eu-f5, draft] (QUAL) | **Institutional lessons yes** | Relevant to proposals for pooled transformer orders or federal reserves of spare transformers; nothing in the corpus tests them. |
| Shipbuilding: no learning-by-doing; entry subsidies produced idle capacity [barwick2025industrial-f6, barwick2025industrial-f4] (STR) | **Plausibly closer than solar or battery evidence** | Large transformers are low-volume, engineered-to-order heavy fabrication, like ships. Learning-curve rationales estimated for modular products [barwick2025drive-f1, draft; helveston2022quantifying-f4, draft] should not be transferred to grid equipment without sector evidence. |
| Large firms respond weakly to investment incentives [zwick2017tax-f2; criscuolo2019causal-f2, draft] | **Plausibly** | Grid equipment is dominated by a few large multinationals, implying high deadweight for broad investment credits. Untested for this sector. |
| Strict origin rules redirect sourcing when the margin is large [conconi2018final-f1] | **Plausibly** | Relevant to Buy American or trusted-supplier rules for utility purchases; utilities are regulated buyers whose cost pass-through to ratepayers changes the margin, which Conconi does not model. |
| Infrastructure's direct productivity effect passes the national test where relocation incentives do not [kline2014local-f5, kline2014local-f4] | **Partly** | Supports treating transmission as productive infrastructure rather than a place-based subsidy. But the marginal product of 1930s first-time electrification is not that of today's transmission expansion. |

What does **not** transfer: solar module evidence on global-market cost savings [helveston2022quantifying-f1] assumes
a globally integrated, highly traded commodity product. Large transformers are heavy, partly customised and
transport-constrained, so the cost of regionalising supply may be smaller or larger; the corpus cannot say.

## 5. Gaps and leads

* No evidence on lead times, backlogs or capacity expansion in grid equipment, on utility procurement practices, on
  standardised designs or on spare-equipment reserves.
* No evidence on domestic-content rules applied to regulated utilities.
* The discovery files contain no screened leads for grid equipment manufacturing; `candidates.csv` has only grid
  integration titles ("Grid Integration Requirements for Variable Renewable Energy", 2019), which are not about the
  equipment supply chain. A targeted search is needed (search terms: power transformer supply chain, electrical
  steel tariffs, utility procurement standardisation, transmission cost allocation).
* Related cited leads that would test the input-tariff channel further: Handley, Kamal and Monarch (2020) on input
  tariffs and exports; Flaaen, Hortacsu and Tintelnot (2020) on washers (citation leads, not extracted).

## 6. Bottom line

The corpus has no sector evidence. The one strong, transferable causal result is adverse: protecting steel and
aluminium raises downstream producer prices and costs downstream jobs [flaaen2026disentangling-f2,
flaaen2026disentangling-f5]. Any NEIS claim about what works for grid equipment manufacturing currently rests on
expert priors (IPS fit ratings), not evidence.

## 7. Additions after waves 2-3 (2026-12-10)

The sector now has first equipment-level evidence, all descriptive, qualitative or associational (14 grid-tagged
studies, 58 findings, 7 causal, none on equipment). Same marking conventions as above.

**Equipment supply.** About 82 percent of large power transformers used in the US in 2019 were imported while
domestic capacity was about 40 percent utilised, with a single domestic GOES producer [nguyen2022electric-f1, draft]
(DESC). Domestic transformer makers blamed tariffs on imported GOES for lost foreign sales [nguyen2022electric-f2,
draft] (QUAL), consistent with the corpus's causal input-tariff result. HVDC has no domestic manufacturing because
multi-RTO projects rarely happen [nguyen2022electric-f3, draft]. Since 2019, transformer and switchgear prices have
nearly doubled while domestic output fell [cakirmelek2026investment-f4, draft] (DESC). Transformer lead times of up
to two years delayed NEVI sites [gao2025electric-f3] (audit).

**Interconnection.** Only 13 percent of 2000-2020 queued capacity was operating by end-2025 [rand2026queued-f1,
draft]; network-upgrade cost assignments raise withdrawal by 26 points, and areas with recent shared transmission
spending see fewer high costs [johnston2026grid-f2, f4, draft] (ASSOC). It is too early to assess FERC Order 2023
[rand2026queued-f4, draft]. German grid-cost socialisation removed grid density as a predictor of wind siting
[hitaj2019impact-f3, draft] (ASSOC).

**Programme delivery.** GRIP lacked programme-level controls and measurable objectives [doeoig2025grid-f1, f2, draft];
the Grid Deployment Office had disbursed about 4 percent of obligations by September 2025 [gao2026funding-f2, draft].

**Transferability.** Findings are US-specific and describe constraints, not instrument effects. The GOES tariff
account is consistent with the transferable downstream-cost result [flaaen2026disentangling-f2] but is interview-based.

**Revised bottom line.** The corpus can now describe the binding constraints (import dependence, price spikes, lead
times, interconnection costs), but it still has no evaluation of any instrument for grid equipment manufacturing.
