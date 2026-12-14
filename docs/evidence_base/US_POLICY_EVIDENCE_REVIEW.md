# US policy evidence review: IRA, IIJA, CHIPS, ARP and the 2025 reversal

**Status: AI-provisional; not researcher-verified.** Evidence Base after extraction waves 2-3 (2026-12-10): 177 studies,
735 findings. Findings are `source_checked` (independent AI second pass) unless marked **draft** (`draft_extraction`,
not yet checked) or **abstract-only** (`abstract_reviewed`). Both marked kinds are weaker. The corpus is purposive, not
systematic: "no evidence" means "none in this corpus". No instrument ranking is implied.

## 1. Scope and evidence tiers

This review covers the 2021-2026 US programmes, found through `policy_cases.legislation` (88 tagged cases; about 60
concern the IRA, IIJA, CHIPS, ARP or OBBBA). Tiers used below:

| Tier | What it can show | Studies in corpus (2021-26 programmes) |
|---|---|---|
| Ex-post causal (QE, synthetic control, structural on observed data) | Effects on deployment, jobs, prices against a counterfactual | Energy Community: Balkir; Keuzenkamp et al.; Osswald; Shimberg (abstract-only). CHIPS: Erten et al.; Wu. 30D/45W: Allcott et al. ARP: D'Mello et al. (associational plus a null IV) |
| Ex-ante model | Projected cost, deployment, emissions; design comparisons | Bistline et al. (2023); Bistline et al. (2025, partly observational); Fisher and Loucks (abstract-only); Ricks et al.; SIA/BCG |
| Audit (GAO, OIGs, TIGTA) | Implementation, controls, delivery status. **Not effectiveness** | 16 reports (10 GAO, 3 OIG, 3 TIGTA) |
| Scoring (CBO, JCT, CRS on JCT) | Fiscal cost at a point in time. **Not effectiveness** | CBO 2022; JCT 2025; Buffie (CRS) parts 1-2 |
| Tracker / descriptive | Announcements, construction, capex, capacity. **Activity, not outcomes** | Clean Investment Monitor; Allan et al.; Brandsaas et al.; Barbiero; Cakir Melek; Byrne et al.; CEA; Seel et al.; Van Nostrand; Rand et al.; CRS fab tracker; IRS 48C |

The weight of the US corpus is in audits and trackers. Causal evidence exists for only two instruments: the
Energy Community bonus and CHIPS fab grants (local labour markets), plus one structural evaluation of the EV credits.

## 2. Summary of what the corpus now shows

1. **Activity rose; outcomes are barely measured.** Announcements and plant construction surged around enactment,
   but planning had already surged in 2021, construction peaked in late 2024 and then fell, and by Q3 2026 actual clean
   investment had declined for four quarters [brandsaas2025plans-f1, draft; cakirmelek2026investment-f3, draft;
   tavarez2026clean-f1, draft]. No study measures productivity or competitiveness effects.
2. **Local job effects come mainly through construction.** Both CHIPS and IRA deployment studies find construction
   employment or wage gains, while sector or total employment effects are null or contested [wu2026where-f1, f2;
   erten2025employment-f2, f4 (f4 draft); balkir2026green-f4, draft; keuzenkamp2026effectiveness-f3].
3. **Inframarginality is large wherever it is measured.** Roughly a third (wind) to half (solar) of credit-supported
   power additions, 28-72 percent of modelled power investment and about three-quarters of EV credits would have
   happened anyway [bistline2025inframarginal-f1, f2, f4; allcott2024effects-f2, draft].
4. **Costs per job are high.** $136,000-$280,000 per job-year for TSMC Arizona [wu2026where-f4]; $169,000 or more per
   auto job from the EV credits [allcott2024effects-f3]; about $276,000 per added solar vacancy for the Energy
   Community bonus alone [keuzenkamp2026effectiveness-f5]. These are not comparable across studies.
5. **Delivery capacity was a binding constraint, and the 2025 reversal is now the main durability evidence.** New
   offices skipped programme-level risk assessment and lacked measurable goals, and disbursement lagged obligation
   by years [doeoig2025regional-f1; doeoig2025grid-f2, draft; gao2025electric-f2; gao2026funding-f1, draft]. OBBBA
   then cut credits scored at about $499 billion and rescinded unobligated funds [jct2025estimated-f1;
   gao2026funding-f3].

## 3. IRA manufacturing credits (45X, 48C, 30D, domestic content)

**Tier:** no ex-post causal evaluation of 45X or 48C. One structural evaluation of 30D/45W; audits; scoring; trackers.

* **Activity.** Post-IRA announcements raised projected 2030 US module capacity from 19 to 87 GW and battery cells
  from 571 to 1,057 GWh [allan2026us-f1, draft]. Even if everything is built, US cell, wafer, ingot and polysilicon output would meet only
  18-44 percent of needs [allan2026us-f2, draft]. By Q3 2026 battery manufacturing capex was down 43 percent year on
  year and new manufacturing announcements fell to about $2 billion a quarter [tavarez2026clean-f2, f5, draft].
  Foreign (mostly Japanese, Korean, European) firms made over 45 percent of 2022-23 announcement value; China-based
  firms about 3 percent [cea2024investing-f1, f2, draft].
* **48C.** About 18 months after Round 1, 13 projects worth roughly $0.27 billion of the $4 billion allocated had been
  certified [irs2025certifications-f1, draft]. This is a delivery measure, not an outcome.
* **30D/45W (structural).** The leasing route let most of the subsidy reach vehicles that had lost purchase
  eligibility [allcott2024effects-f1], undermining the content rules; benefit per public dollar was about 1 relative to
  no credits, near 2 relative to the pre-IRA credit [allcott2024effects-f4], below 1 once the marginal cost of funds
  is 1.4 [allcott2024effects-f7, draft]; Buy American conditions reduced environmental benefit
  [allcott2024effects-f6]. Pre-IRA, about 70 percent of buyers were inframarginal [xing2021what-f2, draft].
* **Domestic content.** Cost-weighted thresholds reward modules over security-critical inverters, about 80 percent of
  which remained imported (qualitative) [barlow2024analysis-f1, f2, draft].
* **Fiscal cost and drift.** 45X was scored at $31 billion at enactment [tigta2024review-f3, draft]; its 2025
  phase-out and restrictions alone were scored at about $50 billion of reduced cost [jct2025estimated-f2].
* **Administration.** 45X was claimed for a year before proposed rules existed [tigta2024review-f1, draft]. IRS built
  working direct-pay/transfer registration and VIN-level vehicle verification [tigta2024inflation-f1, draft;
  tigta2025inflation-f1, draft], with control gaps and fraud risk [tigta2025inflation-f3, draft;
  gao2025energyrelated-f3].

## 4. IRA deployment credits and the Energy Community bonus

**Tier:** the strongest US causal evidence in the corpus, plus models and descriptive baselines.

* **Additionality of the base credits.** In non-RPS states roughly a third of PTC wind and about half of solar
  (fragile) look inframarginal; in binding-RPS states additions show no price response, so credits there pay for
  mandated projects [bistline2025inframarginal-f1 to f3] (associational). Modelled IRA spending through 2031 runs
  about three times the official score [bistline2023economic-f1]; power-sector abatement stays below social-cost-of-
  carbon values in two model studies [bistline2023economic-f3, draft; bistline2025inframarginal-f5, draft], against a
  bounding re-estimate of $224-535 per tonne [fisher2025budgetary-f3, abstract-only]. **Contradiction, unresolved.**
* **Energy Community bonus (QE).** Designated counties added about 33 percent more capacity and 31 percent more
  generation [balkir2026green-f1, f2]; tract-level solar investment probability rose about 144 percent of the
  counterfactual with no wind response [keuzenkamp2026effectiveness-f1, f2]. Netting out pre-IRA pipeline projects
  cuts the response by about two-thirds [balkir2026green-f3, draft]. Against this, descriptive and associational
  studies find no faster growth in eligible areas [seel2024clean-f1, f2, draft] and no greater selection of energy
  communities for investment, and less manufacturing [osswald2025initial-f3, draft]. The QE results are stronger
  designs; the conflict partly reflects units (tract or county versus announcements) and timing.
* **Jobs and incidence.** Construction wages rose with no employment change [balkir2026green-f4, draft]; no QCEW
  effect [keuzenkamp2026effectiveness-f3]; gains concentrated in populous, already pro-climate counties
  [shimberg2026employment-f2, abstract-only]. Inframarginality-adjusted cost of the bonus is about $5-11 per tCO2
  [keuzenkamp2026effectiveness-f6, draft], but the curation notes flag that the adjustment divides the full outlay.
* **Binding constraint elsewhere.** Interconnection queue time, not revenue, appears to limit solar additions
  [bistline2025inframarginal-f6, draft]; median request-to-operation reached 61 months [rand2026queued-f2, draft].

## 5. IIJA: grid, hydrogen hubs, NEVI, OCED, Buy America, LPO

**Tier:** audits and one engineering model. No outcome evaluation of any IIJA programme.

* **GRIP.** No programme-level internal controls, measurable objectives or oversight staffing plan
  [doeoig2025grid-f1 to f3, draft]. The Grid Deployment Office obligated 79 percent of $11.1 billion but disbursed about
  4 percent of obligations by September 2025 [gao2026funding-f2, draft].
* **H2Hubs and OCED.** No programme-level risk assessment [doeoig2025regional-f1]; the federal cost share fell from 50
  to 14 percent as portfolio cost rose from about $14 billion to $50 billion [doeoig2025regional-f2]; the hubs depended
  on 45V rules never analysed as a risk [doeoig2025regional-f4, draft]. In 2025 DOE named 35 projects (about $6.4
  billion) for termination and OCED lost 85 percent of staff [gao2026department-f1, f2]. Modelled 45V rules matter:
  without hourly matching and additionality, grid electrolysis emits more than steam-methane reforming
  [ricks2023minimizing-f1 to f4, draft].
* **NEVI/CFI.** After 3.5 years, 384 open ports, 300 of them NEVI [gao2025electric-f1]; no measurable goals
  [gao2025electric-f2]; transformer lead times and utility upgrades delayed sites [gao2025electric-f3]; funds paused in
  January 2025 [gao2025electric-f5].
* **Buy America (BABA).** Reported cost increases, bottlenecks and reliance on waivers (qualitative, one report)
  [barlow2024analysis-f3, draft].
* **DOE LPO.** Not on track to use about $350 billion of expiring authority; one Section 1706 loan against $250
  billion [gao2025doe-f1]; slower reviews than 2006-11 and flawed guidance [gao2025doe-f2, f3, draft]; innovation test
  applied once at intake [gao2025doe-f4]. OBBBA rescinded $9.7 billion at the loan office [gao2026funding-f3].

## 6. CHIPS incentives and R&D

**Tier:** two QE labour-market studies, audits, an industry projection, structural evidence on learning.

* **Employment.** Erten et al. find about 110-180 semiconductor production jobs per treated county
  [erten2025employment-f1, draft] and construction gains [erten2025employment-f2], with null total-county effects
  [erten2025employment-f4, draft]. Wu finds no net semiconductor employment gain in Maricopa, because TSMC's entry
  coincided with incumbent contraction, while construction rose by about 9,600 jobs [wu2026where-f1, f2], local prices
  and house prices rose [wu2026where-f5, draft]. **Contradiction** (multi-county DiD versus single-site synthetic
  control). Effects began at 2021 Senate passage, years before disbursement (curation note on Erten et al.).
* **Delivery.** 19 commercial-fab awards ($30.7 billion) [docoig2025commerce-f1, draft]; by April 2026, 24 milestones
  complete, all on contractual time [gao2026semiconductors-f1]. Awards cover a median 14 percent of capex
  [gao2025semiconductors-f2, draft]. Firms delayed projects awaiting awards and for worker shortages; Intel pushed Ohio
  to 2030 [crs2026semiconductor-f1 to f3, draft].
* **Additionality.** Expected recipients were building before awards [bown2024semiconductors-f1, draft].
* **Capability.** Industry projects US fab capacity up 203 percent by 2032 [sia2024emerging-f1, draft] (modelled,
  industry-funded). Learning rates are 3.4-4.7 percent and about half the learning spills across borders
  [goldberg2024industrial-f1, f2]. Official statistics cannot isolate fab investment [byrne2026measuring-f1, draft].
* **R&D and durability.** About $7.8 billion of the $11 billion R&D appropriation was cancelled, including Natcast
  [gao2026semiconductors-f4, draft]; Intel's milestones were exchanged for a 9.9 percent equity stake
  [gao2026semiconductors-f2, draft]. Export controls cost US suppliers customers without replacement, a possible
  conflict with CHIPS aims [crosignani2026securing-f2, f3].

## 7. ARP SLFRF and EDA place-based programmes

* **SLFRF.** Revenue replacement took 53 percent of state and 67 percent of local spending; explicit infrastructure was
  small [gao2026covid-f1, f3, draft]. A one-point larger allocation is associated with 0.26 percent higher 2022
  employment (about $97,000 per job), fading after 2022 [dmello2026estimating-f1] (associational); the IV estimate for
  infrastructure is null [dmello2026estimating-f2]. Fiscally stressed states put less into infrastructure
  [dmello2026estimating-f3, draft].
* **Tech Hubs.** Congress appropriated about 11 percent of the $10 billion authorisation; awarded grants were withdrawn
  and re-competed in 2025-26 [crs2026tech-f1, f2, draft]. No outcome evidence. Build to Scale has no findings.
* **Broadband (BEAD, ARP Capital Projects Fund).** Targeting relies on a map whose validation is undocumented, with no
  formal de-duplication [gao2025broadband-f1, f3, draft].

## 8. The 2021-26 investment boom

Descriptive only. Imputed spending on announced chip and green plants was about a third of 2023 structures growth but
a tenth of total real investment growth [barbiero2024manufacturing-f1, draft]. Capacity in computers, electronics and
semiconductors rose 72 percent since 2019, but outside high tech manufacturing capacity changed little, and high-tech
capacity was already growing [cakirmelek2026investment-f1, f2, draft]. Through 2023 semiconductor firms did not move
long-lived assets home [oecd2025recent-f3, draft]. Transformer and switchgear prices nearly doubled while domestic
output fell [cakirmelek2026investment-f4, draft]. Private lenders responded to IRA exposure [shi2026financing-f1, f2,
abstract-only]. **None of this attributes the boom to the laws**; the authors themselves caution against it
[barbiero2024manufacturing-f3, draft].

## 9. The 2025 OBBBA rollback as policy-reversal evidence

* **Scale and selectivity.** About $499 billion of IRA credits terminated, phased out or restricted
  [jct2025estimated-f1]; vehicle credits ended September 2025 [buffie2025irab-f1, draft]; wind and solar face
  begin-construction deadlines [buffie2025iraa-f2, draft]; existing nuclear, 45Q and clean fuels were kept or expanded
  [jct2025estimated-f4; buffie2025iraa-f4, draft].
* **Scoring drift.** Restricting the clean electricity ITC was scored at $136.7 billion in 2025, more than the $90.5
  billion 2023 estimate of full repeal [buffie2025iraa-f3, draft].
* **Reversal reached signed awards and staff, not only credits** [gao2026funding-f3; gao2026department-f1, f2;
  gao2025electric-f5; irs2025certifications-f2, draft].
* **Immediate effects (descriptive).** ZEV purchases fell 42 percent year on year after a pull-forward quarter; wind
  investment down 40 percent; utility solar and storage up 3 percent [tavarez2026clean-f3, f4, draft].
* **Political feedback did not protect the programmes.** Proximity to projects did not raise credit to the
  administration [gazmararian2026why-f2, draft]; no vote shift in Energy Communities [keuzenkamp2026effectiveness-f4,
  draft]; a positive attitude effect in one study [balkir2026green-f5, draft]. This echoes earlier PTC lapses
  [barradale2010impact-f1, draft; lewis2007fostering-f2].

## 10. What the evidence cannot yet say

* Whether 45X, 48C, LPO, DOE grants or domestic-content bonuses caused any manufacturing capacity, or what share is
  inframarginal.
* Operation, utilisation, unit costs, productivity, export competitiveness or supply-chain dependency for any
  supported plant. Official tax data arrive about two years late [gao2025energyrelated-f1].
* Net national employment (local studies cannot rule out displacement).
* Whether IIJA grid, hydrogen or charging money produced operating assets at scale.
* Whether the reversal's effects reflect credit removal, tariffs, demand or interest rates (single descriptive source).

## 11. Implications for NEIS products

* **US brief.** Describe announcements, construction and capex as activity. Pair any boom statement with the 2025-26
  decline and the pre-enactment surge. Cite construction-led local job effects and the cost-per-job ranges with designs.
* **Policy module.** Durability and delivery capacity are now evidenced risks. Design lessons with some support:
  unconditioned side doors (45W leasing), cost-weighted content rules, begin-construction cliffs and grid-dependent
  deployment credits.
* **IPS US cells.** IPS strength measures scale and design, not effectiveness. Nothing here supports raising US cells on
  effectiveness grounds; OBBBA changes and audit findings bear on durability and implementation dimensions.
* **Federal spending tracker.** Obligation is not disbursement (DOE disbursed $6.6 billion of $51 billion obligated)
  [gao2026funding-f1, draft], and tax-expenditure estimates drift across vintages; label JCT vintages.
* **PAM.** Nothing is approved for calibration. Candidate inputs awaiting researcher verification: inframarginal
  shares, interconnection completion (13 percent of 2000-2020 queued capacity operating) [rand2026queued-f1, draft],
  and disbursement lags. Estimates are not yet comparable enough to pool.

## 12. Research priorities

1. Researcher-verify the US causal studies (Energy Community, CHIPS, Allcott et al.) and resolve the two
   contradictions (Energy Community QE versus descriptive; Erten versus Wu).
2. Any ex-post evaluation of 45X, 48C or DOE manufacturing grants, with plant-level operation data.
3. Full text of Fisher and Loucks and Shimberg (abstract-only) and second-pass checks of the draft OBBBA and tracker
   findings.
4. Outcome evaluations of NEVI, GRIP and H2Hubs once assets operate.
5. Decomposition of the 2025-26 investment decline by cause.

**Leads (outside corpus, not extracted):** IRS Statistics of Income credit data as they are released; Treasury and
Census plant-level microdata for 45X claimants; later Clean Investment Monitor vintages on cancellations.
