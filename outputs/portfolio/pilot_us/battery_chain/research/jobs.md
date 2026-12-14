# US jobs per plant: battery-chain plant types

Research note for the outcome metrics (jobs) of the linked battery-chain pilot. Accessed 2026-12-12 unless stated.
Tags: [S] sourced, [D] derived from sourced figures, [J] judgement. "Snippet" means the figure came from a search-result
summary, not a primary document I opened; these should be re-checked before publication.

Parameters: `jobs_parameters.csv` (same folder). No Rhodium TAF figures are used here.

## 1. Bottom line

| Plant type (model scale) | Central | Range | Jobs per model plant (central) |
|---|---|---|---|
| LFP cells, per GWh/yr (10 GWh) | 60 | 40-105 | 600 |
| LFP CAM, per kt/yr (30 kt, ICL scale) | 6 | 4.5-12 | 180 |
| NMC CAM, per kt/yr (30 kt, Ultium CAM scale) | 7.2 | 6-14 | 216 |
| pCAM, per kt/yr (30 kt) | 7 | 5-15.6 | 210 |
| Lithium carbonate (DLE), per kt LCE/yr (22.5 kt) | 5 | 4-9 | 113 |
| Natural-graphite AAM, per kt/yr (33.75 kt) | 7.5 | 5.5-12 | 253 |
| Synthetic-graphite AAM, per kt/yr (31.5 kt) | 12 | 10-15 | 378 |
| Realisation factor (built plants) | 0.75 | 0.5-0.95 | - |
| Construction job-years per $m capex (direct) | 2.0 | 1.2-3.5 | - |

All central values are [D]/[J]: derived from announced commitments, then set by judgement. The selected portfolio
(8 cell, 10 LFP CAM, 2-4 natural-graphite plants) implies about 8x600 + 10x180 + 3x253 = ~7,400 announced-basis direct
operating jobs, or ~5,500 after the 0.75 realisation factor [D]. Illustrative only; the model should compute this.

## 2. Direct operating jobs by plant type

### LFP cells
| Plant | Jobs | Capacity | Jobs/GWh | Scope | Tag / source |
|---|---|---|---|---|---|
| Ford BlueOval Battery Park, Marshall MI | >1,700 (was 2,500 at 35 GWh) | ~20 GWh | 85 | cells + packs | [S] Ford, fromtheroad.ford.com 2023 update; Ford June 2026 hiring note |
| Gotion, Manteno IL | >=2,600 (incentive condition) | 40 GWh cells + 10 GWh packs | 52 | cells + packs | [S] Illinois Gov press release 26993 (snippet) |
| Our Next Energy, Van Buren Twp MI | 2,112 | 20 GWh | 106 | LFP prismatic campus | [S] Michigan Gov 2022-10-05 |
| LGES Holland MI (ESS LFP) | 1,200 (2022 incentive); 1,700-1,800 in later press | 16.5 GWh LFP | 73 (103-109 on later figures) | cells (some modules) | [S] Michigan Gov 2022-03-22 (snippet); Canary Media; Michigan Business 2026 (snippet) |
| AESC Florence SC (not LFP; comparator) | 1,170 -> 1,620 | 30 GWh | 39-54 | cells | [S] SC Governor / Electrek (snippet) |
| Tesla Sparks NV LFP (~10 GWh) | no public job figure found | ~10 GWh | - | - | [S] pv magazine USA 2025-07-07 |

Literature: ICCT (2024) average 50 jobs/GWh for cells-only facilities, 95/GWh for integrated cell+module+pack; ANL BatPaC
(Nelson et al. 2019) ~68/GWh; Cotterman et al. 2024 100-165/GWh for full pack [S, ICCT working paper ID-255].

Central 60 [J]: the model's plant is a cells-only 10 GWh LFP line; announced LFP sites include pack assembly (Ford,
Gotion) and are early-scale. Large-format prismatic LFP is less labour-intensive than cylindrical NMC. Low 40 (ICCT
cells-only lower quartile / automated CATL-licensed lines), high 105 (ONE).

### LFP cathode (CAM)
- ICL St Louis: ~150 full-time employees for two 15,000 t/yr LFP lines (30 kt) -> 5.0/kt [S, DOE draft EA-2229 Dec 2024, sec. 3.2.10 and noise section: "approximately 150 new full-time employees"].
- Mitra Chem, Muskegon MI: 150 jobs for initial 15,000 t/yr -> 10/kt [S, Area Development 2024-09-30 and DOE award press; snippet]. DOE release said "hundreds of jobs".
- Gotion Big Rapids MI: 2,350 jobs for 150 kt cathode + 50 kt anode; ICCT allocates 1,763 to cathode -> 11.8/kt [S/D, Michigan Gov 2022-10-05; ICCT Table 2]. Project since abandoned.
Central 6 [J], weighted to ICL because the model plant is ICL-scale and ICL is a documented EA figure.

### NMC cathode (CAM)
- Ultium CAM, Becancour QC: ~200 full-time jobs, ~30,000 t/yr -> 6.7/kt [S, GM Canada project page].
- LG Chem, Clarksville TN: 860 jobs, 120,000 t/yr by 2027 -> 7.2/kt; 14.3/kt if the 60 kt first phase is the basis [S, TNECD Nov 2022 (snippet)].
- EcoPro CAM Canada, Becancour: >=345 jobs, 45,000 t/yr -> 7.7/kt [S, Ford/SK On/EcoPro BM release Aug 2023 (snippet)].
- BASF Battle Creek MI: 50 employees (site fact sheet 2024), plant mothballed; no capacity basis, not used.
Central 7.2 [D] (median of three); high 14 on LG Chem phase-1 basis.

### pCAM
- Ascend Elements Apex 1, Hopkinsville KY: ~420 FTE permanent jobs [S, DOE final EA-2205, May 2024]; company states 27 kt pCAM/yr [S, ascendelements.com]. The EA scope included CAM and recycled black-mass leaching, so 15.6/kt is an upper bound; Ascend later dropped the CAM portion.
- No other documented US pCAM plant with a job count found.
Central 7 [J]: co-precipitation from sulphates is similar in labour to CAM calcination per tonne. Low confidence.

### Lithium chemicals (per kt LCE)
- SWA (Standard Lithium/Equinor), 22.5 kt Li2CO3 phase 1: ~100 long-term direct jobs, ~300 construction [S, Arkansas Business / press coverage; snippet - DFS (Sept 2025) jobs section not seen].
- Albemarle Chester County SC: 300 jobs, ~50 kt LiOH (~44 kt LCE) -> 6.8/kt [S, SC Governor / Construction Dive; snippet].
- Thacker Pass phase 1: 360 permanent operations jobs, 40 kt Li2CO3 -> 9.0/kt incl. open-pit mine and acid plant [S, DOE LPO project page (now 404; snippet) and Utility Dive].
- Albemarle Kings Mountain: 300-440 jobs for mine+concentrator (no conversion), not used.
Central 5 [J] for a brine DLE plant (no mine), range 4-9.

### Natural-graphite AAM
- Syrah Vidalia expansion: "approximately 98 full-time permanent jobs" / "approximately 100 employees to produce 11,250 metric tonnes per year of AAM" -> 8.7-8.9/kt; earlier phase "approximately 55 jobs" for 10,000 t -> 5.5/kt [S, DOE EA-2181 FONSI, April 2022, text extracted from PDF].
- Gotion Big Rapids anode: 588/50 kt -> 11.8/kt (ICCT allocation; abandoned).
Central 7.5 [J]: Syrah Phase 3 (33.75 kt) should capture some scale economy vs linear scaling of 98 jobs (=294).

### Synthetic-graphite AAM
- NOVONIX Enterprise South, Chattanooga: "450 full-time operational jobs and 500 construction jobs" at 31,500 tpa [S, NOVONIX Form 6-K exhibit 99.1, Dec 2024, sec.gov].
- Anovion, Bainbridge GA: >400 jobs, 40,000 t/yr [S, Georgia Governor 2023-05-15; Business Wire].
Central 12 [D/J] (14.3 and 10.0).

## 3. Announced vs realised
- Good Jobs First director: typically one-third to 40% of incentive deals fall short on jobs [S, AJC; snippet].
- Georgia 2009-12 grants: ~60% of ~42,500 announced jobs hired [S, WRAL; snippet]. Texas: ~1/4 of 164 deals walked back jobs [S, Axios; snippet].
- Battery-specific: Ford Marshall >500 hired, 800 by end-2026, toward 1,700 (still ramping, Ford June 2026) [S]; ONE vacating most of the Van Buren lease [S, snippet]; Gotion Big Rapids abandoned [S, InsideEVs; snippet]; AESC Florence paused [S, snippet].
- E2 2025 year-end: 38,031 announced clean-energy jobs cancelled vs 22,905 announced [S, E2 Clean Economy Works]. This is cancellation, not under-hiring.
Recommendation [J]: the model already decides which plants exist, so apply only a headcount realisation factor
(central 0.75, range 0.5-0.95) to built plants. Do not also apply cancellation rates. Report announced-basis and
realised-basis jobs side by side. Labour intensity also falls with automation and learning (cells especially),
so 2035 jobs/GWh may be below 2026 announcements [J].

## 4. Construction job-years per $m capex
- EPI (Bivens 2019) from the BLS Employment Requirements Matrix: construction 5.45 direct, 4.80 supplier, 4.88 induced jobs per $1m final demand (total 15.1) [S, files.epi.org/pdf/160282.pdf, 2016 matrix]. BLS withdrew current ERM tables on 2026-02-06 for corrections [S, bls.gov/emp, snippet].
- Deflate to 2025 $ by ~1.45 (construction cost growth 2016-2025) [J] -> 3.8 direct per $m of construction spend. Battery-chain capex is mostly process equipment (much imported); building, site and installation are ~40-50% [J] -> ~1.5-2 direct on-site job-years per $m of total capex [D].
- Cross-checks [D]: ICL "at least 500 temporary union construction jobs" over ~2 years (EA) and ">1,000 construction jobs over two years" (St Louis Development Corp., snippet) on $494m -> 1.0-2.0. Apex 1 peak 2,860 workers on ~$1bn (EA) -> ~2.9 if average is half of peak for two years. Thacker Pass 1,800 direct jobs over 3-year build (DOE LPO, snippet) on ~$2.9bn [J, capex recalled] -> ~1.9 if 1,800 is the average workforce. AGC/IMPLAN example: $100m nonresidential structures -> 634 direct / 1,073 total (snippet; structures only).
- Central 2.0 direct job-years per $m capex (1.2-3.5). With supplier jobs x1.88 -> 3.8; with induced x2.78 -> 5.6.

## 5. Multipliers and allied plants
- Headline: direct operating jobs (realised basis) plus direct construction job-years. These are observable and auditable.
- Do not add supplier (indirect) multipliers to operating jobs of chain links the model already contains: cell plants' suppliers include the CAM, anode and lithium plants in the same portfolio, so a multiplier would double count. If reported at all, apply a supplier multiplier only to out-of-model inputs, and label it.
- Induced jobs: report only as a labelled "supported jobs" sensitivity (EPI ratios above). They assume slack labour markets and ignore displacement; with the US near full employment and construction labour tight, they overstate net jobs [J]. Do not use for ranking portfolios.
- Allied (partner-sited) plants, allied offtake and US co-funded allied JVs (e.g. CAMN_ALLY_JV): zero US operating and construction jobs [J]. Do not attribute partner jobs to the US funding share. If useful, report partner-country jobs in a separate column using the same intensities. Stockpiles: negligible jobs (warehousing), set to 0.

## Caveats
- All plant-level figures are announcements or EA estimates, not audited headcounts; several projects are cancelled or paused, but their intensities still describe planned staffing.
- Scope varies (cell vs cell+pack; CAM with/without pCAM; lithium with/without mine). Ranges reflect this.
- Several figures are from search snippets (marked); DOE LPO project pages for Thacker Pass and NOVONIX now return 404.

## Sources
- Ford, BlueOval Battery Park Michigan update (2023): https://www.fromtheroad.ford.com/us/en/articles/2023/blue-oval-battery-park-michigan-update.html ; hiring (June 2026): https://www.at.ford.com/us/en/home/news-media/news/2026/6/battery-park-hiring.html
- Illinois Gov, Gotion Manteno: https://illinois.gov/news/press-release.26993.html (snippet)
- Michigan Gov, ONE Van Buren (2022-10-05): https://www.michigan.gov/whitmer/news/press-releases/2022/10/05/whitmer-announces-new-jobs-and-investment-as-our-next-energy-builds-battery-manufacturing-campus
- Michigan Gov, LGES Holland 1,200 jobs (2022-03-22): https://www.michigan.gov/whitmer/news/press-releases/2022/03/22/whitmer-announces-1200-new-jobs-from-lg-energy-solutions-investment (snippet); Canary Media: https://www.canarymedia.com/articles/energy-storage/lg-michigan-lfp-battery-factory
- AESC Florence: https://electrek.co/2023/06/07/aesc-ev-battery-factory-south-carolina/ (snippet)
- Tesla Nevada LFP: https://pv-magazine-usa.com/2025/07/07/tesla-deploys-9-6-gwh-of-batteries-in-q2-10-gwh-nevada-cell-factory-nears-completion-2/
- ICCT (2024) battery jobs working paper: https://theicct.org/wp-content/uploads/2024/12/ID-255-–-Battery-jobs_working-paper_final.pdf
- DOE draft EA-2229 ICL: https://www.energy.gov/sites/default/files/2024-12/draft-ea-2229-icl-specialty-products-domestic-battery-cathode-mftg-2024-12.pdf
- Mitra Chem Muskegon: https://www.areadevelopment.com/newsitems/9-30-2024/mitra-chemplans-muskegon-michigan.shtml (snippet)
- Michigan Gov, Gotion Big Rapids: https://www.michigan.gov/whitmer/news/press-releases/2022/10/05/whitmer-announces-new-battery-component-manufacturing-facility-in-big-rapids ; InsideEVs: https://insideevs.com/news/776936/gotion-battery-factory-michigan-dead/ (snippet)
- GM Canada, Ultium CAM: https://www.gm.ca/en/home/company/canada/ultium-cam.html
- TNECD, LG Chem Clarksville: https://tnecd.com/?p=42788 (snippet)
- EcoPro CAM Canada: https://electricautonomy.ca/2023/08/17/ford-battery-cathode-factory-quebec/ (snippet)
- BASF Battle Creek fact sheet: https://basf.com/dam/jcr:fe9a57ef-d24e-3eba-bc56-92f2d773f6cb/basf/www/us/documents/en/fact-sheets/Battle%20Creek-MI-SiteFactSheet2024.pdf (snippet)
- DOE final EA-2205 Ascend Apex: https://netl.doe.gov/sites/default/files/2024-05/ProjectApex_Final_EA_for_DOE_Concurrence_and_NETLSignature5-17-24.pdf ; Ascend Apex 1 page: https://ascendelements.com/new-visions-of-our-apex-1-campus
- SWA: https://www.arkansasbusiness.com/article/smackover-lithium-lewisville-facility/ (snippet); Equinor award: https://www.equinor.com/en/news/20250116-arkansas-lithium-usd-225-million-award/
- Albemarle Chester SC: https://www.constructiondive.com/news/albemarle-to-build-ev-battery-manufacturing-plant-south-carolina/645917/ (snippet); Kings Mountain factsheet: https://www.albemarle.com/sites/default/files/2025-11/albemarle-kings-mountain-factsheet-overview.pdf (snippet)
- Thacker Pass: https://www.energy.gov/lpo/thacker-pass (404 on 2026-12-12; snippet); https://www.utilitydive.com/news/lithium-americas-energy-department-loan-biden-ev-supply-chain/710433/
- DOE EA-2181 Syrah Vidalia FONSI: https://www.energy.gov/sites/default/files/2022-04/fonsi-and-ea-2181-syrah-tech-active-node-material-manufacturing-facility-2022-04.pdf
- NOVONIX 6-K (Dec 2024): https://www.sec.gov/Archives/edgar/data/1859795/000095017024136923/nvx-ex99_1.htm
- Georgia Gov, Anovion: https://gov.georgia.gov/press-releases/2023-05-15/gov-kemp-anovion-technologies-create-over-400-jobs-bainbridge-invest-800m
- E2 2025 year-end: https://e2.org/reports/clean-economy-works-2025-year-end-analysis/
- Realisation evidence (snippets): https://ajc.com/business/economy/incentives-for-companies-georgia-sometimes-don-deliver-promised-jobs/1M6lgi5fGhIPYBzFenkCgN ; https://www.wral.com/amp/under-two-governors-incentive-programs-miss-the-mark-on-hiring/18807530/ ; https://www.axios.com/2019/02/07/how-tax-incentives-cripple-cities
- EPI employment multipliers (Bivens 2019): https://files.epi.org/pdf/160282.pdf ; BLS ERM: https://www.bls.gov/emp/data/emp-requirements.htm
- IMPLAN construction job-years guidance: https://support.implan.com/hc/en-us/articles/360040512733-Construction-Building-Across-Years ; AGC model: https://agc.org/how-use-agc-construction-impact-model (snippet)

## Verification

Adversarial check, 2026-12-12. I re-read the primary PDFs (text extracted locally) for ICL EA-2229, the ICCT working paper,
Syrah EA-2181, the EPI multipliers paper, the NOVONIX 6-K, the Georgia Anovion release and the DOE SWA FONSI (EA-2304). For the LGES and Gotion
figures I used search results only. No Rhodium TAF numbers appear in this note or its CSV; Rhodium is mentioned only in the
disclaimer line. Details: `jobs_verification.csv`.

**Confirmed from primary documents**
- ICL St Louis: "approximately 150 new, full time equivalent (FTE)" jobs; 30,000 metric tons/yr; "at least 500 temporary union
  construction jobs"; about 2-year build; total cost $494,364,477 [S, EA-2229 draft secs 2.2.1-2.2.2].
- ICCT: cells-only average 50/GWh; integrated cell+module+pack 95/GWh; Nelson et al. (BatPaC) about 68/GWh; Cotterman 100-165/GWh
  [S]. The Gotion Big Rapids split (cathode 1,763, anode 588) is in ICCT Table 2. Table 2's capacity column is in **GWh**
  (75 and 50), not kt. The note's per-kt figures use the Michigan 150 kt and 50 kt tonnages, which is consistent.
- Syrah Vidalia: "approximately 100 employees to produce 11,250 metric tonnes per year" and "98 full-time permanent jobs"; peak
  construction about 150 [S]. **Correction:** "55 jobs / 10,000 t" is not an earlier phase. It is a preliminary estimate for the
  same expansion, in the consultation letters appended to the EA. Treat it as a superseded estimate, not as a second data point.
- NOVONIX: "450 full-time operational jobs and 500 construction jobs", about 31,500 tpa, DOE loan up to $754.8m [S, 6-K].
- EPI construction row: 5.45 direct, 4.80 supplier, 4.88 induced per $1m [S].
- SWA: the DOE FONSI EA-2304 (May 2026) gives "300 temporary jobs during construction, and 100 permanent jobs" [S]. This upgrades the
  figure from snippet to primary. The project ESIA summary gives 106 operational jobs (snippet).

**Corrections to the supporting evidence (central values unchanged)**
- LGES Holland: the 1,200 jobs (March 2022) were for the $1.7bn EV expansion from 5 to 25 GWh (+20 GWh), not for the later 16.5 GWh
  LFP ESS conversion (LGES release, via search). The matched-basis figure is 1,200/20 = **60/GWh** [D], not 73.
- Gotion Manteno: the 40 GWh of cells feed the 10 GWh of packs, so the denominator should be cell GWh: 2,600/40 = **65/GWh** [D], not
  52. Gotion reportedly employed about 250-300 there in 2025 (S&P snippet), which illustrates ramp-up and realisation risk.
- Anovion: the Georgia release gives ">400 jobs" and $800m but **no tonnage**. The 40 kt is unsourced: ICCT lists Anovion at "40"
  in a GWh column. The 10.0/kt point is uncertain, so the synthetic-graphite central rests mostly on NOVONIX (14.3).
- Construction cross-check: the ICL reading is inconsistent with the Apex and Thacker Pass readings. Read the same way (headline
  jobs = average workforce x build years), ICL gives 500 x 2 / $494m = 2.0, or 4.0 using the 1,000 snippet, not 1.0-2.0. Read as
  total headcount, it gives about 1.0. Syrah (peak 150, so about 150 job-years on a recalled capex of about $0.2bn [J]) gives about
  0.75. NOVONIX (500 construction jobs on a loan of about $0.75bn, total capex not checked) gives about 0.7-1.3. Battery-chain
  process plants look more capital-intensive than the 2.0 central implies. I would widen the low end to 0.8.

**Independent cross-check from ICCT component intensities** [D]: cathode averages 15 jobs/GWh and anode 10 jobs/GWh. At about
2.0-2.2 kt LFP CAM/GWh, about 1.4-1.6 kt NMC CAM/GWh and about 1.0-1.2 kt graphite/GWh [J, typical BatPaC-range intensities, not
re-sourced], these give about 7/kt for LFP CAM, about 9-11/kt for NMC CAM and about 8-10/kt for anode. The note's centrals (6, 7.2, 7.5, 12)
sit within or near these. NMC CAM (7.2) may be slightly low, but it matches the three direct plant observations (6.7-7.7).
pCAM 7 plus NMC CAM 7.2 = 14.2/kt, close to Ascend's integrated 15.6. That supports the stage split and shows no double
count across the pCAM and CAM stages.

**Boundary and unit checks.** All intensities are annual direct operating jobs per nameplate annual capacity, not output.
Applying them to nameplate assumes full staffing at full output. The construction figures are job-years per $m of total capex,
counted once, not per year. Albemarle's 50 kt LiOH.H2O to 44 kt LCE uses the factor 0.88, which is correct. The portfolio
arithmetic (8x600 + 10x180 + 3x253 = 7,359, x0.75 = 5,519) checks out.

**Snippets still unverified:** LG Chem's 860 jobs at 120 kt, EcoPro's 345 at 45 kt, Mitra Chem's 150 at 15 kt, Albemarle Chester's
300, Thacker Pass's 360 (and its capex, which was recalled) and the realisation evidence (Georgia, Good Jobs First, Texas).
