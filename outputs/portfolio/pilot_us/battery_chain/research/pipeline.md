# US battery-chain plant pipeline: plant-by-plant baselines for 2030 and 2035

Research note for the battery-chain portfolio pilot. Written 2026-12-11. It replaces the judgement shares in `config/portfolio/pilot_us/battery_chain.yml`: cathode 30% domestic / 45% partner, and cells 80% / 5%. It also cross-checks the lithium and graphite baselines.

Tags: **[S]** sourced, **[D]** derived, **[J]** judgement. "Snippet" means the number was seen only in a search-result summary and the primary document was not opened.

## Files

| File | Content |
|---|---|
| `pipeline_plants.csv` | One row per facility (69 rows, including cancelled projects kept at p = 0). Gives company, owner country, Chinese link, state and city, nameplate (native unit plus model unit), status as of Dec 2026, online year, completion probabilities (central and low), utilisation override, trust factor, GCIM facility ID and GCIM Q4-2025 status, tag, source, and expected output per plant for 2030/2035 × central/low. |
| `pipeline_summary.csv` | Columns: stage, year, case, unit, nameplate, expected_capacity, expected_output, trusted_output, plus an extra column `trusted_output_strict`. Covers stages `cells` (split `cells_lfp` / `cells_nmc_nca`), `cam` (split `cam_nmc` / `cam_lfp`), `pcam`, `anode` and `lithium`. |
| `_work/plants_input.csv`, `_work/build_pipeline.R` | The hand-curated input and the calculation. Run it with `Rscript build_pipeline.R ..` from `_work/`. |
| `_work/us_battery_rows.csv` | Raw US GCIM rows for Cells, EAM, Lithium Carbonate, Lithium Hydroxide and Graphite. |

## Headline (trusted domestic supply as a share of the pilot's demand)

Demand is the pilot's demand: the IEA cell-production driver times the BatPaC intensities. It is 183 / 529 / 317 kt in 2030 and 221 / 638 / 382 kt in 2035 for lithium / CAM / AAM, and 340 / 410 GWh of cells.

| Stage | 2030 central | 2030 low ("pipeline slips") | 2035 central | 2035 low | Current config |
|---|---|---|---|---|---|
| Cells (GWh) | 327 trusted of 361 expected output → **96%** of 340 (strict 91%) | 221 → **65%** | 361 of 401 → **88%** of 410 (strict 83%) | 257 → **63%** | 80% domestic |
| CAM (kt) | 79 of 92 → **15%** (strict 14%) | 42 → **8%** | 102 of 116 → **16%** | 54 → **8%** | 30% in 2030, 50% by 2035 |
| – of which LFP CAM | ~5 trusted (0 strict) | 0 | ~5 | ~1 | – |
| pCAM (kt) | 8 | 1 | 8 | 2 | not modelled |
| Anode AAM (kt) | 28 → **9%** | 5 → **2%** | 42 → **11%** | 14 → **4%** | 14.7 kt (5%) |
| Lithium chemicals (kt LCE) | 73 → **40%** | 24 → **13%** | 97 → **44%** | 51 → **23%** | 59.5 kt (32%) |

**What changes:**
1. **Cathode is much weaker than the config assumes.** Only one large merchant US CAM plant is actually being built: LG Chem Clarksville, 60 kt phase 1. The other large CAM projects are paused or cancelled:
   - Redwood (NV and SC): paused.
   - BASF Battle Creek: mothballed.
   - Ascend CAM: cancelled Feb 2025.
   - ICL St. Louis LFP: cancelled Nov 2025.

   Tesla's in-house Austin cathode accounts for a third of the expected output, and its real output is not public. Plant evidence gives about 15% of CAM demand in 2030, not 30%. It does not support IEA's "about half by 2035" for the US alone. That statement probably counts Canadian plants or the full announced pipeline (see gaps). **Recommendation:** treat cathode as a binding stage. Set domestic CAM to 0.15 (2030) and 0.16 (2035), with a low case of 0.08. Recheck the 45% partner share separately: Ultium CAM Bécancour is still a Canadian partner; EcoPro Bécancour and Umicore Loyalist (Canada) were paused or stopped.
2. **US-made LFP cathode is essentially zero**, and the only candidates are Chinese-owned or unidentified. LFP cells made in the US (Ford Marshall, LGES ESS lines, Amplify, Tesla NV LFP, Gotion) will depend on imported LFP CAM. The model's single CAM pool understates this. It needs a chemistry split, or a constraint that LFP CAM is 100% imported until 2030.
3. **Cells are roughly as the config assumes (80%) in the central case**, but are fragile.
   - The expected-output calculation lands close to IEA's 340 / 410 GWh by construction: utilisation is calibrated to IEA (see below).
   - The low case gives about 65% of demand.
   - Chinese-owned and Chinese-licensed plants account for about 10% of expected output. Owned: AESC, Gotion. Licensed: Ford Marshall (CATL), Amplify (EVE), Tesla NV LFP (CATL equipment, press reports only).
4. **Graphite is about twice the config's domestic baseline in the central case (28 vs 14.7 kt)**, but 5 kt in the low case. Novonix and Westwater carry it, and both are slipping.
5. **Lithium is slightly above the config (73 vs 59.5 kt LCE).** Two additions drive this: Tesla Robstown (operating 2026, not in GCIM) and the remaining probability on SWA. Bessemer City (13 kt LCE) converts Argentine carbonate. Do not count it again as a partner import.

## Method

1. **Plant list.**
   - GCIM `facilities_capacity` (Rhodium/MIT, Q4 2025 data, March 2026 release) is the backbone. In it, US battery rows have no company names. US rows carry only statuses O/U/A: the US data has no paused or cancelled rows, unlike the global data. Critical-minerals rows do carry names (the `M.CM.*` duplicates).
   - I matched battery rows to named projects by state, capacity and dates. The match is recorded in `gcim_facility_id`, and uncertain matches are flagged [J].
   - I added projects missing from GCIM (Tesla Robstown, Anovion, Epsilon, Graphite One Ohio) and cancelled projects, which GCIM US omits.
   - I updated statuses to December 2026 from 2025–2026 news.
2. **Completion probability** of each status by the target year. Plant overrides are in the CSV.

| Status | p central | p low | extra slip in low case | Basis |
|---|---|---|---|---|
| operating | 1.00 | 1.00 | 0 | – |
| ramping (started 2025–26) | 1.00 | 0.95 | +1 yr | [J] |
| under construction | 0.80 | 0.60 | +2 yr | [D/J] see evidence below |
| pre-FID (lithium DLE/clay with DOE support) | 0.50 | 0.25 | +2 yr | [J] |
| announced | 0.30 | 0.10 | +3 yr | [D/J] |
| paused | 0.20 | 0.05 | +3 yr | [J] |
| cancelled | 0 | 0 | – | – |

3. **Ramp.** In-service capacity reaches full utilisation over three years. The ramp factor is (year − online + 1)/3, capped at 1.
4. **Utilisation of ramped capacity.**

| Stage | 2030 central / low | 2035 central / low | Basis |
|---|---|---|---|
| Cells | 0.55 / 0.45 | 0.60 / 0.50 | [D] calibrated so that central expected output ≈ IEA GEVO 2026 STEPS US production (340 GWh in 2030, 410 GWh in 2035). An engineering 0.70–0.75 would give about 460 GWh, which contradicts IEA. |
| CAM, pCAM | 0.70 / 0.50 | 0.75 / 0.60 | [J] |
| Anode | 0.60 / 0.40 | 0.70 / 0.55 | [J] qualification risk |
| Lithium | 0.75 / 0.55 | 0.85 / 0.70 | [J] first-of-kind ramp |

   Plant-level `util_factor` overrides apply where output is known to lag nameplate. All are [J]: Tesla Austin 4680 cells 0.4, Tesla Austin cathode 0.4, Panasonic Kansas 0.8, Syrah Vidalia 0.5, Graphex 0.3, Ascend Covington 0.5.
5. **Trust factor** in a China cutoff and for 45X.
   - Chinese-owned plants (`owned`) count 0: AESC, Gotion, Graphex, Green New Energy Materials.
   - Plants that run on a Chinese technology licence or with a Chinese minority stake (`licence`, `minority_and_licence`, `licence_or_equipment`) count 0.5 [J]: Ford Marshall/CATL, Amplify/EVE 10%, Tesla NV LFP line.
   - Ford Kentucky ESS counts 0.75 [J], because its licensor is unconfirmed.
   - `trusted_output_strict` sets every Chinese-linked plant to 0.
   - **Why 0.5 rather than 0:** these plants are physically in the US with US or allied owners. In a cutoff they keep their equipment and staff but may lose licensor support, spare parts and process IP updates. They also risk failing the OBBBA "prohibited foreign entity / effective control" tests for 45X (see FEOC below).

## Evidence for the probabilities

- **IEA GEVO 2026, pp.230–231** (as quoted in the config; the page was not reopened here because iea.org returned 403). US production is "less than 350 GWh in 2030 and just over 400 GWh in 2035", about 40% of committed nameplate. Committed nameplate in GCIM is about 1,000 GWh: operating 459 + under construction 539, plus 131 announced [S] (local file). So 340/998 ≈ **34%** of operating-plus-under-construction nameplate is produced in 2030 [D]. My plant set gives expected capacity 734 GWh (central). Output of 361 GWh is 49% of expected capacity and 38% of the 959 GWh non-cancelled nameplate [D]. This is consistent with IEA's 40%.
- **Global CIM (local `Dashboard Data.xlsx`, `mfg_ind_announced_investmen`, all countries excluding the US, batteries):**
  - Cancelled $32.6bn plus "cancelled prior to operation" $13.2bn, against $702bn tracked: **6.5% by value** [D].
  - Paused: 0.5% [D].
  - Global pipelines are less exposed to policy reversal than the US.
- **US cancellations.**
  - The Atlas Public Policy Clean Economy Tracker fact sheet (data to Nov 2025) shows batteries at $149.7bn of new investment and **$20.8bn cancelled (14%)** [S, snippet only: the PDF did not parse].
  - EDF (Feb 2026) reports more than $29bn of clean-manufacturing cancellations in 2025, mostly batteries and EVs [S, snippet].
  - Rhodium's Q3 2025 CIM says batteries made up most of $2bn of Q3 cancellations, and that battery manufacturing investment fell 23% quarter-on-quarter to $6bn. Source: https://rhg.com/research/clean-investment-monitor-q3-2025-update/ (accessed 2026-12-11) [S].
- **Cancellation rates understate the problem.** In 2025–26 the more common outcomes were indefinite pauses and conversions from EV to stationary storage. Pauses: Samsung SDI New Carlisle, AESC Florence, BlueOval SK KY2, Redwood cathode. Conversions: L-H Ohio, LGES Lansing, Ford KY, SK On TN, part of Spring Hill, part of Panasonic Kansas. Hence p = 0.80 for under construction and 0.30 for announced in the central case. Both are [J]; the 14% cancellation share is only a floor on attrition.
- **Historical conversion of announced to operating.** I found no clean US statistic. The IEA's 40% of committed nameplate bundles construction attrition with low utilisation. **Gap.**

## Plant highlights and 2025–2026 changes (all sources accessed 2026-12-11)

**Cells**

- **Ultium Warren (40 GWh) and Spring Hill (50 GWh)** paused production from January 2026. Warren workers were due back in August 2026, with 480–550 permanent layoffs. GCIM shows 10 GWh of Spring Hill converting to LFP by 2027. Sources: https://www.cbsnews.com/detroit/news/gm-lays-off-1700-workers-at-plants-in-michigan-ohio and https://finance.yahoo.com/news/lg-energy-gm-lg-battery-135005709.html [S].
- **BlueOval SK** was dissolved in December 2025, with closing expected in Q1 2026. SK On takes the 45 GWh Tennessee plant (ESS and other customers). Ford takes both Kentucky plants: KY1 is being repurposed for 5 MWh+ storage systems, and KY2 is delayed. Source: https://www.utilitydive.com/news/ford-skon-dissolving-blueoval-sk-ev-battery-joint-venture/808012/ [S]. The 20 GWh figure for Ford KY ESS is [J] and unverified.
- **L-H Battery (LGES/Honda, Ohio, 40 GWh)** began LFP ESS cell production in July 2026. Source: https://www.koreatimes.co.kr/business/companies/20260703/lg-energy-solution-honda-jv-begins-production-of-ess-battery-cells [S].
- **Hyundai/SK On Bartow GA (35 GWh)** started production in June 2026, about a year late. Source: https://www.electrive.com/2026/07/15/sk-on-and-hyundai-start-battery-cell-production-in-georgia/ [S].
- **Hyundai/LGES Ellabell GA (30 GWh)** was delayed by the September 2025 ICE raid; operations were reported to start in April 2026. Source: https://en.sedaily.com/markets/2026/04/15/hyundai-lg-energy-solution-battery-plant-to-begin [S].
- **Samsung SDI New Carlisle IN (27→36 GWh)** paused construction in May 2026, and GM sold its 50% stake to Samsung SDI in August 2026. Sources: https://gmauthority.com/blog/2026/05/gm-and-samsung-sdi-battery-plant-construction-on-pause/ and https://www.detroitnews.com/story/business/autos/general-motors/2026/08/11/ev-pullback-gm-sells-share-of-indiana-battery-plant-to-samsung/91254660007/ [S].
- **Panasonic De Soto KS (32 GWh)** opened in July 2025 and had 4 lines by June 2026. Its full ramp is delayed, and part of the site is converting to data-centre cells in 2028–29. Source: https://www.kcur.org/housing-development-section/2026-06-17/panasonics-de-soto-plant-ai-data-center-batteries [S].
- **Toyota NC (30 GWh)** started production in November 2025. Source: https://pressroom.toyota.com/?generate_pdf=110937 [S].
- **Ford Marshall MI (about 20 GWh LFP, CATL licence)** shipped its first cells in November 2026. Sources: https://fromtheroad.ford.com/us/en/articles/2026/ford-fathom-lfp-prismatic-battery-cells-ship and https://corporate.ford.com/operations/blue-oval-battery-park-michigan.html [S].
- **AESC Florence SC (Chinese-owned)** paused construction in June 2025. The second SC plant and a $1.5bn expansion were cancelled. Source: https://www.just-auto.com/news/aesc-halts-construction-of-us-ev-battery-plant/ [S].
- **Gotion**:
  - Manteno IL is operating, ramping ESS output in 2026. Source: https://www.shawlocal.com/daily-journal/2025/11/18/gotion-gives-updates-on-manteno-plant [S].
  - Big Rapids MI was abandoned. Under a December 2026 settlement Gotion keeps about $24m of state grants. Source: https://www.enr.com/articles/64426-24m-settlement-reached-after-michigan-battery-plant-project-collapses [S].
- **Amplify (Cummins/Daimler/PACCAR, with EVE 10% and its technology), Byhalia MS, 21 GWh LFP**, broke ground in 2024 with production targeted for 2027. Its current status was not verified. Source: https://batteryindustry.net/amplify-cell-technologies-begins-construction-of-mississippi-21-gwh-lfp-battery-cell-factory/ [S].
- **Cancelled:**
  - Stellantis Belvidere ($3.2bn): https://www.eenews.net/articles/clean-energy-cancellations-hit-all-time-record-report/ [S, snippet].
  - KORE Power AZ and FREYR Georgia: https://pubs.acs.org/doi/10.1021/cen-10304-buscon4 [S, snippet].
  - ONE Van Buren: scaled back [J]. I could not confirm its 2026 status.

**CAM and pCAM**

- **LG Chem Clarksville TN**, 60 kt NCMA in phase 1 (GCIM 120 kt for all phases). LG Chem said in January 2026 that start-up was "as planned" but tied to OEM demand. Sources: https://www.manufacturing.net/operations/news/22882400/lg-chem-breaks-ground-on-americas-largest-cathode-plant and https://news.metal.com/newscontent/103746124-lg-chem-tennessee-cathode-materials-plant-preparing-for-start-up [S]. Its first shipments to Toyota may come from Korea, using KPC precursor (The Elec, July 2026) [S, snippet].
- **Tesla Austin cathode**: GCIM lists 100 kt of NMC operating [S]. Output is not public; util_factor 0.4 [J].
- **Redwood**: Nevada cathode is still under construction with no opening date. SC opened in November 2025 as a recycling site, and its cathode build was delayed. The company has pivoted to Redwood Energy. Source: https://news.metal.com/newscontent/103610585-redwood-materials-launches-sc-plant-pivots-to-energy-storage-amid-6b-valuation [S, snippet]. GCIM's 369 kt and 641 kt "EAM" rows include foil and pCAM. I used 100 kt CAM each [J].
- **BASF Battle Creek** is mothballed, and BASF is "pursuing strategic options" (23 Nov 2026). Source: https://battery-materials.basf.com/global/en/news/2026/2026-11-23_BASF-Battery-Materials-focuses-its-portfolio-on-Cathode-Active-Materials [S]. Its capacity is a 20 kt placeholder [J].
- **Ascend Elements Hopkinsville**: the CAM part was cancelled in February 2025, losing a $164m DOE grant. The pCAM part (27 kt, GCIM match probable) is carried at p = 0.4. Source: https://cen.acs.org/energy/energy-storage-/Battery-materials-face-rocky-path0/103/web/2025/04 [S].
- **ICL St. Louis LFP CAM** was cancelled on 11 November 2025 after DOE withdrew a $197m grant. Source: https://www.stlpr.org/news-briefs/2025-11-12/battery-plant-north-st-louis-officially-dead-trump-administration-cancels-grants [S].
- **Canada (partner, not counted here):**
  - Umicore Loyalist ON stopped spending.
  - EcoPro BM Bécancour QC is paused [J: not re-verified in this pass].
  - Ultium CAM Bécancour 30 kt is the config's plant reference.

**Anode**

- **Syrah Vidalia LA** (11.25 kt) is operating, with output limited by qualification and the Tesla offtake dispute [J].
- **Novonix Riverside TN**: 3 kt in 2026, ramping toward 20 kt by 2028, and the ramp has been slowed. It has a $755m DOE loan and $103m of 48C credits. Source: https://newschannel9.com/news/local/novonix-backs-off-land-purchase-next-to-chattanooga-plant-slows-production-ramp-up-riverside-synthetic-graphite-panasonic-battery-materials-175-acres [S, snippet].
- **Westwater Kellyton AL** (12.5 kt): GCIM shows it under construction, but it is slipping [J].
- **Graphex Warren MI** (10 kt per GCIM) is Hong Kong-listed: treated as Chinese-owned [J].
- Anovion GA, Epsilon NC and Graphite One OH are announced [J].
- AD/CVD on Chinese anode graphite (105% preliminary, 160%+ final) supports these projects [S, snippet].

**Lithium**

- **Thacker Pass**: mechanical completion late 2027 and ramp through 2028. Capex rose to $3.83bn (November 2026). Source: https://www.sec.gov/Archives/edgar/data/0001966983/000119312526461851/d109046dex991.htm [S].
- **SWA (Smackover Lithium)**: FID targeted for 2026 but not confirmed as of August 2026; first production 2028. Source: https://www.barchart.com/story/news/3753947/standard-lithium-reports-second-quarter-2026-results [S].
- **Tesla Robstown**: operational in January 2026, about 20 kt LiOH·H₂O. Source: https://evwire.com/p/tesla-lithium-day-refinery-fully-ramped-giga-texas [S, snippet summarising the Tesla 2025 Impact Report]. Older reports implied larger capacity.
- **Albemarle Richburg SC**: deferred in 2024 and the site was withdrawn in 2026. Source: https://citizenportal.ai/articles/7920321/south-carolina/chester-county/albamarl-defers-richburg-lithium-megaplex-county-says-grant-and-fee-in-lieu-request-withdrawn [S, snippet].
- GCIM lists 400 kt of announced lithium chemicals capacity (carbonate 199 kt, hydroxide 202 kt, by product mass). Most of it is speculative (GeoFrame, Stardust, ABTC) and is carried at p ≤ 0.10 in the central case.

## FEOC / prohibited foreign entity notes

- The OBBBA (P.L. 119-21, July 2025) bars 45X for components sold after 31 December 2025 by a "specified foreign entity" or "foreign-influenced entity". These are defined in IRC 7701(a)(51), and the ownership tests reportedly include ≥25% by one entity or ≥40% in aggregate. Source: https://taxnews.ey.com/news/2025-1608 [S, snippet].
- It also requires a **material assistance cost ratio** above a threshold that rises over time. Treasury issued Notice 2026-15 (Feb 2026), interim safe harbours (Mar 2026), and owes safe-harbour tables by 31 December 2026. Sources: https://www.irs.gov/newsroom/treasury-irs-provide-guidance-for-certain-energy-tax-credits-regarding-material-assistance-provided-by-prohibited-foreign-entities-under-the-one-big-beautiful-bill and https://seia.org/wp-content/uploads/2026/03/Interim-PFE-Guidance_March-2026.pdf [S].
- Thresholds and licence rule (checked 2026-12-12 against the statute reading in the companion note `current_law.md`, section 45X FEOC, IRC 7701(a)(52)(C)) [S]:
  - Battery components (cells, modules, EAM): MACR 60% (2026), 65% (2027), 70% (2028), 80% (2029), 85% (2030 onward).
  - Applicable critical minerals: 0% to 2029, then 25% (2030), 30% (2031), 40% (2032), 50% (2033+).
  - "Effective control" (7701(a)(51)(D)) covers payments to a specified foreign entity under a contract giving it effective control. Notice 2026-15 treats IP licence agreements with an SFE that were entered into or modified on or after 4 July 2025 as effective control. For 45X, the pre-existing licence carve-out applies to products sold before 1 January 2027.
  - Whether Ford Marshall's CATL licence (signed 2023) stays outside the rule depends on whether it has been modified since July 2025. That is not public, so the 0.5 trust factor stays **[J]**.
- **Implications for the plant list:**
  - Chinese-owned plants fail 45X and should not count as trusted: AESC (Smyrna, Bowling Green, Florence), Gotion Manteno, Graphex, Green New Energy Materials.
  - Plants on CATL or EVE licences could fail the effective-control test, depending on licence terms and dates: Ford Marshall, possibly Ford KY ESS, Amplify, and the Tesla NV LFP line if licensed.
  - Even plants that pass ownership tests fail the MACR if they buy Chinese CAM, AAM or electrolyte. Domestic LFP cell lines are therefore exposed through cathode, not ownership. **This argues for treating US LFP cell output as only partly trusted in a China cutoff, whatever the plant owner.**

## Recommended model parameters

| Parameter | Central | Low | Tag |
|---|---|---|---|
| `baseline.cells.domestic_share` (trusted, 2030) | 0.85 (strict 0.80) | 0.65 | [D] from plants; with util calibrated to IEA |
| cells 2035 | 0.85 | 0.62 | [D] |
| `baseline.cathode.domestic_share` 2030 | **0.15** | 0.08 | [D] |
| `committed_cathode.domestic_share_2035` | **0.16** (not 0.50) | 0.08 | [D]; IEA's 50% is not reproducible from US plants |
| LFP CAM domestic share | 0 | 0 | [D] |
| `baseline.graphite.domestic_kt` 2030 / 2035 | 28 / 42 | 5 / 14 | [D] (config 14.7) |
| `baseline.lithium.domestic_kt` 2030 / 2035 | 73 / 97 kt LCE | 24 / 51 | [D] (config 59.5) |
| Completion probability, under construction / announced / paused | 0.80 / 0.30 / 0.20 | 0.60 / 0.10 / 0.05 | [J] anchored on CIM / Atlas / IEA |
| Trust factor, Chinese-owned / Chinese-licensed | 0 / 0.5 | 0 / 0 | [J] |

The cell shares are against the IEA production driver. If the model's cell demand is US *demand* (EV + ESS), which exceeds production, recompute the share as trusted_output / demand.

## Caveats and gaps

- **GCIM limits:**
  - US battery rows have no company names, so the matches are mine and several are uncertain (flagged).
  - US data has no paused or cancelled statuses.
  - GCIM's "EAM" bundles cathode, anode, electrolyte, separator and foil without a product field. It totals about 4,100 kt in the US and is unusable as a CAM number. Several EAM rows remain unidentified: VA 239 kt, LA 300 kt, IN 272 kt, TX 200 kt, OH 153 kt, GA 156 kt. Most look like electrolyte or separator projects, and LA 140 kt matches UBE's DMC/EMC plant. The two unidentified LFP-labelled rows are carried as "unknown owner" (M10).
  - Cell capacity in GCIM is stored in TWh even though the README says GWh.
- **Not re-verified** (marked [J] in the CSV): StarPlus Kokomo 2 status, AESC Bowling Green status, ONE, Panasonic Nevada nameplate (38 GWh), Ford KY ESS 20 GWh, Anovion, Epsilon, Graphite One Ohio, Westwater financing, EcoPro Bécancour.
- **The Tesla in-house numbers** (Austin cells 100 GWh, Austin cathode 100 kt, Nevada 4680 60 GWh) drive a large share of expected output and are the least transparent. Sensitivity: setting Tesla cathode to 0 cuts central 2030 CAM from 79 to about 51 kt trusted, or 10% of demand.
- **Utilisation** for cells is calibrated to IEA, not observed. The other stages are judgement.
- **Embedded inputs.** A "trusted" US cell or CAM plant may still use Chinese pCAM, graphite or electrolyte. The plant table does not trace this.
- **Two figures came from secondary sources only:** the US cancellation rate (Atlas) and the Tesla Robstown capacity.
- **Not done:** Canadian plants (the partner-side baseline), and a US cell *demand* series (EV + ESS) separate from production.
- **Re-check on 2026-12-12 (searches only).** No 2026 status was found for EcoPro CAM Canada at Becancour (45 kt, first-half 2026 target in 2023 announcements: https://www.asiae.co.kr/en/article/2023081810004634535) or for StarPlus Kokomo 2 (up to 67 GWh, early-2027 target; DOE LPO $7.54bn loan: https://www.energy.gov/lpo/starplus). Both stay [J] at the statuses in the CSV.

## Verification

Adversarial check, 2026-12-12. I re-ran `_work/build_pipeline.R` (the summary reproduces exactly) and checked the plant rows against `_work/us_battery_rows.csv` (GCIM). I also checked the statute against the enrolled text of P.L. 119-21 (`_work/dl/pl.txt`). Details are in `pipeline_verification.csv`.

| Parameter | Verdict | Corrected value / note |
|---|---|---|
| Cells 2030 share 0.96 / 0.91 strict / 0.65 low | arithmetic confirmed; **recommendation corrected** | 0.85 / 0.80 cannot be derived. Trusted share of *expected output* is **0.90 (strict 0.85)** [D]. Use those, or keep 0.85 tagged [J]. Chinese-linked plants are **14.6%** of expected output (12.1% excluding Ford KY), not "about 10%". |
| Cells 2035 0.88 / 0.63 | confirmed; recommendation [J] | Trusted share of expected output 0.90 (strict 0.85). |
| CAM 2030 0.15 / 0.08 | confirmed | 79.2/529 and 41.6/529. Tesla Austin is 28 kt (35%) of trusted output. Without it: 0.097. |
| CAM 2035 0.16 / 0.08 | confirmed | 54.0/638 = 0.085. |
| LFP CAM share 0 | corrected (minor) | 0 strict. About 0.02 central: M10 gives 4.6 kt at trust 0.5 against ~215 kt of LFP CAM need [D]. No 2025-26 source confirms a Tesla Nevada LFP cathode line. |
| Graphite 28 / 42 (5 / 14 low) | arithmetic confirmed; caveat | 12 kt of the 2030 central comes from *announced* plants at p 0.2-0.25. Operating plus under-construction plants alone give **16 kt**, about the config's 14.7. **Error in this note:** the AD/CVD "105% preliminary, 160%+ final" does not support these projects. The USITC made a *negative* final injury determination (12 Mar 2026), so no orders are in force (see `current_law_verification.csv`). |
| Lithium 73 / 97 (24 / 51 low) | **corrected** | **76 / 101 central, 27 / 55 low** kt LCE. Unit error: Albemarle Silver Peak (L01) is entered as `5` with unit t/yr Li2CO3, so it counts as 0.005 kt. GCIM F000449 is 5,000 t. The LiOH·H2O→LCE factor of 0.88 is correct. Robstown (13.2 kt of the 2030 central) is still snippet-only. |
| Completion probabilities | unverifiable [J] | Atlas 20.8/149.7 = 13.9% is arithmetic only; the figure comes from a search snippet. Plant overrides (LG Chem 0.85, KY2 0.10, StarPlus 2 0.15, Redwood NV 0.25) move results more than the defaults do. |
| Cell utilisation | confirmed (approx.) | Central expected output is 361 vs IEA 340 (+6%) in 2030 and 401 vs 410 in 2035. The low-case utilisation is not calibrated, so tag it [J], not [D]. |
| Trust factor 0 / 0.5 | corrected (basis) | The rule that licences entered into or modified on or after 4 July 2025 count as effective control is **statutory**: IRC 7701(a)(51)(D)(ii)(III)(aa)(GG), 139 Stat. 257. Notice 2026-15 does not create it. Items (AA)-(FF) apply whatever the licence date: sourcing or operating direction, IP-use limits, royalties beyond year 10, services longer than 2 years, or incomplete know-how. So a 2023 CATL licence is not safe just because it predates enactment. **Ford KY ESS** uses CATL-licensed LFP technology (Ford Energy launch, May 2026; snippets from https://www.at.ford.com/us/en/home/news-media/news/2026/5/ford-energy.html and https://techcrunch.com/2025/12/15/ford-is-starting-a-battery-storage-business-to-power-data-centers-and-the-grid, accessed 2026-12-12). Set its trust to 0.5, not 0.75: trusted cells become 324.4 GWh (0.95) in 2030 and 358.4 (0.87) in 2035. Its 20 GWh may overlap with Marshall's cell output (possible double count, about 9 GWh in 2030). |
| 45X MACR 60/65/70/80/85 | confirmed [S] | 7701(a)(52)(C)(i)(IV) verbatim, keyed to the calendar year sold. Critical minerals: 0% before 2030, then 25/30/40/50 ((C)(i)(V)). |

Other notes:
- GCIM lists the operating Nevada cell row F000402 at 21 GWh. The note uses 38 GWh for Panasonic Nevada [J]. The Tesla Nevada under-construction row is 63 GWh, not 60.
- The claim that GCIM cell capacity is stored in TWh is confirmed (F000403 = 0.100).

## Update 2026-12-13: NAATBatt cross-check

The plant table was checked against the NAATBatt/NLR facility database (Sept 2026), and each flagged item was confirmed against primary sources. There were 45 edits: 27 changed rows and 18 new rows (C21b, C34-C37, M11-M13, A09, L18-L24). Details are in `naatbatt.md`, `naatbatt_pipeline_edits.csv` (with sources and confidence) and `naatbatt_verification.csv`. The summary above predates this update; `pipeline_summary.csv` holds the current numbers.

Main changes:
- **pCAM:** Ascend Apex 1 is paused, so pCAM falls to about 0.
- **LFP cells:** StarPlus Kokomo and Samsung SDI New Carlisle moved to LFP for storage. Lansing is ramping at 35 GWh, and LGES Arizona LFP is paused.
- **Lithium:** produced-water and brine DLE projects were added.
- **Silver Peak:** the unit fix is now in the plant row itself.

The tables in the sections above are kept as they were on 2026-12-11.
