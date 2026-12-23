# Research note: EV module and pack manufacturing (lane: MODULE AND PACK). 2026-12-18

Tags: [S] sourced, [D] derived (arithmetic shown), [J] judgement. No Rhodium TAF figures are used. No repo files were changed. Scratch extracts (the NAATBatt Module-Pack sheet and the ICCT paper text) were kept outside the repo.

## Bottom line for model design
- **Pack assembly is cheap and quick to build, and it is captive.** Capex is about 5-40 $m/GWh, against 60-110 for cells. Labour is about 20-25 jobs/GWh. Most pack lines are at a cell plant or a vehicle plant.
- **Packs are rarely the binding stage.** The security risk at pack level is cell supply plus re-qualifying a cell. Building or switching pack lines is not the problem.
- **Recommended form [J].** Model packs as a conversion stage that sits between cells and vehicles:
  - the non-cell adder is about $20-35/kWh;
  - the 45X module credit is $10/kWh;
  - there is a short lead time;
  - there is no separate trusted-supply floor, except for a small parts sub-floor (BMS electronics, enclosures and thermal parts, 8507.90).
- **Trade data cannot isolate packs.** No HTS line separates cells from modules or packs. Pack imports mostly arrive inside assembled vehicles (8703/8704).

## 1. US module and pack pipeline
**What the repo already had.**
- naatbatt.md and pipeline.md cover cells and upstream stages only.
- jobs.md has three cell+pack plants: Ford Marshall, Gotion Manteno (40 GWh cells + 10 GWh packs) and LGES Holland.
- data_gaps_2026_12.md records a pack line added at NextStar Windsor in Jun 2026.

**NAATBatt Sept-2026 workbook, sheet "Module-Pack Manufacturing"** [S] (`data/raw/naatbatt/naatbatt-database-september2026.xlsx`, licence: free use with notice and credit).
- **Rows.** 275 rows: US 242, Canada 23, Mexico 10. Active US rows tagged as packs, modules or battery systems number 170: Commercial 130, Under construction 13, Planned 16, Precommercial 11 [D, counted].
- **Ownership by row count.** 134 of the 170 have a US HQ, mostly small specialty pack makers. Germany has 8, France 4, Japan 4, Sweden 4, Korea 7, China 2 and Taiwan 2 [D].
- **Capacity coverage is poor.** Only about 40 US rows give a GWh figure. On those rows the totals are [D]:
  - Commercial 276 GWh
  - Under construction 130 GWh
  - Planned 275 GWh
  - Cancelled 20 GWh
- **The figures include stale and storage rows**, so they cannot be used as a pipeline [J]:
  - Statevolt 54 GWh and Magnis Endicott 32 GWh are 2022 QC records of dead projects.
  - Kore Buckeye 12 GWh is stale.
  - Tesla Lathrop 40 GWh and Brookshire 40 GWh are Megapack, which is storage.
  - Tesla Austin 100 GWh is QC'd only to Jan 2024.
- **GWh by HQ (GWh-reporting rows)** [D]: US 449; Korea, including JVs, about 191; Japan 30; China 31 (Gotion 11, HiTHIUM 10 for storage).

**Co-location** [D, same city and state as a NAATBatt cell row].
- By row count, 42 of 170 active US pack rows (25%) sit at a cell site.
- By GWh it is the majority. GWh-reporting EV rows at a cell site total about 296 GWh: Tesla Austin 100, Rivian GA 50, Ford Stanton 43, Honda-LGES OH 40, Stellantis-SDI Kokomo 23, Ford Glendale 20, Tesla Sparks 20.
- Most OEM rows with no GWh are **at or next to the vehicle plant**: GM Brownstown (feeds Factory Zero), Mercedes Woodstock/Vance, Toyota Georgetown, VW Chattanooga, BMW Woodruff and Greer, Hyundai Mobis Montgomery (HMMA), Daimler Truck Portland [S NAATBatt rows].
- Hyundai Mobis assembles packs **inside the Metaplant**; its separate $926m Richmond Hill plant makes power electronics, not packs [S AJC/Georgia gov 2022-11-23].
- ICCT (2024) shows the same pattern. Of announced US capacity, 900 GWh is cells only, 90 GWh cells+modules and 220 GWh cells+modules+packs. Another 210 GWh is module, pack or module+pack only, of which 88% is packs [S ICCT ID-255, Dec 2024, p.7-8].

**2030/2035 capacity.** No public pack-capacity series exists by year or by owner [gap].
- Proposal [J]: set pack capacity to the EV assembly capacity of the plants it serves, at about 1.0-1.1x vehicle GWh. Treat it as non-binding unless the vehicle-assembly lane finds otherwise.

## 2. Costs
**Pack adder over cells (BNEF 2026 survey, press release 2026-12-01)** [S] https://about.bnef.com/insights/clean-transport/battery-pack-prices-rise-5-to-117-per-kilowatt-hour-as-storage-demand-and-policy-changes-push-up-costs-bloombergnef/ (press release public; full survey paywalled).
- **Global average:** pack $117, cell $80 [S via energy-storage.news]. Non-cell = 117 - 80 = **$37/kWh, 32%** [D].
- **BEV:** pack $104, cell $78. Non-cell = **$26/kWh, 25%** [D].
- **LFP:** pack $88, cell $58. Non-cell = $30 [D]. The LFP figure mixes in storage racks.
- **Regions:** North America $145 (up 16%; tariffs and localization cited), China $88, Europe $130.
- **2027 outlook:** global average about $112 [S snippet].

**ANL BatPaC GPRA 2025 update** (anl.gov GPRA2025, 11 Sep 2025; US-gov publication; returned 403 to the fetch, so the figures are from a search snippet) [S snippet].
- Volume-weighted pack cost $103/kWh at 100k packs/yr.
- Module and battery assembly: $111/pack (1.2%).
- Pack integration (BMS etc.): $434 (4.5%).
- Purchased items: $999/pack.
- Implied non-cell cost ≈ (111 + 434 + 999) / ~90 kWh ≈ **$17/kWh** [D]. The 90 kWh is backed out of 1.2% ≈ $9.2k/pack ÷ $103 [D].
- **Implication [J]:** most of the adder is bought parts (housing, BMS, thermal, busbars). Assembly labour and capex are small.

**Pack capex (US announcements, from ICCT Table 1)** [S ICCT ID-255 p.9].

| Plant | Investment | Capacity | Capex | Jobs | Jobs/GWh |
|---|---|---|---|---|---|
| Mercedes West Blocton, packs | $1.0bn | 26 GWh | **$38m/GWh** [D] | 600 | **23** [D] |
| Hyundai Montgomery, modules | $205m | 20 GWh | **$10m/GWh** [D] | 400 | **20** [D] |
| BMW Greer, 2015 | $10m | 2 GWh | **$5m/GWh** [D] | 120 | 60 |

- BMW Woodruff cost $700m and opened Nov 2026 with about 300 jobs, but no GWh is disclosed [S manufacturingdive; WYFF].
- Vendor and blog estimates of $1.5-50m/GWh are not usable.
- **Central $15m/GWh, range 5-40** [J].

**Labour.**
- FEV (2023, via ICCT): modules and pack take 5.5 h per 100 kWh pack. That is 55,000 h/GWh; at 2,400 h/yr per worker it gives **≈23 jobs/GWh** [D].
- ICCT averages: integrated cell+module+pack 95/GWh, cells only 50/GWh. The difference is about 45, but the samples differ [D].
- **Central 25, range 20-60** [J].

**Learning.**
- No public split of the non-cell learning rate was found [gap].
- BNEF's non-cell portion rose 6% in 2026 [S].
- Cell-to-pack designs cut parts count; McKinsey reports Chinese LFP packs at about €64/kWh [S snippet, mckinsey.com].
- Proposal [J]: hold the non-cell adder flat in real terms to 2030, then fall 2%/yr.

## 3. Trade
**HTS structure** [S, USITC HTS REST API, queried 2026-12-18, public domain].
- 8507.60.00 has MFN 3.4% and is split into:
  - **.0010**: EV traction batteries for 8703.40-.80 vehicles;
  - **.0030**: BESS fully encased (statistical note 2);
  - **.0090**: other.
- The suffix .0020 named in the brief no longer exists.
- Units are No. and kg. **No suffix separates cells from modules or packs.**
- 8507.90.80 covers parts (MFN 3.4%).
- Packs for 8704 trucks and buses fall in .0090, not .0010 [D from the heading text].

**US imports, UN Comtrade USA reporter** (cached in `_work/ct2_long.csv`; Comtrade free terms, attribution required) [S/D].
- **8507.60** (all lithium-ion, all forms):
  - 2023: $18.75bn, China 70.5%.
  - 2024: $23.85bn, China 69.0%.
  - 2025: $20.08bn. China $11.91bn (59.3%), Japan $2.55bn (12.7%), Korea $2.29bn (11.4%), Malaysia $0.58bn. Canada is only $0.32bn and Mexico is not in the top 8.
- **8507.90 parts:** 2023 $7.28bn, 2024 $4.10bn, 2025 $2.48bn. In 2025: China 35%, Korea 26%, **Mexico 13%** (low $/kg, consistent with enclosures), Japan 12%.
- **Weight is unreliable.** The 2024-25 net weights look imputed: every partner shows $50.5/kg in 2024. So kg per unit cannot sort cells from packs, except in 2023. That year Hungary (10.7 kg/unit) and Poland (12.4) look like modules, and China (5.5) is a mix [D].
- fromerica.com, using Census data, gives a 2025 total of $19.7bn and China 59.2%, which is consistent [S].
- **The EV suffix (.0010) split is not obtained.** The Census API now redirects to "Missing Key". A free key is needed (public domain) [gap].

**Duty stack on Chinese 8507.60.0010 (Dec 2026).**
- MFN 3.4% plus Section 301 25% (since 27 Sep 2024) [S current_law.md].
- The 232 auto-parts duty is 25% (9903.94.05). Third-party tariff sites list .0010 as in scope for passenger-vehicle parts [S snippets: ustariffrates, tarifflens]. Where 232 applies, the forced-labour 301 of 12.5% does not stack (USTR fact sheet, per repo verification).
- **The repo already says:** 30.6% collected, or 53.4% if 232 applies (PRICE_DEPLOYMENT_DESIGN.md).
- **Conflict [flag]:**
  - Repo verification (SMM citing USTR) treats 8507.60 as exempt from the forced-labour 301.
  - fromerica and chinaprospect show 3.4 + 25 + 12.5 = 40.9%.
  - The Chapter 99 annex (9903.05.31) needs to be read.
- **Other layers:**
  - IEEPA duties ended 24 Feb 2026; Section 122 expired 23 Jul 2026 [S repo].
  - The pending excess-capacity 301 adds 20% (not final).
  - USMCA-qualifying packs are 232-exempt.
  - Japan, Korea and the EU have a 15% 232 auto-parts rate under their deals [S snippet; check].
  - Medium/heavy-truck 232 parts coverage of packs was not checked [gap].

**45X and FEOC** [S current_law.md; 89 FR 85798, 28 Oct 2024].
- **Module credit:** $10/kWh, or $45/kWh for a module without cells; 45X(b)(1)(L). Phase-down: 100% through 2029, 75% in 2030, 50% in 2031, 25% in 2032, 0 from 2033.
- The final regulations accept a product as a "module" whatever the industry calls it, if it has cells in end-use configuration. **Cell-to-pack packs likely qualify** [S; the CTP application is J].
- Only the first qualifying module in the chain earns the credit.
- **MACR for modules:** 60% (2026), 65% (2027), 70% (2028), 80% (2029), 85% (2030+).
- **Integrated-component rule** (tax years beginning after 31 Dec 2026): when a cell is integrated into a module, the integration counts as a sale only if at least 65% of the module's direct material costs are US-made primary components.
- **Captive OEM pack lines** may not get the credit [J, gap]. 45X needs a sale to an unrelated person, and a pack built into the OEM's own vehicle is not sold separately.
- 30D and 45W ended 30 Sep 2025, so no vehicle-level battery sourcing rule remains [S].

## 4. Security
- **Build time.**
  - Hyundai's Montgomery module plant ($205m) was in production about 2 years after its 2022 announcement [S ICCT, planned 2024].
  - BMW Woodruff took about 4 years from groundbreaking (Oct 2022) to opening (Nov 2026), paced to vehicle launches [S].
  - Equipment-limited build is roughly 9-18 months [J, no source].
- **Switching.** The pack line itself is platform-specific. The constraint is re-qualifying a new cell, typically 12-24 months for automotive [J, gap].
  - Example: AESC halted its Florence SC cell plant. BMW then opened its US pack line on cells shipped from China [S snippet, autonews].
- **Inventory.**
  - Bloomberg Intelligence puts LGES finished inventory at about 1-2 months; this was raised during the 6-8 Dec 2026 cyberattack shutdown, which lasted 1-2 days [S snippets: carscoops, securityweek].
  - Stellantis idled three French plants within weeks of ACC cell shortfalls (Sep-Oct 2026) [S electrive 2026-09-30].
  - **No OEM publishes pack or cell inventory days** [gap]. Packs move just-in-time or in sequence (hours to days); cell buffers are probably 1-4 weeks at the OEM [J].

## Parameter table

| Parameter | Value (range) | Tag | Source | Licence |
|---|---|---|---|---|
| BEV non-cell adder, 2026 | $26/kWh (17-37) | D | BNEF 2026 press release: pack 104 - cell 78; ANL GPRA 2025 gives 17; global average gives 37 | press release public; survey paywalled; ANL US-gov |
| Non-cell share of pack | 25% BEV; 32% all segments | D | BNEF 2026 | as above |
| North America pack price, 2026 | $145/kWh | S | BNEF 2026 | as above |
| Pack capex | $15m/GWh (5-40) | J/D | ICCT ID-255 Table 1: Mercedes 38, Mobis 10, BMW 5 | ICCT free download; licence statement not found |
| Pack labour | 25 jobs/GWh (20-60) | D/J | ICCT Table 1; FEV 5.5 h per 100 kWh -> 23 | as above |
| Pack build lead time | 1.5 yr (1-4) | J | Mobis Montgomery, BMW Woodruff | — |
| Cell re-qualification on switch | 1-2 yr | J | none | — |
| OEM pack/cell inventory | days to 4 weeks | J | none; LGES supplier stock 1-2 months [S snippet] | — |
| US imports 8507.60, 2025 | $20.08bn; China 59.3% | S | Comtrade (repo cache) | Comtrade terms |
| US imports 8507.90, 2025 | $2.48bn; China 35%, Mexico 13% | S | Comtrade | Comtrade terms |
| Chinese EV battery duty | 28.4-53.4%; central 30.6% collected | S/D | repo current_law; HTS; 232 snippets | public |
| 45X module credit | $10/kWh; 0 from 2033 | S | 26 USC 45X; 89 FR 85798 | public |
| Module MACR | 60% -> 85% (2026 -> 2030) | S | P.L. 119-21 | public |
| US pack rows, active | 170 (130 commercial) | D | NAATBatt Sep-2026 | free with notice |
| Pack GWh at a cell site (EV, GWh-reporting rows) | about 296 GWh; 25% of rows | D | NAATBatt | free with notice |

## Open gaps
1. **EV suffix trade data.** Census HS10 imports for 8507.60.0010 by country, with No. and kg (kg/unit separates cells, about 0.07-3 kg, from packs, about 300-600 kg). This needs a free Census API key or USITC DataWeb.
2. **Forced-labour 301 on 8507.60.** Read the 9903.05.31 annex to settle the 30.6% vs 40.9% conflict, and confirm the 232 auto-parts listing for .0010 and the coverage of MHD-truck packs.
3. **45X for captive packs.** Whether OEM pack lines that build packs into their own vehicles can claim the module credit (sale requirement; 65% integrated-component rule).
4. **Pack capacity pipeline by year.** No public series exists. NAATBatt GWh coverage is about 25% of rows and includes stale and storage rows. A manual clean of the roughly 25 OEM rows is needed (status, GWh, cell source).
5. **ANL documents blocked (403).** BatPaC 6.x pack-level capex and labour (Manufacturing Cost sheet) and ANL/CSE-24/1 are unread.
6. **Learning rate.** No public split of learning for non-cell costs.
7. **Inventory.** No OEM disclosure of battery inventory days; cell re-qualification time is unsourced.
8. **MHD packs.** MHD pack suppliers (Accelera, Microvast, Volvo/Proterra, Kreisel/Deere) have almost no GWh or cost data.
9. **Licence check.** The ICCT licence statement was not found in the PDF text; check it before publishing.

## Sources
- NAATBatt/NLR database, Sep 2026 (local workbook).
- https://theicct.org/wp-content/uploads/2024/12/ID-255-%E2%80%93-Battery-jobs_working-paper_final.pdf
- https://about.bnef.com/insights/clean-transport/battery-pack-prices-rise-5-to-117-per-kilowatt-hour-as-storage-demand-and-policy-changes-push-up-costs-bloombergnef/
- https://www.energy-storage.news/battery-pack-prices-rise-for-only-second-time-on-record-as-bnef-reports-5-increase-in-2026/
- https://www.anl.gov/sites/www/files/2025-09/GPRA2025_%2011Sep2025.pdf (snippet only)
- https://hts.usitc.gov/reststop/search?keyword=8507.60
- https://www.fromerica.com/tariffs/8507.60.00
- https://www.tarifflens.ai/hts/8507.60.0090
- https://govinfo.gov/content/pkg/FR-2024-10-28/pdf/2024-24840.pdf
- https://www.manufacturingdive.com/news/bmw-breaks-ground-700m-battery-assembly-plant-woodruff-south-carolina/654156/
- https://www.autonews.com/ev/ane-bmw-us-aesc-batteries-bevs-production-halt-0121/
- https://gov.georgia.gov/press-releases/2022-11-23/gov-kemp-second-global-automotive-supplier-hyundai-metaplant-create-1500
- https://www.carscoops.com/2339440/lg-cyberattack-shuts-down-battery-factories/
- https://www.electrive.com/2026/09/30/battery-shortage-stellantis-pauses-ev-production-in-france/
- Repo: outputs/portfolio/pilot_us/battery_chain/research/current_law.md, jobs.md, data_gaps_2026_12.md, _work/ct2_long.csv; docs/portfolio/PRICE_DEPLOYMENT_DESIGN.md

## Verification (adversarial check, 2026-12-18)

Corrections below override the figures above where they conflict.

I checked 17 claims. 8 are confirmed, 6 corrected, 3 unverified. None is outright wrong, but the tariff corrections change the duty stack the model uses.

Corrections that matter most for the model:

1. **Forced-labour 301 does apply to most Chinese 8507.60.** The CBP forced-labour HTS list (23 Jul 2026) does NOT put 8507.60.00 in the general exemption (9903.05.86); it appears only in the civil-aircraft exemption (9903.05.88). So the 12.5% China forced-labour duty applies to Chinese 8507.60 batteries outside 232, which is 40.9% in total for .0030 BESS and .0090 other, including MHD-truck packs. Chinese EV packs under .0010 stay at 53.4%: 3.4 MFN + 25 (China 301) + 25 (232). CRS says 232 auto duties stack on 301, and goods covered by 232 are excluded from the forced-labour 301. The repo's 'Li-ion exempt' verification and its 30.6% 'collected' figure need re-deriving.

2. **MHD truck packs are not covered by the MHD 232 parts list.** That list covers 8507.10 and 8507.90.40 but not 8507.60.

3. **The Japan/Korea/EU 15% auto-parts rate is all-in, not an add-on.** For .0010 (MFN 3.4%) from those partners the total duty is 15%.

4. **The excess-capacity 301 proposal (25 Nov 2026) is up to 20% combined with the 12.5% forced-labour duty**, so the top-up is about 7.5 points, not +20. It is still not final.

5. **P.L. 119-21 amended the statutory 45X module definition.** A module needs at least 7 kWh and all essential equipment (current collector assemblies, harnesses), so the cell-to-pack argument should rest on the amended statute, not the 2024 regulations. The $10/kWh credit, the phase-down to 0 after 2032 and the 65% integrated-component rule (sales in tax years beginning after 31 Dec 2026) are confirmed. The captive-OEM gap is reasonable.

6. **BNEF.** The BEV pack $104 / cell $78 split and the North America $145 are confirmed. The global cell price of $80 and the 2027 figure of $112 are not in the press release, so the $37/kWh (32%) all-segment non-cell figure is unverified.

7. **ICCT.** The figures are confirmed (Table 1 is on PDF page 10, not 9). ICCT also gives packs-only 22 jobs/GWh and modules-only 20, which supports a central value of about 22. The licence statement is still not found.

8. **Events.**
   - Stellantis: only Rennes was idled directly for the ACC cell shortfall. Sochaux was only indirectly linked and Mulhouse was unrelated.
   - LGES: the attack was on 6 Dec and the restart was partial (7, then 10 of 15 sites), not a clean 1-2 days. The Bloomberg Intelligence 1-2 month inventory figure is unverified.
   - BMW Woodruff opened in November 2026 using AESC China cells, after AESC Florence was paused indefinitely in June 2025. Confirmed.
   - Mobis Richmond Hill makes power-electronics systems, not packs. Confirmed.

Not verified:
- The new 8507.60 suffix structure. The HTS returned 403, and the Feb-2026 232 guide still lists .0020, so check that the 232 inclusion carried over to the new suffixes.
- The ANL GPRA $17/kWh figure.
- 30D/45W ending on 30 Sep 2025 (not re-checked).

Downloaded check files (the CBP forced-labour HTS list, the Section 232 guide and the ICCT paper) were kept outside the repo.

- [confirmed] BNEF 2026 survey: global average pack $117/kWh (+5%); BEV pack $104, BEV cell $78 (non-cell $26, 25%); LFP pack $88, cell $58; North America $145 (+16%), China $88, Europe $130 | All of these figures appear in the press release. Two figures are NOT in it: the global average CELL price of $80 and the 2027 outlook of about $112. The release says only that prices are expected to fall in 2027. Both figures came via energy-storage.news, which returned 403, so they are unverified. That means the $37/kWh (32%) all-segment non-cell figure rests on an unverified $80. Also, stationary storage racks are $89 (+23%), so the LFP $88 is not an EV-only number. | BNEF press release (fetched 2026-12-18): https://about.bnef.com/insights/clean-transport/battery-pack-prices-rise-5-to-117-per-kilowatt-hour-as-storage-demand-and-policy-changes-push-up-costs-bloombergnef/
- [unverified] ANL BatPaC GPRA 2025: pack $103/kWh at 100k packs/yr; implied non-cell about $17/kWh | Search-snippet only. The roughly 90 kWh pack size is backed out of a rounded 1.2% share, so the $17/kWh is fragile. Use it as a low-end sensitivity only, not as a bound. | https://www.anl.gov/sites/www/files/2025-09/GPRA2025_%2011Sep2025.pdf (403 to the note author; not re-fetched)
- [confirmed] ICCT ID-255 (Dec 2024): announced US capacity is 900 GWh cells-only, 90 GWh cells+modules, 220 GWh cells+modules+packs, plus 210 GWh module/pack categories (88% packs); Table 1 lists Mercedes West Blocton $1.0bn/26 GWh/600 jobs, Hyundai Montgomery $205m/20 GWh/400 jobs (modules, 2024), BMW Greer $10m/2 GWh/120 jobs (2015); FEV gives 5.5 h per 100 kWh for modules+packs | Table 1 is on PDF page 10, not 9. ICCT also reports a packs-only average of 22 jobs/GWh, modules-only 20 and modules+packs 52 (p.12). These support a central value of about 22 directly. They also suggest the 60/GWh upper bound comes from the 2015 BMW Greer outlier. No licence statement was found in the PDF text, so the licence remains unverified. | ICCT PDF text, pp.7-8 and 10-11: https://theicct.org/wp-content/uploads/2024/12/ID-255-%E2%80%93-Battery-jobs_working-paper_final.pdf
- [confirmed] 8507.60.0010 is covered by the Section 232 auto-parts tariff (25%, 9903.94.05); USMCA-qualifying parts are exempt | CRS IN12545 says Section 232 auto duties are IN ADDITION to Section 301 duties. So 3.4 + 25 (China 301) + 25 (232) = 53.4% is the correct stack for Chinese .0010 when 232 applies. The 232 guide is a secondary source; confirm against U.S. Note 33(g) in the current Chapter 99. | Green Worldwide Section 232 reference guide (updated 17 Feb 2026), auto-parts list (subdivision g, U.S. Note 33) lists 8507.60.0010 and 8507.60.0020: https://www.greenworldwide.com/wp-content/uploads/2026/10/Section-232-Automobile-Automobile-Parts-and-MHDVP.pdf; CRS IN12545 v5
- [corrected] Japan, Korea and the EU have a 15% Section 232 auto-parts rate under their deals | The 15% is an ALL-IN rate, not an add-on. Where MFN is below 15%, the 232 duty tops up to a 15% total; where MFN is 15% or more, there is no 232 duty. For 8507.60.0010 (MFN 3.4%) from Japan, Korea or the EU, the total duty is 15%, not 3.4 + 15. | Green Worldwide 232 guide p.3 (9903.94.42/.43, .52/.53, .62/.63); CRS IN12545
- [corrected] The forced-labour Section 301 (12.5% on China) does not apply to 8507.60; repo verification (SMM citing USTR) treats lithium-ion batteries as exempt; open conflict between 30.6% and 40.9% | In the CBP list, 8507.60.00 and 8507.90.80 appear ONLY under 9903.05.88, the civil-aircraft exemption. They do NOT appear in the general product exemption 9903.05.86. So the 12.5% forced-labour duty (9903.05.31 for China, effective 24 Jul 2026) appears to apply to Chinese 8507.60 batteries that are not covered by 232: .0030 BESS and .0090 other, which includes MHD-truck packs. The total for those lines is 3.4 + 25 + 12.5 = 40.9%. Goods covered by 232 are excluded from the forced-labour 301, so Chinese .0010 EV packs remain at 53.4% (or 28.4% if the importer claims USMCA). The SMM 'Li-ion exempt' claim conflicts with the CBP list, and the repo's 30.6% 'collected' figure should be re-derived. Caveat: the list may have been amended after July; check the current Chapter 99 / FR 2026-15181 Annex. | CBP Section 301 Forced Labor HTS list (CSMS attachment, 23 Jul 2026): https://content.govdelivery.com/attachments/USDHSCBP/2026/07/23/file_attachments/3723786/Forced%20Labor%20HTS%20LIST.pdf; USTR fact sheet July 2026; fromerica 8507.60.00
- [corrected] Medium/heavy-truck 232 parts coverage of packs is unchecked (gap) | The MHDVP parts list includes 8507.10.00 and 8507.90.40 but NOT 8507.60. So MHD packs entering under 8507.60.0090 do not face the MHD 232 parts duty, as of the Feb 2026 guide. That leaves them in the forced-labour 301 bucket (40.9% for China; see the item above). | Green Worldwide 232 guide, MHDVP parts list (U.S. Note 38(i), 9903.74.08)
- [unverified] 8507.60.00 is split into .0010 (EV traction for 8703.40-.80), .0030 (BESS), .0090 (other); .0020 no longer exists | Plausible as a 2026 statistical-suffix revision, but not independently confirmed. If .0020 was retired after the April 2025 232 annex, check whether the 232 inclusion was carried over to the successor suffixes (.0030/.0090), and how. This affects which packs bear 232 rather than the forced-labour 301. | USITC HTS REST returned 403 to this check; the Green Worldwide 232 guide (Feb 2026) still lists 8507.60.0020
- [confirmed] IEEPA duties ended 24 Feb 2026; Section 122 expired 23 Jul 2026 | Section 122 terminated at 12:01 a.m. on 24 Jul 2026, and the forced-labour 301 took effect at the same moment. A CIT challenge to the forced-labour 301 was heard on 30 Sep 2026, and duties are still being collected. | CBP / Covington / White & Case alerts (SCOTUS decision 20 Feb 2026; collection stopped 12:00 a.m. ET 24 Feb 2026; Section 122 10% ran to 12:01 a.m. EDT 24 Jul 2026); EY 2026-1603
- [corrected] Pending excess-capacity Section 301 adds 20% (not final) | The proposal is a COMBINED rate of up to 20% that includes the existing 12.5% forced-labour 301, so the top-up is about 7.5 points, not +20. Annex A goods would be at 10%, and Annex B goods are exempt. It was still only a proposal on 2026-12-18. Under the base structure it likely would not apply to goods covered by 232. Check which annex 8507.60 falls in. | USTR press release 25 Nov 2026; Covington, Wiley and Sheppard alerts (Dec 2026)
- [confirmed] 45X: module credit $10/kWh ($45 without cells), 45X(b)(1)(L); phase-down 75% in 2030, 50% in 2031, 25% in 2032, 0 after 2032; 65% integrated-component rule for tax years beginning after 31 Dec 2026 | The note leans on the 2024 final regulations ('module whatever the industry calls it') for cell-to-pack packs. But P.L. 119-21 amended the STATUTORY module definition. A module must now have at least 7 kWh and be 'comprised of all other essential equipment needed for battery functionality' (current collector assemblies, harnesses). Cell-to-pack qualification should be judged against the amended statute, and stays [J]. The 65% rule applies to 'components sold during taxable years beginning after December 31, 2026' (PwC frames it as a sale-date rule; check). The captive-OEM gap is reasonable: a pack built into the maker's own vehicle is not integrated into another ELIGIBLE component, so no unrelated-party sale is deemed. | 26 USC 45X via LII: https://www.law.cornell.edu/uscode/text/26/45X; Miller & Chevalier OBBBA alert
- [confirmed] Module MACR thresholds: 60% (2026), 65% (2027), 70% (2028), 80% (2029), 85% (2030+) | The 60% (2026) and 65% (2027) endpoints and the 85% after 2029 were confirmed via EY. The 70% and 80% intermediate steps were not seen in a primary text. | EY Tax News 2025-1608 (OBBBA battery-component thresholds) via search; P.L. 119-21
- [unverified] 30D and 45W ended 30 Sep 2025 |  | Not re-checked in this pass. Consistent with P.L. 119-21 as widely reported.
- [confirmed] BMW Woodruff ($700m) opened Nov 2026, about 4 years after the Oct 2022 groundbreaking; the AESC Florence SC cell plant halted; BMW packs use cells shipped from China | AESC paused Florence construction indefinitely in June 2025. Cells from AESC China are described as a bridge. Sources disagree on the exact opening date (mid- vs 22 Nov) and on whether series pack production starts in December 2026. | electrive 2026-11-16 https://electrive.com/2026/11/16/bmw-opens-battery-assembly-plant-for-the-new-ix5; bmwblog 2026-11-13; BMW press (groundbreaking 2022); Wards/autonews on AESC pause (June 2025)
- [confirmed] Hyundai Mobis Richmond Hill ($926m) makes power electronics, not packs | The plant is an EV Power Electric (PE) system plant: about 900,000 PE systems and 450,000 integrated charging control units per year. PE systems are motor/inverter units, not battery packs. The claim that Mobis assembles packs inside the Metaplant was not independently verified here. | Georgia Governor press release 2022-11-23 https://gov.georgia.gov/press-releases/2022-11-23/gov-kemp-second-global-automotive-supplier-hyundai-metaplant-create-1500
- [corrected] LGES cyberattack shutdown 6-8 Dec 2026 lasted 1-2 days; Bloomberg Intelligence puts LGES finished inventory at about 1-2 months | The attack was detected on Sunday 6 Dec 2026. By the following Monday afternoon 7 of 15 sites were running, and later reports say 10 of 15 were cleared. That is longer than 1-2 days for some sites. Analysts said inventory cushions EV supply but ESS stock is low. The Bloomberg Intelligence '1-2 months' figure was not found and is unverified. | Korea Times 2026-12-07; electrive 2026-12-07; Korea JoongAng Daily; BleepingComputer
- [corrected] Stellantis idled three French plants within weeks of ACC cell shortfalls (Sep-Oct 2026) | Three plants paused in October 2026, but only Rennes (22-30 Oct) was attributed directly to the ACC battery shortage. Sochaux (23-30 Oct) was only indirectly linked; Stellantis cited avoiding unsold inventory. Mulhouse (15-30 Oct) was for unrelated reasons. Cite this as one plant idled for a cell shortfall, not three. | electrive 2026-09-30 https://www.electrive.com/2026/09/30/battery-shortage-stellantis-pauses-ev-production-in-france/
- [confirmed] US imports of 8507.60 in 2025: $20.08bn, China 59.3% (Comtrade); fromerica gives $19.7bn, China 59.2% | The fromerica (Census-based) figures match the note. The Comtrade $20.08bn was not independently re-pulled. fromerica's 40.9% China rate (3.4 + 25 via 9903.91.06 + 12.5 via 9903.05.31) excludes 232, consistent with the correction to the forced-labour item above. | https://www.fromerica.com/tariffs/8507.60.00 (2025: $19.7bn, China $11.7bn = 59.2%); Comtrade figure from repo cache not re-pulled
