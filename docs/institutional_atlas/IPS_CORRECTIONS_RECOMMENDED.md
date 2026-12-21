# Recommended corrections to the IPS US inventory (Atlas v0.2)

Recommendations only. The Atlas does not edit `data/reference/industrial_policy/us_pilot/records.yml` or the IPS scoring method. Each item comes from the v0.2 independent re-mapping of the program; cell-level verdicts are in `data/institutional_atlas/crosswalks/ips_mapping_review.csv` and `outputs/institutional_atlas/tables/v02_ips_comparison.csv`. Applying any of them changes IPS scores and needs NEIS sign-off.


## doe_rd_mfg batch

(Recommendations only; IPS files not edited.)
1. US-BIL-BATTERY-GRANTS: change the EV Refining/Components/Recovery mappings to reach indirect, or drop them. The statute funds battery processing, manufacturing and recycling; EVs are only a named application.
2. US-DOE-2026-BATTERY-MATERIALS-GRANTS: the Batteries Assembly note (Coreshell anode coatings) describes Components. Confirm recipients from DOE before keeping company names, because the DOE release names none. Set EV Refining to indirect. The status "awarded" should be "selected" (award negotiation).
3. US-DOE-IDP-GRID-MATERIALS: set Electric Grid Refining (Butler) to reach indirect, with a note that the award is furnace electrification, not GOES capacity. Set Wieland copper Recovery to indirect. Record the P.L. 119-21 rescission of unobligated sec. 50161 balances. Treat the status as legacy-only and unverified after the 2025 terminations.
4. US-ARPAE-HVDC: remap Electric Grid Assembly to Components (converter submodules/valves; DC-GRIDS $38m, 12 awards). Name the program in policy_name.
5. US-ENERGY-ACT-2020-MINERALS: replace the four tech Extraction cells with critical-minerals sector coverage at Extraction/Refining/Recovery (assessment, efficient production, recycling and alternatives under sec. 7002). Change the archetype from public_data_information to a mixed information + R&D archetype, since sec. 7002(g)/(h) are RDD&C and facility authorities.
6. US-DOE-REE-GRANTS: map REE oxides/metals as critical-minerals Refining (and Recovery for waste feedstocks). Set EV/Wind to indirect via magnets. Add the 2026-06-02 selections (Colorado School of Mines, Phoenix Tailings; $134m). The policy_name "USD 156m refinery" figure is not supported by the IIJA $140m proviso or the 2026 selections; review it.
7. US-DOE-COAL-BYPRODUCT-MINERALS: add critical-minerals Refining (REE, Ga, Ge) as direct. Replace EV Refining (indirect) with the sector mapping. Add the 2026-07-01 selections. Cite Energy Act 2020 sec. 7001(a) as the authority instead of IEA PAMS only.
8. US-DOE-COAL-PLANT-FUNDING: add Gas Deployment for the $50m dual-firing / natural gas cofiring components. Note that there is no statutory basis or appropriation on the release.
9. US-DOE-GEN3-SMR: add Nuclear Components for forgings (Scot Forge, North American Forgemasters) and fuel fabrication (Framatome, GNF). Re-attribute BWXT to Assembly (RPV final-assembly equipment). Status: Tier 1 Nov 2025, Tier 2 May 2026.
10. US-DOE-ARDP: drop or justify the Nuclear Assembly mapping, since the demonstrations are plant builds. Note the FY2026 restriction of funds to the two existing demonstration awards.
11. US-DOE-LEU-HALEU: add the 2026-01-05 task orders (ACO and General Matter HALEU, Orano LEU, $900m each). Note that IRA sec. 50173 funds lapsed for new obligation after 2026-09-30.
12. US-DOE-GRID-RDD: add Electric Grid Components (transformers, components), Refining (materials) and Recovery (refurbishment/reuse) for the $375m Grid Supply Chain Program / Grid SCALED. Alternatively, mint a separate IPS record for it.
13. US-DOE-STORAGE-RDD: set Batteries Deployment to direct (sec. 3201(c) demonstration grants). Batteries Assembly is unsupported by the evidence reviewed.
14. US-H2HUBS: note that hubs are feedstock-diverse (fossil/nuclear/renewable). Drop Green Hydrogen Assembly, which is unsupported. Status "revised" is consistent with the two hub terminations, but these rest on press reports.
15. US-DOE-EV-MFG-GRANTS: note that non-plug-in hybrids are eligible and that the GM award was reportedly restructured toward hybrids. Status should not read "awarded" for awards still under review or restructuring.
16. US-DOE-BATTERY-WORKFORCE: reach should be indirect (workforce). Add a primary source or flag the record for review.
17. US-DOE-MFG-GRANTS-OTHER: split by authority (sec. 40207 vs 40209 vs other). The Batteries Refining mappings (Albemarle, separators, electrolyte) cannot be confirmed under sec. 40209.


## fin_def_a batch

Recommendations only; IPS files not edited.
1. US-DPA-T3-MATERIALS: move the award notes for lithium (Albemarle, Kings Mountain mine equipment), nickel (Talon, exploration) and manganese (South32 Hermosa) from Batteries|Refining to Batteries|Extraction. Keep Batteries|Refining on the basis of the determination (value-added processing). Treat EV|Extraction and EV|Refining as indirect (battery materials). Remove or source the Electric Grid|Refining high-purity aluminium cell (USD 45.5m award not found).
2. US-BIS-BLACKMASS-EXPORTS: archetype and name. The measure is a DPA Title I (sec. 101) DPAS allocation order (BIS, 15 CFR part 700), not an EAR export control; it expires 2027-08-27. Set EV|Recovery reach to indirect.
3. US-DPA-DETERMINATIONS: move Green Hydrogen from Components to Assembly (electrolyzers and fuel cells are finished equipment under the stage definitions); raise PGM (Green Hydrogen|Extraction) to direct; raise Electric Grid|Deployment confidence (the 2026 grid determination covers deployment); replace Batteries|Deployment with a technology-neutral note (the large-scale energy infrastructure determination names no technology); add Electric Grid|Refining (electrical core steel, 2026). Record the 2022 heat-pump and insulation determinations in the record text.
4. US-DPA-FOSSIL-2026: add Oil|Assembly (gathering and transmission pipelines, storage, marine terminals) and cite PD 2027-01 (2026-10-22, 91 FR 68011), which reissued the petroleum determination to the Secretary of War.
5. US-DFARS-MAGNET-RESTRICTION: the mined/refined/separated extension takes effect 2027-01-01 and also reaches mining (add EV/Wind Extraction, future-dated); gallium and germanium are added from 2027-12-18. The record title can drop "(verify)".
6. US-DOW-SERRA-VERDE-OFFTAKE: status from announced to active (shipments reported); record the USD 750m SPV investment plus USD 300m DLA commitment and the price floors (NdPr 110, Dy 575, Tb 2,050 USD/kg). Product is mixed rare-earth carbonate (Refining).
7. US-EXIM-DFC-LNG: the financed project is liquefaction abroad (Gas|Refining, foreign); the Gas|Assembly and Gas|Components cells are not supported by documented export composition. Note the EXIM charter sunset 2026-12-31.
8. US-ALASKA-LNG-SUPPORT: raise Gas|Refining confidence (statute names gas treatment and liquefaction plants). Status "authorised" is consistent; no guarantee issued.
9. US-DLA-GOES-CONTRACT: replace the trade-press source with the DoW contract announcement when available; reported award date 2025-09-09, announced 2026-07-01.


## fin_def_b batch

Recommendations only. IPS files were not edited.
1. **US-EXIM-VAULT:**
   - Status: change 'announced' to approved/signed. The EXIM Board approved a direct loan of up to USD 10bn on 2026-02-02.
   - Mappings: drop the Batteries/EV/Wind Extraction and Refining cells, or mark them speculative. The release does not list minerals.
   - Possible additions: a critical-minerals (sector-level) mapping and an indirect Electric Grid link (GE Vernova).
2. **US-EXIM-SCRI:**
   - Add the approval date 2025-01-08; IPS gives 2025-01-13.
   - Remove the EV|Refining mapping (EVs and magnets are not named).
   - Recast Batteries|Refining as critical-minerals Extraction/Refining abroad, with batteries as the US offtaker.
   - Add a note on the expiry risk from EXIM authority ending on 2026-12-31.
3. **US-REE-MAGNET-FINANCE:**
   - Add a note that the ReElement USD 80m loan was reportedly withdrawn (2026-07-13), and reduce the package total.
   - Mark the EV/Wind Refining cells as outdated or limited to the USA Rare Earth letter of intent.
   - Record that the OSC loans are conditional commitments.
4. **US-RUSSIA-URANIUM-BAN:**
   - Remove Nuclear|Extraction (indirect). The statute covers LEU only.
   - Add the waiver sunset (2028-01-01) and the termination date (2040-12-31).
5. **US-TRADE-DEAL-ENERGY-PURCHASES:**
   - Add a Nuclear mapping, since the EU statement names nuclear energy products.
   - Replace Oil|Extraction with Oil (stage unspecified).
   - Remove or flag Gas|Extraction (an inference).
   - Record that the EU pledge is a statement of intent through 2028.
   - Japan and Korea components need a primary citation.
6. **US-USG-EQUITY-MINERALS:**
   - Remove the EV Extraction and Refining cells (no EV link).
   - Lower Batteries|Extraction to indirect or low confidence.
   - Add a semiconductors/gallium-germanium-indium refining note for Crucible.
   - Cite the NIST CHIPS final award (2025-12-15) as the source for the USD 210m.
   - Record the Trilogy definitive agreements of 2026-08-28.
7. **US-WESTINGHOUSE-AP1000:**
   - Remove Nuclear|Assembly (direct). The term sheet concerns reactor construction and long-lead equipment.
   - Status: keep 'announced' but note the binding term sheet with Commerce and that the government interest is contingent on FID.
8. **US-EXIM-NUCLEAR:** no mapping change. Consider adding the 635(b)(3) congressional-notification condition and the FY2026 appropriations proviso.
9. **Archetype check:**
   - US-EXIM-VAULT finances a stockpile, so a stockpile-related archetype may fit better than pure concessional lending.
   - US-TRADE-DEAL-ENERGY-PURCHASES is a partner purchase commitment, not a US instrument. The reviewer should confirm that the IPS archetype reflects this.


## reg_deploy batch

Recommendations only. No IPS files were edited.
1. **US-ARC-POWER**
   - Replace Coal Deployment/Recovery (indirect) with Coal stage All (coal technologies) plus a horizontal community-eligibility mapping.
   - Consider adding Batteries Components (coal-derived battery materials and synthetic graphite) as named in the FY2026 NOSA.
   - Status in_force is correct; the FY2026 round closed 2026-07-08.
2. **US-EPA-OOOOB-METHANE**
   - Move Gas Recovery to Gas Extraction, Gas Refining and Gas Assembly.
   - Add Oil Extraction.
3. **US-IRA-METHANE**
   - Move Gas Recovery to Gas Extraction (direct) and Oil Extraction.
   - Change the status to reflect the rescission of unobligated funds by P.L. 119-21 (legacy only).
4. **US-STATE-METHANE-RULES**: move Gas Recovery to Gas Extraction and Gas Refining, and add Oil Extraction.
5. **US-FERC-PIPELINE-CERTIFICATES**: drop Gas Extraction and Gas Refining. NGA section 1(b) exempts production and gathering, and LNG terminals fall under section 3.
6. **US-HEMLOCK-POLYSILICON**
   - Drop Solar Refining. The CHIPS award is for semiconductor-grade polysilicon.
   - Map to semiconductors (polysilicon).
   - Record status awarded with the agreement finalised 2025-01-07.
7. **US-RGGI**
   - Replace Solar Deployment (direct) with Gas, Coal and Oil Deployment (regulated units).
   - Solar becomes at most indirect, through use of proceeds.
8. **US-FERC-1920 / US-FERC-INTERCONNECTION**
   - Treat both as resource-neutral.
   - Downgrade Wind Deployment (1920) and Solar Deployment (interconnection) to indirect or potential, and add Batteries as explicit for interconnection.
9. **US-MINERALS-PERMITTING**: EV Extraction and Wind Extraction duplicate the critical-minerals coverage. Use a critical_minerals mapping, plus Nuclear for uranium and Grid for copper.
10. **US-NEVI-CFI**: Green Hydrogen Deployment should be direct for CFI, which explicitly funds hydrogen fueling. Consider adding Gas Deployment (CFI natural gas and propane fueling).
11. **US-STATE-BATTERY-INCENTIVES**: the named cell plants map to Batteries Components. Check Batteries Assembly and Refining award by award.
12. **US-STATE-SOLAR-INCENTIVES**: no polysilicon award was identified, so check Solar Refining.
13. **US-STATE-COPPER-MINE**: the award date should be 2026-08-25 (MSF approval of $50m SSRP). That approval replaced the March 2024 approval.
14. **US-WIND-FEDERAL-RESTRICTIONS**
   - The record has no mappings; add Wind Deployment (direct).
   - Record that section 2 (permitting pause) implementation was vacated on 2025-12-08 while the OCS leasing withdrawal continues.
15. **US-CA-SGIP**: consider adding Solar Deployment for paired solar and storage under the equity budget (from 2025-06-02).
16. **US-FTA-LOW-NO**: consider adding Green Hydrogen Deployment for fuel cell buses, which qualify as zero emission vehicles.


## tax_doefin batch

These are recommendations only. No IPS files were edited.

- **US-45Q:**
  - Oil|Extraction reach: indirect -> direct (EOR is named; rate parity since P.L. 119-21).
  - Consider adding Coal|Deployment and Gas|Deployment (power-plant capture is named in (d)(2)(B)).
  - Gas|Refining: note that it is covered only through the generic industrial-facility definition.
- **US-45U-NUCLEAR:**
  - Nuclear|Deployment reach: indirect -> direct.
  - Remove Nuclear|Refining (no fuel-cycle condition in 45U).
- **US-45V:**
  - Remove Green Hydrogen|Assembly.
  - Record the 2028-01-01 construction-start deadline (status in force, phasing out).
- **US-45X-BATT:**
  - Remove Electric Vehicles|Components (cells and modules are Batteries).
  - Move the rare-earth cells (Electric Vehicles|Refining, Wind|Refining) to a 45X critical-minerals record, or relabel the record.
- **US-45X-WIND:** Status -> in force, phasing out. Wind components end after 2027-12-31.
- **US-45X-MET-COAL:** Add an end date: coal produced after 2029-12-31 is ineligible.
- **US-FEOC-45X-BATT:**
  - Batteries|Refining reach: indirect -> direct.
  - Remove Electric Vehicles|Components.
  - Add Batteries|Deployment (48E storage material-assistance rule, construction after 2025-12-31).
- **US-FEOC-SOLAR:**
  - Solar|Refining reach: indirect -> direct.
  - Add Solar|Deployment (48E/45Y material-assistance rule).
- **US-48C-ALLOCATIONS:**
  - Status allocated -> fully allocated / funding exhausted.
  - Add observed cells: Green Hydrogen|Assembly (electrolysers), Batteries|Recovery, Electric Grid|Recovery, and industrial decarbonisation.
  - Remove Nuclear|Refining unless Round 1/2 project lists show fuel-cycle projects.
- **US-48E45Y-SOLAR, US-48E45Y-WIND:**
  - Status -> in force, phasing out (placed-in-service cutoff 2027-12-31 unless construction began by 2026-07-04).
  - The Assembly cells are indirect only via domestic content.
- **US-48E45Y-FIRM:** Remove Nuclear|Assembly.
- **US-DOMESTIC-CONTENT-BONUS:** Change Solar|Assembly, Solar|Components and Batteries|Assembly from direct to indirect. The bonus goes to the deploying facility.
- **US-NDAA-FY26-BATTERY-FEOC:**
  - Status signed -> enacted (P.L. 119-60), not yet applicable until 2028-01-01.
  - Batteries cells: reach indirect -> direct (binding procurement prohibition).
- **US-OBBBA-AUTO-LOAN-INTEREST:** Record that it is powertrain-neutral. The Electric Vehicles|Assembly cell is potential applicability, not EV-specific.
- **US-DOE-202C-COAL-ORDERS:** Remove Gas|Deployment.
- **US-DOE-LNG-EXPORT-APPROVALS:**
  - Remove Gas|Deployment.
  - Gas|Extraction is an economic inference without program-document support.
- **US-FOSSIL-TAX-PREFERENCES:**
  - Remove Gas|Assembly.
  - Consider adding Oil|Refining and Gas|Refining (7704(d) processing and transportation income).
  - Note the P.L. 119-21 secs. 70523-70524 changes.
- **US-SPR-REFILL:**
  - Remove Oil|Refining.
  - Note the 2026 emergency exchanges (172-million-barrel release with premium returns).
- **US-DOE-LOANS-BATT:**
  - Remove the EV cells (Components, Refining, Recovery).
  - Batteries|Extraction reach -> direct (Ioneer).
  - Batteries|Recovery: unsupported unless a closed recycling loan is confirmed.
  - Status revised -> legacy only.
- **US-DOE-LOANS-EV:** Status awarded -> legacy only (ATVM IRA subsidy rescinded 2025-07-04).
- **US-DOE-LPO-SOLAR:** Status -> legacy only. DOE says wind/solar lending is being replaced by gas and nuclear.
- **US-DOE-LPO-NUCLEAR:** Add Nuclear|Components (2026 conditional commitment for long-lead supply chain items).
- **US-DOE-LPO-H2:** Status awarded -> legacy only.
- **US-FED-TRANSMISSION-SITING:**
  - Remove Wind|Deployment.
  - Status in_force -> legacy only (balance rescinded).
- **US-IRA-TRANSMISSION-PLANNING:**
  - Wind|Deployment reach: indirect -> direct (offshore wind named in sec. 50153).
  - Status -> legacy only.
- **US-FED-TRANSMISSION-LOANS:** Status -> legacy only for sec. 50151. Review the loans currently attributed to this record.
- **US-RURAL-TRIBAL-ENERGY-FINANCE:**
  - Wind and Geothermal cells: potential/horizontal eligibility only.
  - Add Gas|Deployment (RUS loans include gas generation per the tracker).
- **US-TFP:** Record the terminations (Cross-Tie, Cimarron Link, SWIP-North) and that no new round has been held.
- **US-GRIP:** Note the 2026 SPARK round (reconductoring and grid-enhancing technologies) and the 2025-10-01 award terminations.


## trade batch

These are recommendations only. No IPS files were edited.

**US-232-COPPER**
- Remove or flag the Electric Grid|Refining mapping. Refined copper is not dutiable; the 2027/2028 phase-in was only recommended.
- Reword policy_name: "refined copper phased in from 2027" should become "refined-copper duty under review".

**US-232-ALUMINIUM**
- Move the foil mapping from Batteries|Refining to Batteries|Components, using node battery-materials-foil-electrolyte.

**US-ADCVD-ALUMINIUM-FOIL**
- Move the mapping from Batteries|Refining to Batteries|Components.
- Change the reach to indirect: battery foil is not named in the orders.

**US-ADCVD-AL-WIRE-CABLE**
- Drop Electric Grid|Components. The scope is insulated cable assemblies, 80-1,000 V.

**US-232-ALUMINIUM-ONSHORING and US-232-POLY-ONSHORING**
- Change instrument_archetype from investment_tax_credit. These are conditional tariff reductions or exemptions tied to investment, not tax credits.
- Change US-232-POLY-ONSHORING status from signed to in force/implemented: applications have been open since 2026-12-08 (91 FR 80146).

**US-301-CHINA-EV-MAGNETS**
- Remove the "(verify)" flags. The rates and dates are confirmed in 89 FR 76581.
- Replace Electric Vehicles|Extraction (indirect) with:
  - Batteries|Extraction (cobalt and manganese ores);
  - Electric Grid|Extraction (aluminium ores);
  - Nuclear|Refining (uranium compounds), optionally.
- Remove the natural-graphite wording from the Electric Vehicles|Components note. Natural graphite is in US-301-CHINA-BATT.

**US-301-CHINA-BATT**
- Annotate Batteries|Components: only lead-acid battery parts (8507.90.40) are covered.
- Remove "(verify)" from the Electric Vehicles|Components note.

**US-FCC-COVERED-INVERTERS**
- Move Solar|Assembly and Electric Grid|Assembly to Components (node static-converters-and-inverters).
- Record the DA 26-870 narrowing: 45X-eligible inverters are excluded, and only inverters with remote communication or control components are covered.

**US-BUY-AMERICAN-PV**
- Cite DFARS 225.7017 / NDAA FY2011 sec. 846.
- Drop Solar|Components and add Solar|Deployment (DoD-owned installations under covered contracts).

**US-BPS-EQUIPMENT-EO**
- Correct the order number to EO 14421 (not 14420).
- Make the Electric Grid|Components reach direct: inverters and industrial control systems are named.
- Add Solar|Components (inverters) and Batteries|Deployment (BESS).
- Status "authorised" stands until DOE rules issue.

**US-FORCED-LABOUR-EXCLUSIONS**
- Add these mappings based on Entity List designations:
  - Batteries|Refining (lithium);
  - Batteries|Components (battery foil);
  - Electric Grid|Extraction (copper);
  - Electric Grid|Refining (aluminium).

**US-ADCVD-SILICON-METAL**
- Add the 2026 orders: Angola and Laos (2026-04-16), Australia and Norway (2026-08-21).
