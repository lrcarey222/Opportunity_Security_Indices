# doe_rd_mfg staging notes (2026-12-14)

Scope: 27 DOE R&D, demonstration and manufacturing programs. Files: `program_sector_node.csv` (99 rows; it replaces all Atlas rows for these programs), `ips_mapping_review.csv` (65 IPS mapping verdicts), `program_updates.yml` (27 entries), `sources.csv` (13 new sources).

## Method
- Statute texts were downloaded from govinfo this session and read locally: P.L. 117-58 (IIJA), P.L. 117-169 (IRA), P.L. 116-260 div. Z (Energy Act of 2020), P.L. 119-21, and P.L. 119-74. Rows citing them are `source_checked`.
- DOE pages fetched this session: 2025-10-01 and 2025-05-30 termination releases, battery round 3 (2026-08-20), coal $625m (2025-09-29), MDO homepage, CMEI realignment (2026-01-28), REE demo selections (2026-06-02), coal-byproduct selections (2026-07-01), enrichment task orders (2026-01-05), Gen III+ SMR program page, ARDP page, Grid SCALED (2026-10-30).
- Rows from search summaries only (DC-GRIDS, IDP briefing, SuperTruck 3, Wieland) or from IPS/program-map descriptions are `ai_extracted`.
- Tracker observed_use: the fedspend tables for DOE are File B program-activity lines split across cells by assumed weights (program_map `cells`). DOE has no award-level rows in `awards_classified.csv.gz`. observed_use rows from the tracker are therefore used only where the program activity is single-cell and program-specific (PM0040 HALEU, PM0053 OCED storage, PM0054 OCED hydrogen) or at tech level (PM0020/PM0021 battery). Every tracker row carries this limitation.

## Key findings
- US-DOE-IDP-GRID-MATERIALS: the IRA sec. 50161 unobligated balance was rescinded by P.L. 119-21 sec. 50402(b)(2)(H). The Butler Works selection is reheat-furnace electrification at an electrical-steel plant, not GOES capacity.
- US-DOE-GRID-RDD: P.L. 119-74 sec. 311(b) ($375m) is now live as the Grid Supply Chain Program. Its first NOFO, Grid SCALED ($237m), was issued 2026-10-30 and covers transformers, components, materials, refurbishment and reuse.
- US-DOE-GEN3-SMR: Tier 1 went to TVA and Holtec ($400m each, Nov 2025). Tier 2 (~$94m, May 2026) covers ESPs, RPV assembly equipment (BWXT), forgings and fuel fabrication.
- US-DOE-LEU-HALEU: $2.7bn of task orders were issued 2026-01-05. IRA sec. 50173 availability ended 2026-09-30.
- US-DOE-REE-GRANTS / COAL-BYPRODUCT: there are 2026 CMEI selections ($134m, $75m). Neither release cites a statute.
- US-H2HUBS: the program is feedstock-diverse in statute (fossil, renewable, nuclear), so "Green Hydrogen" understates its scope. A Gas row is added.
- IRA sec. 50143 allows non-plug-in hybrids. The reported GM hybrid restructuring therefore stays within the statute.

## Unresolved
- Award-level effects of the 2025-05-30 and 2025-10-01 terminations: DOE published no lists.
- Status of the EERE/CMEI R&D offices (SETO, WETO, GTO, VTO, HFTO) after the 2026 realignment.
- DC-GRIDS project status. The ARPA-E page could not be fetched (TLS error).
- EPAct 2005 sec. 712 (50143 component eligibility), P.L. 118-42 sec. 311 (Gen III+ authorization) and EISA sec. 615(d) were not read.
- Coal $625m program: no selections were found.
- Battery workforce initiative: no primary source was found.
- US-DOE-EV-MFG-GRANTS and US-DOE-MESC-IRA-50143 duplicate one statutory program.

## Recommended IPS corrections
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
