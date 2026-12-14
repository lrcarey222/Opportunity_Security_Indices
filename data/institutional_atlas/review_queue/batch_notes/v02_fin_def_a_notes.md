# fin_def_a staging notes (2026-12-14)

Scope: sector/supply-chain rows, IPS mapping review and status snapshots for 19 finance, defence and security programs.
Files: `program_sector_node.csv` (92 rows, replaces all Atlas rows for these programs), `ips_mapping_review.csv` (40 IPS cells),
`program_updates.yml` (19 programs), `sources.csv` (22 new sources).

## Method
- Fetched this session: Federal Register texts of the 2019 rare-earth, 2022 battery-materials, 2022 energy and 2026 grid / large-scale
  energy / coal / petroleum / gas DPA sec. 303 determinations (FR API), the black-mass allocation order (91 FR 50701), 10 U.S.C. 4872,
  10 U.S.C. 149, 15 U.S.C. 720n, 15 U.S.C. 3722a, 15 U.S.C. 4652, 12 U.S.C. 635(l), CRS IF13215, the OSC home page.
- Not fetchable: war.gov, commerce.gov, eda.gov (403) and businessdefense.gov / acq.osd.mil (certificate error). Award facts for DoD
  rare-earth, DPA battery-materials, DLA GOES, Serra Verde and Natcast therefore rest on search summaries (ai_extracted, secondary sources registered as leads).
- Tracker observed rows: `program_sector_observed.csv` attributes accounts to tech x stage with program_map shares. Used only for
  CHIPS (single-sector accounts) and, with a limitation, for DOE DPA account 089-0360 under US-DPA-DETERMINATIONS. The US-DPA-T3-MATERIALS tracker
  cells (account 097-0360, about 96 percent "Out of scope", plus share-based Batteries/EV Components/Grid Refining cells) were not used as
  observed evidence because the shares appear to be assumptions, not award data.
- Rare-earth rows are attributed to Electric Vehicles and Wind following the critical_minerals sector profile (SC-MAGNETS); the instruments name materials, not end technologies.
- The `awards_classified.csv.gz` file holds no DoD, DLA, Commerce CHIPS or EXIM/DFC awards, so it gave no observed-use evidence for these programs.

## Recommended IPS corrections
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

## Unresolved
- Effect of a possible DPA Title I/III lapse between the 2026-12-11 sunset and the 2026-12-12 signature of H.R. 1520 on the black-mass order and Title III programs.
- EXIM reauthorization before 2026-12-31 (affects US-EXIM-CTEP and US-EXIM-DFC-LNG); none enacted per sources found.
- MP price-floor end date (8-K term about 2035-09-30 vs reported 2035-12-31); funding source of price-floor payments.
- Post-2024 awards under US-DOD-REE-MAGNETS and US-DPA-T3-MATERIALS; status for 2026 kept unknown for REE magnets.
- Alaska LNG: whether a final certificate issued (starts the 2-year expiry) and the form of federal participation.
- OSC conditional commitments other than Sunrise (Vulcan Elements, Niron, Energy Fuels, 6K) not verified; only one closed loan confirmed.
- CHIPS R&D: Natcast litigation status; CHIPS incentive award rounds open in 2026.
