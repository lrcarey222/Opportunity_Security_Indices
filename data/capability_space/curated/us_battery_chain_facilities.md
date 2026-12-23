# US battery supply-chain facilities (`us_battery_chain_facilities.csv`)

One row per US facility record at battery supply-chain stages BSC-S2 (refining and conversion), BSC-S3 (components and materials), BSC-S4 (cell manufacturing) and BSC-S7 (recycling and recovery), with status as of December 2026 (NAATBatt rows: September 2026). Registered as source `curated_battery_chain_facilities` (`config/capability_space/sources/curated_battery_chain_facilities.yml`). The rows are reference records, not observations: they are not loaded into the observation store.

The table is generated, not hand-edited. `cs_bf_build()` in `R/capability_space/cs_battery_facilities.R` builds it from tracked files. `tests/testthat/test-capability-space-battery-facilities.R` rebuilds it and fails if the committed CSV differs. To change a row, change the input file or the documented rule constants in that R file, rebuild, and commit both.

## Inputs (all tracked)

| File (under `outputs/portfolio/pilot_us/battery_chain/research/` unless shown) | Used for | Licence |
|---|---|---|
| `pipeline_plants.csv` (85 rows; `pipeline.md`) | Primary record for lithium chemicals, CAM, pCAM, anode material and cells | OSI curation. 57 rows carry a GCIM facility id; GCIM-derived capacity and the id are kept as in the existing `us_battery_cell_plants_ownership.csv` precedent, but the GCIM redistribution terms are **unsettled** |
| `naatbatt_components.csv` (`naatbatt.md`) | New records: US electrolyte (26), separator (16) and foil (8) rows. The 3 Canadian rows are dropped | NAATBatt/NLR for DOE, Lithium-Ion Battery Supply Chain Database (Sept 2026): use and copying are free provided the notice is kept. Credit DOE/NLR/Alliance/NAATBatt; do not use their names to endorse products |
| `naatbatt_locations.csv` | Coordinates and precision for pipeline plants (attributes only) | NAATBatt, as above |
| `pcam_lfp_plants.csv` (`pcam_lfp.md`) | US rows (7) are cross-references only (`also_in`) | OSI curation |
| `lithium_ownership_projects.csv` (`lithium_ownership.md`) | US rows (5) are cross-references only; `owners` is copied to `ultimate_owner` | OSI curation; some rows cite GCIM |
| `data/capability_space/curated/us_battery_cell_plants_ownership.csv` | Cells: `cell_plant_id`, operator, ultimate owner, owner HQ and Chinese link | `curated_ownership` source |

Notice required by NAATBatt: *Lithium-Ion Battery Supply Chain Database, NAATBatt International and the National Laboratory of the Rockies (formerly NREL) for the U.S. Department of Energy, current as of 22 September 2026.* Rows whose `data_licence` contains `naatbatt_free_with_notice` must keep this credit when published.

## De-duplication rules

1. **`pipeline_plants.csv` is the primary record** wherever a facility appears in it. Each pipeline row becomes one record `USBF-PL-<plant_id>`.
2. **Secondary OSI files never add records.** Every US row of `pcam_lfp_plants.csv` and `lithium_ownership_projects.csv` is mapped by hand to the pipeline row(s) it describes (`CS_BF_SECONDARY_XREF`, with the basis of each match). The secondary row's company, owner, capacity, status and source are quoted in `also_in`, so disagreements stay visible: for example, Ascend Apex 1 is 27 kt (GCIM-linked) in the pipeline and 12.5 kt phase 1 in `pcam_lfp_plants.csv`. The build stops if a US row of either file is missing from the crosswalk, or if a crosswalk key no longer exists.
3. **NAATBatt component rows become records `USBF-NB-<naat_id>`.** The pipeline has no electrolyte, separator or foil rows, so they cannot duplicate it. Several NAATBatt rows are phases or expansions of one site (Enchem Commerce GA 3044/3045; ENTEK Terre Haute 3052/3053, where NAATBatt itself warns that the site total must not be counted twice). They stay separate records and share a `site_group`.
4. **`site_group`** groups records with the same normalised operator, city and state, across all inputs (for example, Green New Energy Materials, Denver NC: pipeline LFP CAM row M09 and NAATBatt separator row 3057). It is a counting aid, not a verified site identity. Summaries report both records and site groups.
5. **Cells are included and cross-referenced, not re-curated.** All 38 pipeline cell rows are included as BSC-S4 records, so stage counts are complete. `cell_plant_id` points to `us_battery_cell_plants_ownership.csv`. Operator, ultimate owner, owner HQ and Chinese link are copied from that table, and its detailed status text is quoted in `notes`. The test checks that the two tables agree on state, status, nameplate and owner HQ. Pipeline row C33 (Gotion Big Rapids, cancelled) has no row in the ownership table: it keeps the pipeline's operator and owner HQ, and its source-row conflict (stage "cells" but a status note describing a cathode/anode materials project) is flagged in `notes`.

## Stage assignment

- `pipeline_plants.csv` stage: `lithium` -> BSC-S2; `cam`, `pcam`, `anode` -> BSC-S3; `cells` -> BSC-S4. NAATBatt electrolyte, separator and foil -> BSC-S3.
- One override (`CS_BF_STAGE_OVERRIDES`): L03 (R3 Lithium, Covington GA) -> BSC-S7. Its product is "lithium carbonate (recycled)" and its note says "recycled feed". `stages_covered` = BSC-S7;BSC-S2.
- `stages_covered` adds BSC-S1 to lithium projects whose product text names on-site extraction (brine, clay, DLE, geothermal, produced water). This is a text rule: projects that mine on site but whose product text does not say so stay BSC-S2 only.
- `recycled_feed = yes` where the pipeline product or status note, or a linked secondary row, says "recycled". Otherwise NA, meaning not stated (not "no").

## Coverage gaps (what the inputs do not contain)

- **BSC-S1:** no stand-alone mine or concentrator records. The tracked files hold no US lithium, nickel, cobalt, manganese or graphite mines as separate rows. Integrated brine, clay and DLE lithium projects appear only through `stages_covered`.
- **BSC-S2:** no nickel, cobalt or manganese refining or sulphate plants, and no purified or spherical graphite plants as separate rows (anode rows are BSC-S3 AAM).
- **BSC-S3:** no binder, cell can or casing plants, and no electrolyte-salt plants separate from NAATBatt's electrolyte rows. LiPF6 is named only in Koura/Orbia St. Gabriel (3066, planned) and in the notes of Honeywell Buffalo (3060).
- **BSC-S7:** one record (L03). US battery recycling and black-mass plants are not in the tracked files. The Redwood SC recycling operation is mentioned only in the status note of CAM row M04; no record was invented for it.
- **BSC-S5, S6, S8** are out of scope for this table.
- **County FIPS** is not present in any input and is not derived here. `lat`/`lon` with `location_precision` (address or town) come from NAATBatt. They are blank for 57 of the 135 records: the 7 named pipeline records, that is the multi-site and aggregate records (L09, L16) and the five plants NAATBatt does not locate (C24, L13, L18, M10, M12), and all 50 NAATBatt component records (`USBF-NB-*`, electrolyte, separator and foil), because `naatbatt_locations.csv` covers pipeline plants only. `naatbatt_city_differs = TRUE` marks 15 plants where NAATBatt names a different city from the pipeline. Check these before any county assignment.

## Columns

| Column | Meaning |
|---|---|
| `facility_id` | `USBF-PL-<pipeline plant_id>` or `USBF-NB-<naat_id>`. Stable while the source ids are stable |
| `stage`, `stages_covered` | Primary BSC stage; all stages the record covers (`;`-separated) |
| `segment` | lithium_chemicals, precursor_cam, cathode_active_material, anode_active_material, electrolyte, separator, current_collector_foil, cells |
| `product` | Source text (NAATBatt: its sheet label only) |
| `operator` | Pipeline `company`, or the ownership-table operator for cells, or the NAATBatt `company` (verbatim) |
| `ultimate_owner` | Only where a source states it: the cell ownership table, or `owners` in `lithium_ownership_projects.csv`. Otherwise NA (not stated) |
| `owner_hq_iso3`, `owner_hq_basis` | Owner HQ country codes (`;` for joint ventures) and where they come from. Pipeline `UNK` -> NA. NAATBatt gives HQ country only (naatbatt.md: AESC is coded Japan) |
| `chinese_link` | As curated in the pipeline or cell ownership table (none / owned / licence / ...); NA for NAATBatt rows |
| `status`, `status_source`, `status_as_of` | Normalised status (`CS_BF_STATUS`), the source's own value, and its date. NAATBatt `construction` -> under_construction. NAATBatt `planned` is kept as `planned`, not merged with the pipeline's `announced` or `pre_fid`. Cancelled and paused projects are kept |
| `online_year`, `online_year_basis` | Pipeline `online_year`. It is a start year for operating or ramping rows and an expected year otherwise. NA for NAATBatt rows: their notes sometimes give an SOP year, which is left in `notes` |
| `capacity_value`, `capacity_unit` | Nameplate as given, in the source's unit; never converted or summed across units. NAATBatt unit labels are unreliable (naatbatt.md), for example 'mm^2/yr' for separators. C33 and M07 carry the source's 0 for cancelled projects |
| `capacity_gcim_flag`, `gcim_facility_id` | `tag_cites_gcim` (the pipeline tag names GCIM as a basis), `gcim_match_only` (a GCIM id is matched, but the tag names another basis), `none`. Kept so the GCIM licence question stays visible |
| `record_type` | facility, multi_site (L09), aggregate_of_projects (L16) |
| `also_in` | Quoted secondary-file rows describing the same facility |
| `data_licence` | `osi_curation`, plus `gcim_terms_unsettled` and/or `naatbatt_free_with_notice` where those fields are present |
| `source_file`, `source_row_id`, `source_tag`, `source_detail`, `notes` | Provenance: the pipeline's [S]/[D]/[J] tag, source and status note, or NAATBatt notes (verbatim, whitespace collapsed) |
