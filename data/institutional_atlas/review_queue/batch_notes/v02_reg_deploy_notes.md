# reg_deploy staging notes (2026-12-14)

Scope: sector/supply-chain coverage and status for 31 regulatory, deployment and state programs.
Descriptive only. These files replace all existing Atlas `program_sector_node` rows for these programs.
The existing rows were IPS imports (basis `ips_mapping`).

Files:
- `program_sector_node.csv`: 101 rows. 23 formal_eligibility/explicit_targeting rows and 8 observed_use rows are source_checked. The rest are ai_extracted.
- `ips_mapping_review.csv`: 67 IPS mappings reviewed. 50 confirmed, 5 unsupported, 4 reclassified, 4 too_broad and 4 not_reviewed.
- `program_updates.yml`: 31 programs, each with status and three snapshots.
- `sources.csv`: 16 new sources.

## Method notes
- **Tracker attribution not used as observed use for regulatory programs.** The tracker attributes BLM accounts 014-1109 and 014-1917 to US-FED-ENERGY-PERMITTING and US-FOSSIL-LEASING-ROYALTY. That attribution comes from program_map shares on agency operating accounts, not from program awards, so it is not recorded as observed use. The same dollars are counted under both programs.
- **Observed use rows for US-FTA-LOW-NO, US-NEVI-CFI and US-IIJA-AML cite program_sector_observed.csv.** Account 014-5015 also includes AML grants funded by fees before the IIJA (FY2018-21).
- **State award bundles** (battery, EV, solar, LNG): observed_use comes from the GTA NIPO entries listed in the IPS record. The repository has no product or stage detail for each entry, so these rows are ai_extracted.
- **Stage taxonomy:**
  - Battery cells are Components and packs are Assembly (config/supply_chain_stages.yml).
  - Pipelines are Assembly and their operation is Deployment.
  - Methane rules cover production, processing and transmission sources. That is Extraction, Refining and Assembly, not Recovery.

## Unresolved
- US-AUTO-232: whether Annex I includes HTS 8507.60 lithium-ion batteries; partner rate changes after April 2025; Proclamation 10984 for trucks.
- US-NJ-SOLAR-DECOMMISSIONING: whether facility owners must remove and recycle panels now, or only once DEP adopts rules. The njleg fetch failed.
- US-FTA-LOW-NO: whether there is authority beyond FY2026 (surface transportation reauthorization or extension).
- US-HEMLOCK-POLYSILICON: how much has been disbursed since 2025-01; the Michigan component.
- US-STATE-COPPER-MINE: the Ingham County lawsuit; the financing conditions.
- US-WIND-FEDERAL-RESTRICTIONS: the court opinion was not fetched; the holding comes from secondary summaries.
- US-PIPELINE-PERMITTING-2023-25: whether the EO 14156 emergency was continued after 2026-01-20.
- US-FOSSIL-LEASING-ROYALTY: the section number of the geothermal leasing provision in P.L. 119-21.
- US-NRC-LICENSING-REFORM: reactor manufacturing and fuel-cycle scope.
- Status stays unknown for US-NJ-SOLAR-DECOMMISSIONING, US-STATE-BATTERY-INCENTIVES, US-STATE-EV-INCENTIVES, US-STATE-SOLAR-INCENTIVES and US-STATE-H2. These are bundles of firm-specific awards or measures, and their status differs by award. US-NJ-SOLAR-DECOMMISSIONING has an unresolved implementing-rule question.

## Recommended IPS corrections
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
