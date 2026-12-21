# fin_def_b staging notes (2026-12-14)

Scope: sector/supply-chain rows, IPS mapping review and status for 18 programs (EXIM general/nuclear/SCRI/Vault, IRA DPA 30001, NDS acquisitions, NIST MEP, Manufacturing USA, NSF Engines, outbound investment, REE magnet finance, New ERA, Russian uranium ban, SBIC, trade-deal energy purchases, USG minerals equity, USTDA, Westinghouse AP1000).

Files:
- program_sector_node.csv: 69 rows. These replace all existing Atlas rows for the 18 programs.
- ips_mapping_review.csv: 25 IPS mappings reviewed. Verdicts: 10 confirmed, 3 reclassified, 3 too_broad, 2 outdated, 7 unsupported.
- program_updates.yml: 18 program entries.
- sources.csv: 26 sources. Some reuse existing ids and were re-fetched this session; the others are new.

Verification rules applied:
- A row is source_checked only when its source was fetched on 2026-12-14 and confirmed the value.
- Statute rows that were checked in the 2026-12-13 batch but not re-fetched in this session are ai_extracted.
- Rows that rest on secondary sources or search summaries are ai_extracted.

## Key findings (descriptive)
- **EXIM general (12 U.S.C. 635(l)) targets some sectors by statute.** The Program on China and Transformational Exports names renewable energy, energy efficiency and energy storage, and semiconductors. It sets a goal of reserving at least 20 percent of the applicable amount. It expires on 2026-12-31, the same date as the EXIM charter.
- **EXIM award rows in the repository record documented use in these sectors:**
  - Perpetua (antimony, Idaho), FY2026, about USD 2.9bn.
  - Reko Diq (copper, Pakistan), FY2026, USD 1.25bn.
  - Mozambique LNG, FY2019.
  - Bapco (Bahrain), FY2024 and FY2025.
  - No nuclear transaction appears in these rows.
- **EXIM SCRI and Project Vault releases name no specific minerals.** All IPS tech cells for Vault are unsupported. The tracker's Vault cell split comes from award rule 32, which assumes a mineral mix; it is not evidence of what the reserve holds.
- **IRA sec. 30001 DPA money:**
  - Formal scope is the five areas in the 2022-06-06 determinations.
  - DOE's documented use is heat pumps only: a USD 250m funding opportunity (2023-04-18), with round 1 at USD 169m.
  - DoD reportedly used IRA DPA funds for critical minerals, e.g. USD 90m to Albemarle at Kings Mountain. This rests on a search summary because the DoD page returned 403.
  - The tracker splits account 089-0360 across Grid, Solar and Hydrogen using assumed shares. No awards were found in those cells.
- **NSF Engines with energy or minerals topics:**
  - Energy Storage Engine (Upstate NY) and Florida Semiconductor Engine (2024).
  - Great Lakes RENEW, which includes critical-mineral recovery (2024).
  - Critical Materials Crossroads, Critical Mineral Accelerator (Alaska) and Grid Modernization (Carolinas) (2026-07-14).
- **Outbound investment.** A Title VIII NPRM was issued on 2026-10-22 and comments closed on 2026-12-07. No final Title VIII rule has been issued; 31 CFR part 850 has been in force since 2025-01-02.
- **ReElement.** ReElement reportedly stopped pursuing its USD 80m OSC conditional loan (Mining Technology, 2026-07-13). Vulcan's USD 620m loan reportedly remains in place.
- **Crucible Metals (Korea Zinc).** The USD 210m CHIPS award is a Final Award (NIST page). The products listed include copper, gallium, germanium, indium and antimony.
- **NDS stockpile tenders.** The reported cobalt and lithium carbonate tenders were cancelled (Oct 2025 and 2026-08-03). No stockpile award was found.

## Unresolved
- **EXIM reauthorization.** It was not confirmed enacted as of 2026-12-14. EXIM authority, the transformational exports program and SCRI all end on 2026-12-31 unless extended. A Senate draft would extend the charter to 2036, not 2031 as the Atlas record says.
- **New ERA current status** is kept as unknown. USDA pages returned 403. About USD 9bn of USD 9.7bn was obligated by 2025-01-10, and the effect of the 2025-03-25 plan-revision window is not known.
- **Westinghouse AP1000.** No primary Commerce document was found. FID, definitive agreements and the link to Japanese financing were not confirmed.
- **Japan and Korea energy-purchase pledges** were not found in the official texts fetched. The Korea fact sheet of 2025-11-13 has no energy-purchase text.
- **Atlantic Alumina** (amount, instrument, agency, date) and the legal authority for each USG equity stake are not confirmed.
- **EXIM program attribution** for Perpetua and Reko Diq (MMIA, SCRI or general) is not stated in the award data.
- **USA Rare Earth** support is a letter of intent; no Commerce primary document was fetched.

## Recommended IPS corrections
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

## Changes relative to existing Atlas rows
- **US-IRA-DPA-30001:**
  - The previous Grid/Solar/Hydrogen 'stated_targeting' rows from the program map are replaced by formal_eligibility rows citing the 2022 determination.
  - Heat-pump node rows and a DoD lithium observed_use row are added.
  - implementation_status changes from expired to active_legacy_only, because awards are still being administered.
- **US-RUS-NEW-ERA:** observed_use rows from the tracker are added, with assumption caveats. A Nuclear potential_applicability row is added (zero-emission systems).
- **All `ips_mapping` basis rows are removed.** Their content is assessed in ips_mapping_review.csv.
