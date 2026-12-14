# tax_doefin staging notes (2026-12-14)

Scope: 32 programs (IRC credits and FEOC rules, fossil tax preferences, DOE loans/EDF, DOE grid and transmission programs, 202(c), LNG, SPR, rural/tribal finance).

## Files

- `program_sector_node.csv`: 178 rows. These replace all existing Atlas rows for these 32 programs.
- `ips_mapping_review.csv`: 85 IPS mappings. Verdicts: 60 confirmed, 9 reclassified, 5 too_broad, 11 unsupported.
- `program_updates.yml`: 32 entries, each with 3 snapshots.
- `sources.csv`: 10 new source ids.

## Method

- **Sources fetched this session (source_checked):**
  - Statutes from law.cornell.edu: 26 USC 45X, 48C, 48E, 6417, 45U, 45V and 45Q.
  - Treasury jy2779 (48C Round 2).
  - DOE pages: the 2026-01-22 loan portfolio review, the EDF homepage, the EDFP page, the TFP selections, the SPARK release (2026-09-24) and the 2026 202(c) orders.
  - Two SPR releases.
- **Repository tables:** Observed-use rows cite two tracker tables, `outputs/federal_spending/awards_classified.csv.gz` and `outputs/institutional_atlas/tables/program_sector_observed.csv`. These rows are source_checked against the repository table only. They are not checked against USAspending.
- **ai_extracted:** Everything else, including 30C/30D/45W/48D, the fossil provisions, the NDAA, 163(h), the LNG listing and the IRA 501xx sections.
- **Tracker account-line attributions** for DOE loan accounts are shared equally across LPO programs, so they are not used as observed use. Only award-level loan face value is used.
- **Tax-expenditure projections** in `program_fiscal_attribution.csv` are split by tracker rules. They are not observed use, so they are not used.
- **Deviation from the "tech cells only" rule:** For the EDF (1706) critical-minerals rows, `sector_id=critical_minerals` is used with no tech, because the EDFP page names no mineral or end technology. Assigning tech cells would add an attribution the source does not make.
- **45X FEOC timing:** `valid_from` 2025-07-05 means "taxable years beginning after 2025-07-04".
- **Placement of 45X items:**
  - 45X battery cells sit at Batteries|Components and modules at Batteries|Assembly.
  - The tracker files cell plants under Assembly (ATVM/LOANS-BATT observed rows follow the tracker).

## Unresolved items

1. **48D and solar wafers:** Does the 48D final rule (89 FR 84732) treat solar-grade polysilicon or wafer manufacturing as semiconductor manufacturing? The FR API abstract was silent. No Solar rows were added.
2. **LPO-NUCLEAR tracker value:** The tracker shows $24.1bn latest face for Georgia Power, including a 2026 transaction. That transaction may be the $26.5bn Southern Company EDF utility loan, which DOE does not describe as nuclear. Palisades appears as only $49m face.
3. **FED-TRANSMISSION-LOANS observed loans:** These (Grain Belt, PacifiCorp, AEP Texas, AEP Transmission, JCP&L) look like Title 17/1706 transactions, not IRA sec. 50151 loans. The program attribution needs review, and so does Grain Belt's 2025 cancellation.
4. **Loan statuses not checked:** Plug Power, Li-Cycle, Redwood, Thacker Pass (zero net face in the tracker), CelLink and Rivian (after 2026-01-22). It is also unknown which battery loans, if any, were in DOE's $83bn restructuring.
5. **USDA New ERA / PACE status:** The rd.usda.gov page returned 403. The rural/tribal bundle status rests on RUS award data and the rescission of the TELGP IRA balance.
6. **NDAA FY26 sec. 842:** The vocabulary has no enacted-not-yet-applicable implementation status, so the program is kept as `unknown`. DFARS implementation was not checked.
7. **202(c) plant fuels:** The orders page states the fuel only for Campbell. Coal for Eddystone, Centralia, Craig and Schahfer, and the fuels for Culley, Stanton and Wagner, come from outside the page.
8. **Uncodified P.L. 119-21 rule:** The 2026-07-04 beginning-of-construction exception for wind/solar 48E/45Y was not re-read this session. The same applies to the effective dates of secs. 70514 (metallurgical coal) and 70524 (7704 additions).
9. **48C:** The Round 1 project list was not checked. Nuclear allocations are named only without a stage.
10. **LNG:** The dates of the 2024 pause and its lifting come from prior knowledge, not a fetched source.

## Recommended IPS corrections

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
