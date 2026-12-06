# Export controls ledger: clean-energy supply chains (as of 1 Dec 2026)

File: `export_controls_ledger.csv` (64 rows, 25 measures; one row per measure x layer x node). Coded by hand from primary texts where read; Global Trade Alert data was not copied or used for any field.

## Coverage
| Measure id | Status at 1 Dec 2026 | Evidence |
|---|---|---|
| CHN-2023-39 graphite (eff. 2023-12-01) | in_force | high (MOFCOM text read) |
| CHN-2023-23 Ga/Ge (eff. 2023-08-01) | in_force | high |
| CHN-2024-33 antimony (eff. 2024-09-15) | in_force | high |
| CHN-2024-46 US ban clause 2 (Ga/Ge/Sb/superhard; graphite review) | suspended to 2027-01-27 | moderate |
| CHN-2025-10 W/Te/Bi/Mo/In (2025-02-04) | in_force | high; only tellurium mapped |
| CHN-2025-18 seven rare earths (2025-04-04) | in_force | high |
| CHN-2023-57 catalogue, rare-earth tech (Dec 2023) | in_force | moderate (secondary/CSET translation) |
| CHN-2025-28 catalogue, cathode + lithium tech (2025-07-15) | in_force | moderate |
| CHN-2026-48 draft catalogue, 12 PV technologies (2026-10-16) | legislated_not_in_force (comment to 15 Nov; temporary registration live) | moderate |
| CHN-2025-55/56/57/58/61/62 (Oct 2025 package) | suspended to 2027-01-10 | 57, 58 high; others moderate |
| COD-2025-001 cobalt suspension | lifted 2025-10-15 | moderate |
| COD-2025-004 cobalt quota (96,600 t/yr 2026-27) | quota | moderate |
| IDN-2020-NICKEL, IDN-2023-BAUXITE | in_force | moderate |
| ZWE-2022-LIORE | in_force | moderate |
| ZWE-2026-SUSP | quota (resumption under producer quotas from Apr 2026) | moderate |
| ZWE-2027-CONC | legislated_not_in_force (1 Jan 2027) | moderate |
| NAM-2023-ORE | in_force | moderate |
| GAB-2029-MN manganese ore | legislated_not_in_force (1 Jan 2029) | moderate |
| USA-2026-DPA scrap/black mass authority | legislated_not_in_force | moderate |

## Verification of the questions raised
- Suspension chain, Oct 2025 package: 2025 No. 70 (7 Nov 2025) suspended Nos. 55, 56, 57, 58, 61, 62 to 10 Nov 2026. MOFCOM-GAC Announcement 2026 No. 58 (issued 9 Nov 2026, page read on mofcom.gov.cn) continues the suspension 11 Nov 2026 to 10 Jan 2027. Confirmed: the "pause to 10 January 2027" claim is right, but it is carried by 2026 No. 58, and the Announcement 58 (2025) battery rule is one of six measures covered.
- Ga/Ge/Sb US ban (2024 No. 46 clause 2): suspended by 2025 No. 72 (9 Nov 2025 to 27 Nov 2026). Multiple secondary reports say MOFCOM Announcement 2026 No. 59 (signed 23, published 24 Nov 2026) extends it 28 Nov 2026 to 27 Jan 2027. I did not read No. 59 itself; the status_source_url is the MOFCOM link given by a secondary report. Note the two deadlines differ (10 Jan vs 27 Jan 2027). Clause 1 (military end-users) stays in force.
- April 2025 seven rare earths (No. 18) was never suspended.

## Unverified or gaps (do not treat as confirmed)
- Effective dates of 2025 Nos. 56, 61, 62 not confirmed (56 assumed 2025-11-08 and flagged; 61 and 62 left blank).
- Dec 2023 catalogue (2023 No. 57): primary MOFCOM page not located; entry wording and 21 Dec 2023 date from secondary sources. Same for the July 2025 amendment (2025 No. 28; MOFCOM page not read).
- Texts of 2024 No. 46, 2025 Nos. 55, 56, 61, 62 were not read directly (summarised via search); confidence moderate.
- DRC: primary ARECOMS texts not located (IEA policy pages used). Announcement date 20 Sep vs 21 Sep 2025. A report of a separate DRC ban on copper/cobalt concentrate exports was not verified and not coded.
- Indonesia: announcement date of nickel ban and exact effective day of bauxite ban (June 2023; commonly 10 June) not verified; regulation text not read. Current in-force status assumed.
- Zimbabwe: instrument numbers not found; status after April 2026 (all producers resumed? quotas size?) not verified; whether the Jan 2027 concentrate ban takes effect on schedule is open.
- Namibia: gazette text not located; 7 Jun 2023 per IEA/Chamber of Mines. Gabon: date is report date.
- HS codes: only where primary text lists them; 8/10-digit converted to HS6. Codes in CHN texts are "reference" codes. Natural/artificial graphite codes (No. 39) overlap (380190, 681519). Ore rows for foreign measures have no HS codes by design.
- Node mapping is judgemental: antimony to Solar (PV glass), Ga/Ge to Solar/Grid, Te to Solar (CdTe), bauxite to Solar/Grid (aluminium), rare earths to Wind and Electric Vehicles (magnets). Tungsten, bismuth, molybdenum, indium (No. 10) and superhard items (No. 33) are noted but not mapped.
- Not found / not coded: Russia (2024 talk of limiting nickel, titanium, uranium export did not surface as an enacted measure; only precious-metal scrap, lead licensing, photonics materials decrees seen, none clearly clean-energy); Philippines raw nickel ore ban (not researched); Chile, Mali (not researched); EU/Japan controls (none found targeting clean-energy nodes). US BIS rules not searched beyond the Jul 2026 DPA scrap determination.
