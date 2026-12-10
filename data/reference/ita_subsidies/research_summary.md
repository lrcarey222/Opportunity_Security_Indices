# Italy subsidy-value ledger: summary

This ledger covers central-government support for energy and critical-minerals industrial policy in 2018-2025, with 2026 items listed separately. It follows the CEEPR RC-2026-10 basis.

- **File:** `ita_awards.csv`, 126 rows, built by `../ita_tools/build_ita.py` (run `python -I ita_tools/build_ita.py ita`). Amounts are in **full EUR**.
- **Block tags:** the start of each `notes` field carries a block tag such as `[A Batteries]`.
- **Status counts:** awarded 89, binding 13, consumer_levy 14, cancelled 4, announced 4, eu_level 2.
- **Rows without an amount:** 20. These are memo or double-count-guard rows, plus Ecobonus 2022-23, where the ENEA tables were not read.
- **Dates:** "Date: year only" rows use YYYY-01-01.

## Face value counted, 2018-2025
"Counted" means status awarded or binding, with an award year from 2018 to 2025.

| Block | Rows | EUR m | Main items |
|---|---|---|---|
| D Demand side | 26 | 189,179 | Superbonus 165,815 (2020 0.5bn, 2021 16.4, 2022 55.9, 2023 81.0, 2024 ~6.7, 2025 5.3); Ecobonus ~15,277 (55% of investments, 6 of 8 years); Ecobonus auto 4,207 (annual allocations 2019-25); Transizione 5.0 2,459; ERP housing instrument 1,381; home chargers 40 |
| C PNRR energy deployment | 22 | 12,108 | Grids 5,463 (smart grids 3,610+450, resilience 563, Tyrrhenian Link 500, SACOI3 200, smart transmission 140); biomethane 2,236; agrivoltaics 1,099; energy communities 796; H2 valleys 590; H2 rail/road 345; gas lines 420; H2 R&D 300; transition fund 300; SME self-generation 155; charging 136; district heating 118; workforce 100; CRM 50 |
| G SACE | 9 | 11,876 | Garanzia Green 2021-24 9,879; export credit (foreign) 1,997 |
| B Clean-tech manufacturing | 15 | 3,660 | IPCEI hydrogen 2,659 (Hy2Infra 994, Hy2Tech 888 + De Nora 50 + M2C2 I5.2 228, Hy2Use 499); Ansaldo Energia equity 580; GTF 250; 3Sun 89.5; Solitek 31; Midsummer 17; Italian Green Factory 33 |
| H R&D (IEA public energy RD&D, 2018-23) | 6 | 3,160 | ~453-573 a year; includes bill-funded Ricerca di Sistema; no 2024-25 |
| E Steel (Acciaierie d'Italia) | 6 | 1,765 | Invitalia equity 400; convertible shareholder loan 680; bridge loans 320+100; 2025 loan 200; development contract 65 |
| A Batteries | 6 | 1,193 | FIB Teverola 2 IPCEI 505.8; IPCEI Batt 1 residual 68; EuBatIn residual 565 + Midac 37.5; FIB 2018 development contract 16.8 |
| F Critical minerals | 1 | 11 | Mineraria Gerrei fluorspar mine 11.3 |
| **Total** | 91 | **222,952** | |

- **Without Superbonus and Ecobonus:** EUR 41.9bn.
- **Without the zero-ratio items too** (SACE guarantees, export credit, equity, ADI market-rate loans; see `ita_ratios.md`): roughly **EUR 28bn**.
- **By instrument (EUR m):** tax credits 183,551; grants 23,609; guarantees 11,876; other 1,381; equity 1,230; convertible 680; loans 625.
- **Foreign (SACE export credit):** EUR 1,997M.

**By year (EUR m):**

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| All counted | 2,285 | 2,504 | 3,851 | 25,702 | 65,880 | 88,640 | 18,509 | 15,581 |
| Without building tax credits | 470 | 579 | 1,536 | 5,177 | 9,980 | 7,640 | 8,202 | 8,275 |

PNRR programme rows are dated to the main concession year, so the by-year split for blocks C and B is approximate.

## Not counted
- **Cancelled (EUR 3,932M):**
  - PNRR hydrogen in hard-to-abate sectors, EUR 2bn (includes the DRI d'Italia EUR 1bn, listed again as its own cancelled row).
  - PNRR offshore/innovative renewables, EUR 675M.
  - ACC Termoli gigafactory, EUR 256.6M (TAM award of Apr 2023; funds withdrawn Sep 2024; project cancelled Feb 2026).
- **Announced:** PNRR net-zero manufacturing remainder, EUR 610.5M (awarded mainly in the 2026 window); Italvolt (no award); Fondo nazionale del made in Italy critical-raw-materials window (no investment identified); iperammortamento 2026.
- **eu_level (EUR 425.6M):** 3Sun TANGO, EU Innovation Fund, EUR 118M; ELMED interconnector, CEF, EUR 307.6M.
- **consumer_levy (noted only):**
  - GSE electricity renewables incentives via ASOS/A3: 2018 ~11.6bn, 2019 11.4, 2022 6.4, 2023 7.1, 2024 8.9 (2020-21 not found).
  - Advanced biomethane/biofuel support (SA.48424), TAM sum EUR 3.24bn.
  - Energy-intensive user levy reductions (SA.38635), EUR 1.49bn.
  - Amounts not compiled: FER X transitorio (2025 auctions), FER 2, Conto Termico, Ricerca di Sistema, Energy Release 2.0 (contracts Dec 2025 to Jan 2026, reference LCOE EUR 71.11/MWh).
  - No GSE renewables incentive paid from the State budget was identified. The 2021-23 State transfers that zeroed system charges are price relief, below.
- **Memo rows (double-count guards):**
  - PNRR M2C3 I2.1 (EUR 13.95bn) sits inside Superbonus.
  - PNRR M4C2 I2.1 IPCEI (EUR 1.5bn) sits inside the IPCEI rows.
  - PNRR M2C2 I5.1B strategic supply chains (EUR 3.2bn): energy share unknown.
  - IPCEI Hy2Move: amount not published.
  - Sismabonus and Bonus facciate are not energy measures.
  - Fondo Italiano per il Clima (EUR 4.4bn over 2022-26, foreign).
  - Amur GCC SACE share.
- **Excluded (notes only):**
  - Consumer energy-price relief: ~EUR 5.5bn in 2021 (Bruegel via OCPI); ~EUR 60bn in 2022 (Camera DFP 8, net-borrowing impact); 2023 ~EUR 20-25bn (verify). Roughly EUR 90bn over 2021-23 (verify). This covers bonus sociale, zeroed system charges, excise cuts, VAT cuts and firms' energy tax credits.
  - Transizione 4.0 (not energy-specific).
  - ZES unica credit (not energy-specific).

## 2026 items (listed separately; 13 rows, EUR 1,427.5M with amounts)
- **TAM awards:**
  - Eni Storage Systems, Brindisi batteries: CISAF grant 250.7, soft-loan aid 13.4 (nominal 99.3), development contract 35.0.
  - Renesys Energy, 49.4; UNE Evolution, 32.1; Prysmian Powerlink, 22.1; Hitachi Energy, 12.6.
  - Italian Green Factory: ERDF 11.0, plus a 49% Invitalia stake (amount not published).
- **Acciaierie d'Italia:** ILVA loan 149; rescue-loan ceiling EUR 390.8M (EC 9 Feb 2026), of which 241.8 remains beyond the ILVA loan.
- **De Nora:** total redefined to EUR 50.35M (Sep 2026; recorded in the 2023-24 rows).
- **Other:** FER X definitivo auctions; Conto Termico 3.0; net-zero manufacturing sportello (Jan-Apr 2026).

## Items likely in CEEPR's Europe figures for Italy
CEEPR covers batteries, EVs, rare earths and wind.
- **Batteries:**
  - FIB/Seri Teverola 2, IPCEI, EUR 505.8M (417.0 in 2022 + 88.8 in 2024).
  - Midac, EuBatIn, EUR 37.5M.
  - FIB development contract 2018, EUR 16.8M.
  - The EuBatIn residual (~EUR 565M, if awarded; renunciations reduce it).
  - ACC Termoli, EUR 256.6M: TAM 2023 award, later cancelled. Check whether CEEPR counts it.
  - Eni Storage Systems, ~EUR 299M of aid: falls in 2026, outside CEEPR's 2018-25 window.
- **EVs:** Ecobonus auto is demand side. No Italian EV-assembly grant of EUR 10M or more was found in TAM. Piaggio (EUR 35.4M, 2023) and Magna PT (EUR 20.2M, 2023) development contracts may be EV-related (verify).
- **Wind and rare earths:** no Italian national award found. Italy is probably near zero in CEEPR's wind and rare-earth totals.

## Gaps and caveats
1. **PNRR rows are allocations, not awards.** Rows use the revised-plan allocation from OpenPNRR (ReGiS data extracted June 2026). Italia Domani and MIMIT block automated access (403 / connection refused), so award-level checks were limited to TAM, MASE PDFs and the press. Final PNRR closure (Aug 2026) may change the amounts.
2. **IPCEI company splits are mostly unpublished.** Rows use Fondo IPCEI resource allocations (DD 8 May 2024) minus known awards. EuBatIn renunciations and the 10 Nov 2025 reallocation (annex confidential) make these upper bounds.
3. **Superbonus mixes two bases.** 2020-23 use Istat accrual deficit impacts (% of GDP converted to EUR; Istat total >EUR 150bn). 2024-25 use the Camera whole-period figure (~165bn) and ENEA onere data (129.49bn at end-2025 vs 124.18bn at end-2024). ENEA concluded-works data lag by about a quarter.
4. **Ecobonus costs rest on an assumption.** The 55% blended deduction rate is an assumption. The 2022 and 2023 investment totals were not retrieved; ENEA reports exist.
5. **Ecobonus auto figures are allocations, not spending.** The 2020-21 allocations may overlap, and the 2022-24 amounts include ICE bands.
6. **SACE figures are face values.** The 2021-22 Green figures are approximate (press releases), 2025 is missing, and the energy share is unknown. The export-credit list is partial: fossil deals from NGO sources, with no SACE renewable export deals compiled.
7. **TAM coverage is thin for Italy.** Data were pulled at EUR 10M or more for 2018-26, and at EUR 1M or more for 2024-25 (2022-23 at EUR 1M exceeded export limits because of COVID entries). Italy's TAM coverage for 2024-25 looks thin.
8. **R&D:** IEA totals include bill-funded Ricerca di Sistema and overlap PNRR hydrogen R&D from 2022. No ENEA or MASE line-item budgets were compiled.
9. **Critical minerals** support is near zero: there is no deployed fund investment and the PNRR M7 CRM measure is EUR 50M. No rare-earth projects were found.

## Main sources
- **EU State Aid Transparency Award Module (TAM):** Italy exports in `dl/tam`, `dl/tam1m`.
- **OpenPNRR API (Openpolis; ReGiS/Italia Domani data):** openpnrr.it/api/v1/misure/{id}.
- **MIMIT:** IPCEI pages and DD 8 May 2024 (via the Wayback Machine). **MASE:** H2 Valleys webinar (Dec 2023).
- **Camera dei deputati:** Superbonus dossier OFP 04; Ilva theme page (Mar 2026); DL 84/2024 theme page. **Corte dei conti:** SACE 2024 report (Doc. XXXV n. 3).
- **ENEA:** Superbonus report 31/12/2025; detrazioni supplement 2025. **ARERA:** 344/2025 and 301/2026 (renewables incentive cost). **IEA:** RD&D database (local extract, `osi-worktrees/ausub`).
- **Company and press releases:** Seri Industrial, De Nora, Sole 24 Ore, Il Post, Qualenergia, Teleborsa. **EC Hy2Use factsheet.** **Oil Change International.**
