# Germany federal subsidy-value ledger: summary (built 2026-11-30)

**Scope.** Federal government only. Länder co-funding is removed where it is known: IPCEI and steel awards use the federal share, with an estimated 70% marked "verify". Land-granted awards, such as NBank TCTF grants to Siemens Gamesa Cuxhaven and Stiebel Eltron, are excluded.

Coverage follows the NEIS policy framework:
- RD&D and demonstration;
- capital grants;
- production and revenue contracts (carbon CfDs, EEG transfers, H2Global);
- concessional loans, guarantees and public equity;
- enabling infrastructure (hydrogen core network, charging);
- export finance;
- demand-side purchase and retrofit incentives.

Fossil, gas-security and coal items are kept in their own block (K).

Excluded on purpose:
- **Consumer energy-price relief:** Strom- and Gaspreisbremse (core-budget run-off EUR 124m in 2024), the gas-storage levy offset (KTF 683 01, EUR 3.06bn in 2025) and the transmission-grid charge subsidy (KTF 683 09, EUR 6.5bn Soll 2026).
- **Strompreiskompensation** (KTF 683 03), excluded as energy-cost relief. Ist in EUR m: 2018 202, 2019 219, 2020 ~546 (verify), 2021 833, 2022 ~806 (verify), 2023 1,644, 2024 2,398, 2025 2,786.
- Pre-2022 EEG costs paid through the levy (not federal budget), except the 2021 budget subsidy.
- KWKG/CHP and offshore-grid levies.
- Rail.

**Period.** Awards and outturns dated 2018-2025. 2026 items sit in the same file, tagged `2026 item` in `notes`. Programme-year rows are calendar-year cash outturns (Ist), dated YYYY-01-01. Germany's fiscal year is the calendar year.

**Rules (MIT CEEPR RC-2026-10)**
- Grants count at full value at Bewilligung, taken as the TAM date of granting.
- Loans, guarantees and equity count at their below-market element (`deu_ratios.md`).
- Production-contingent contracts count at amounts paid.
- `announced`, `conditional` and `cancelled` rows are excluded.
- `eu_level` rows (EU Innovation Fund, EIB/InvestEU) are recorded but not counted.
- RRF co-financed national programmes count as national: Klimaschutzverträge, Hy2Infra, buses, ArcelorMittal.

## Files

- `deu_awards.csv`: **251 rows**. UTF-8 with BOM, the same 17 columns as the JPN, KOR and CAN files, amounts in full EUR. Each `notes` field starts with a block tag.
- `deu_ratios.md`: subsidy-ratio evidence.
- `deu_summary.md`: this file.
- Build scripts, re-runnable, in `scratchpad/deu_tools/`:
  - `tam_pull.sh`: TAM search and CSV export in half-year windows. Exports with more than ~1,000 rows require an emailed form.
  - `tam_title.sh`
  - `parse_ktf.py` and `resolve_ktf.py`: KTF Wirtschaftsplan parser. It is fragile; only the 3-number lines were trusted.
  - `build_deu.py`
  - `totals_deu.py`
- Raw pulls in `deu/dl/`: TAM exports (`tam/`, `tam2/`, `tam_deu_10m.csv`), Epl 60 PDFs 2020-2027, Haushaltsrechnung xlsx 2018-2025, FÖS KTF Soll-Ist analysis, KfW Förderreport 2023-2025.

**Rows by period:** 2018-25: 239; 2026: 12.

**Rows by status:** awarded 138, binding 101, cancelled 6, announced 3, eu_level 3.

**Rows by instrument:** grant 201, production_payment 23, loan 10, equity 8, other 6, guarantee 2, convertible_note 1.

**Foreign assets:** 19 rows (PtX Development Fund, international hydrogen projects, H2Global, Hermes renewables, Arafura).

## Totals by block

Counted rows only (`awarded`/`binding`), EUR million. Face = max_amount, except production contracts, which are taken at paid. The indicative subsidy column applies the `deu_ratios.md` ratios.

| Block | Rows 2018-25 | Face 2018-25 | Indicative subsidy 2018-25 | 2026 face |
|---|---|---|---|---|
| A IPCEI Batteries + Northvolt bond (federal 70% est.) | 12 | 1,395 | 1,245 | - |
| B IPCEI Hydrogen (Hy2Tech/Use/Move/Infra; federal 70% est.) | 40 | 3,768 | 3,768 | - |
| B Hydrogen core network loans (nominal; aid 26.3%) | 5 | 138 | 36 | 139 |
| C Steel (SALCOS 700, tkH2Steel 1,300, SHS 1,820 federal) | 5 | 3,820 | 3,820 | - |
| D Klimaschutzverträge (max EUR 2,791m; paid 0) | 15 | 0 | 0 | - |
| E TCTF clean-tech manufacturing and minerals (BMWK) | 8 | 363 | 363 | 50 |
| E Rohstofffonds equity (Vulcan) | 1 | 150 | 0 | 50 (Arafura) |
| F Umweltbonus (EV purchase bonus) | 8 | 10,357 | 10,357 | - |
| F Buildings (pre-BEG 2018-19 + BEG 2021-25) | 7 | 52,294 | 52,294 | - |
| F Charging infrastructure | 7 | 1,473 | 1,473 | - |
| F Buses / trucks (KsNI) | 10 | 1,905 | 1,905 | - |
| F EEW industry efficiency / BIK industrial decarbonisation | 14 | 2,469 | 2,469 | - |
| F Heat networks (BEW) / H2 transport (NIP) / PtL | 12 | 744 | 744 | - |
| G EEG account transfers (2021, 2024, 2025) | 5 | 45,777 | 45,777 | - |
| H International H2 (PtX fund, intl H2 projects, H2 cooperation outturns) | 11 | 790 | 790 | 90 |
| H H2Global (0.9bn window + Fertiglobe; paid 0) | 2 | 0 | 0 | - |
| J TSO equity (50Hertz, TransnetBW) / Hermes renewables | 3 | 2,433 | 0 | 5,762 (TenneT) |
| **Subtotal excluding R&D and fossil** | | **127,875** | **125,040** | |
| I R&D (BMWK + BMBF energy research, living labs, H2 flagships, e-mobility, NIP) | 34 | 7,931 | 7,931 | - |
| K Coal: lignite contracts (RWE 2,600 + LEAG 1,750), hard-coal tender premiums, hard-coal sales aid, APG | 22 | 10,064 | 10,064 | - |
| K Fossil / gas security (Uniper 34.5bn ceiling, SEFE 6.3bn, FSRU 1.0bn, Rosneft 0) | 4 | 41,820 | 1,020 | - |

Counted non-fossil face, excluding R&D, by year (EUR m):

| Year | Face |
|---|---|
| 2018 | 2,921 |
| 2019 | 2,268 |
| 2020 | 1,124 (building programmes gap) |
| 2021 | 18,754 |
| 2022 | 11,010 |
| 2023 | 21,306 |
| 2024 | 38,740 |
| 2025 | 31,751 |

Excluded by status (max_amount): cancelled EUR 2.76bn, announced EUR 4.66bn, eu_level EUR 0.69bn.
- Cancelled: Tesla 1.14bn, Northvolt TCTF 564m, ArcelorMittal Bremen/EHS, Cellforce, Northvolt IPCEI.
- Announced: H2Global extra windows 3.53bn, Rohstofffonds envelope 1bn, Vulcan grant balance.

**Reading the totals.** Two cash programmes dominate: BEG building grants (EUR 52bn) and EEG budget transfers (EUR 46bn). Without them, award-level industrial policy in 2018-25 comes to about EUR 30bn face (~EUR 27bn subsidy):
- hydrogen: EUR 4.7bn incl. the international programmes;
- steel: EUR 3.8bn;
- EV demand: EUR 10.4bn;
- batteries: EUR 1.4bn;
- minerals manufacturing: EUR 0.5bn;
- charging, buses and trucks: EUR 3.4bn;
- industry efficiency: EUR 2.5bn.

CEEPR's European figures, which are TAM-based, should compare against blocks A-E. Its EU totals include Länder shares, so expect CEEPR to sit above our 70% federal estimates.

## Gaps and caveats

1. **TAM coverage.** The pull includes only Germany entries with an aid element of at least EUR 10m (plus nominal ≥ EUR 10m for loans) from 2018. Smaller awards are missing (e.g. many EEW, research and charging grants). The TAM CSV export needs an emailed form above ~1,000 rows, so pulls were split into half-year windows.
2. **Federal vs Land split.** BMWK reports IPCEI awards in TAM as combined Bund+Land amounts. A 70:30 split is applied (verify per project; Varta and ACC may differ). The tkH2Steel (1.3/0.7) and SALCOS (0.7 federal; NI adds 0.3) splits are as reported. SHS 70% and Northvolt EUR 564m federal are marked verify.
3. **KTF outturns.** Title-level Ist exists in machine-readable form only for 2025 (HR2025.xlsx includes Kap. 6092). Earlier years come from the Epl 60 PDF Ist columns, the Finanzhilfen tables and FÖS. Several cells are estimates (Abrufquote × Soll) or layout-parsed, all marked verify.
   Missing years:
   - building programmes 2020 (CO2-Gebäudesanierung/MAP/APEE run-off);
   - BEW 2024;
   - NIP-KTF 2024;
   - PtL 2022-23;
   - green-H2 research 2024;
   - e-mobility R&D 2020, 2023, 2024.
4. **Double-counting choices.**
   - Charging, buses, trucks and EEW are counted as programme outturns. Their TAM award rows (Deutschlandnetz HPC EUR 1.90bn, Autobahn HPC EUR 347m, bus schemes EUR 1.2bn, EEW EUR 0.3bn) are not added as rows.
   - IPCEI and steel awards are counted at award. KTF titles 892 02, 892 03, 892 07 and 893 04, which fund them, are not added.
   - Lignite compensation is counted at contract face. KTF 697 01 cash for 2023-25 (732.7 / 363.5 / 832.6) is in the notes only, so hard-coal tender premiums after 2022 are not separately counted.
5. **Klimaschutzverträge.** Payments to date are not published. Round 2 (EUR 5bn, bids closed 2026-09-07) has no results yet.
6. **KfW programme volumes** (270 renewables, 268/IKK/IKU sustainable mobility) were not captured as rows. The Förderreport tables did not parse reliably, and the subsidy element is small (`deu_ratios.md`).
7. **Not found or not added:**
   - UFK raw-materials guarantees;
   - Hermes totals by energy subsector;
   - federal Meyer Burger aid (none found; the resilience-bonus proposal was not adopted);
   - EU Hydrogen Bank auction-as-a-service results for Germany;
   - CEF Energy grants to German projects.
   EU Innovation Fund coverage is partial (GeZero EUR 190.9m; Rheinkalk amount verify).
8. **Coal-region structural support** (Strukturstärkungsgesetz, EUR 40bn to 2038) is regional policy and is noted only. Core-budget Finanzhilfen 882 41 paid EUR m 5 / 42 / 152 / 359 / 399 in 2021-25; InvKG federal projects are also excluded. Sicherheitsbereitschaft (lignite standby) is levy-funded and excluded.
9. **Microelectronics** is out of scope, with totals only (block Z, 2 rows, not counted):
   - IPCEI ME EUR 726m and IPCEI ME/CT EUR 3.84bn (TAM, Bund+Land);
   - ESMC EUR 5bn, Infineon EUR 920m and GlobalFoundries EUR 391m, noted;
   - Intel Magdeburg (EUR 9.9bn), cancelled.
10. **Dates.** Programme rows are year-only. Northvolt bond (2024), Tesla withdrawal, TransnetBW (2023), 50Hertz price and the H2Global window date are approximate (verify).

## Sources

- EU State Aid Transparency Award Module, public search and CSV export: https://webgate.ec.europa.eu/competition/transparency/public?lang=en
- Bundeshaushalt data portal: Epl 60 Haushaltspläne 2020-2027 with the KTF Wirtschaftsplan Anlage and Ist columns; Haushaltsrechnung xlsx 2018-2025: https://www.bundeshaushalt.de (internalapi `dataportal`)
- FÖS (2024), "Planen ist Silber, Ausgeben ist Gold": KTF Soll-Ist analysis (BEG Ist 2021-23, Abrufquoten 2022-23): https://foes.de/publikationen/2024/FOES_2024_KTF_Soll-Ist_Analyse.pdf
- Umweltbonus payments 2021-23 (Bundesregierung answer via mobiflip): https://www.mobiflip.de/?p=495501
- BMWK on LEAG compensation approval (2025-11-18) and Rohstofffonds/Vulcan (2025-12-03); KfW Rohstofffonds and Arafura news (2026-04-01).
- Northvolt bond: Bundestag Drucksachen 21/4927 and 21/4366; Börsen-Zeitung "Bund sichert 153 Millionen Euro".
- H2Global: BMWK 2024-07-11; S&P Global; offshore-energy.biz.
- TenneT Germany: BMWK 2026-02-03 and 2026-07-03; Rijksoverheid 2026-02-03.
- Hermes: BMWK export credit guarantees annual report 2024; Bundestag hib 552/2024.
- Klimaschutzverträge round 2: IHK Bonn / Rödl (May 2026).
- Heidelberg Materials GeZero (2023-12-15); EIB Vulcan release (2025).
