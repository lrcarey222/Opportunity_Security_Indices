# Germany: Laender and municipal subsidy ledger, summary (built 2026-12-07)

## Scope

This ledger is the Land and municipal companion to the federal ledger (`osi-worktrees/ausub/data/reference/deu_subsidies/awards_source.csv`, 251 rows). It repeats no federal row.

- **Co-funded deals.** Only the Land share is recorded (IPCEI, steel, GRW, Northvolt).
- **EU money spent by the Laender** (ERDF and JTF) is recorded as `announced` with a note and is not counted.
- **Strukturstaerkungsgesetz / InvKG money** paid through the Laender is excluded and does not appear as rows. Examples are Cottbusverkehr (EUR 35.9m), Elektroenergieversorgung Cottbus (EUR 24.7m) and Stadtwerke Senftenberg (EUR 37.3m, 2026), all granted by ILB under the Brandenburg InvKG guideline.

Valuation follows MIT CEEPR RC-2026-10: grants at full value when awarded; loans and guarantees at their below-market element (`deu_sub_ratios.md`); announcements, ceilings and cancelled projects not counted. Period: calendar years 2018-2025. 2026 items are tagged `2026 item` in `notes` and reported separately.

## Files

All files are in `scratchpad/deu_sub/`.

- `deu_sub_awards.csv`: **137 rows**, UTF-8 with BOM, the 17 requested columns, amounts in full EUR. Every `notes` field starts with a block tag and names the Land (`Land: X`).
- `deu_sub_ratios.md`: Landesfoerderbank loan and guarantee terms, Northvolt Heide losses, proposed ratios.
- `deu_sub_summary.md`: this file.
- `tools/`, re-runnable with `python -I tools/build.py <federal csv> .`:
  - `build.py`: derives the IPCEI Land-share rows from the federal file.
  - `rows_manual.py`: steel and gigafactory rows.
  - `rows_tam.py`: TAM-derived Land rows.
  - `rows_prog.py`: programmes, equity and fossil rows.
  - `totals.py`: totals and the TAM loan and guarantee ratio table.
  - `tam_all.py` and `tam_land.py`: merge the existing TAM pulls and filter them to Land authorities.
- `dl/`: merged TAM extract (`tam_all.csv`, 3,460 unique awards), the Land-authority listing, and the NRW Kap. 14 750 budget PDF.

**Row counts**

| Breakdown | Counts |
|---|---|
| By period | 2018-25: 130; 2026: 7 (5 binding, 2 announced) |
| By status | binding 89, awarded 19, announced 21, cancelled 7, conditional 1 |
| By instrument | grant 126, equity 6, guarantee 5 |

## Totals by block (face value, EUR m; counted rows = `awarded` / `binding`)

| Block | Rows 2018-25 | Face 2018-25 | Indicative subsidy 2018-25 | 2026 face |
|---|---|---|---|---|
| A IPCEI Batteries, Land 30% share | 11 | 340.8 | 340.8 | - |
| B IPCEI Hydrogen (Hy2Tech/Use/Move/Infra), Land 30% share | 39 | 1,320.2 | 1,320.2 | - |
| C Steel, Land shares (NRW tkH2Steel 700, Saarland Power4Steel 780, NI SALCOS 300) | 5 | 1,779.9 | 1,779.9 | - |
| D Battery gigafactories (Tesla GRW Land half 35.9; CATL GRW Land half 3.75) | 2 | 39.6 | 39.6 | - |
| E Land manufacturing (Siemens Gamesa, Stiebel Eltron x2, MOLL) | 4 | 35.4 | 35.4 | - |
| E Land minerals (phosphorus recovery Hessen; NRW recycling guarantee) | 2 | 65.6 | 28.4 | 12.4 (guarantee) |
| F Land hydrogen (Bavarian electrolysers 55 + 65, H2 stations 12.5, Hamm, ENERTRAG, RWE Lingen) | 6 | 168.8 | 168.8 | 30.2 (BW ELY) |
| F Land deployment (Hamburg shore power, progres.nrw heat, GRW heat MV, HHLA) | 11 | 147.4 | 147.4 | - |
| F Industry efficiency (Stahlwerk Bous) | 0 | - | - | 14.8 |
| G Demand: EV charging (progres.nrw Emissionsarme Mobilitaet 2021, 2023) | 2 | 168.8 | 168.8 | - |
| G Demand: storage (Bavaria PV-Speicher ~100; BW 8.4 + 7.6; Saxony 3.8) | 4 | 119.8 | 119.8 | - |
| G Demand: municipal PV + storage (progres.nrw 2023) | 1 | 38.0 | 38.0 | - |
| H Land R&D (NRW FFB Muenster 320; TubeSolar; MAN; Focused Energy) | 4 | 359.0 | 359.0 | - |
| **Subtotal clean energy and minerals (A-H)** | **91** | **4,583.3** | **4,546.1** | **57.4** |
| J Land and municipal equity (EnBW 2025: BW 1,500 + OEW 1,500; Berlin grid 2,140 and heat 1,400; Hamburg heat ~712) | 5 | 7,251.6 | 0 | - |
| K Coal (NRW hard-coal Land share 2018-23) | 6 | 841.7 | 841.7 | - |
| K Fossil (LfA guarantee, Kraftwerk Obernburg gas CHP) | 1 | 15.2 | 1.1 | - |

Counted A-H face by year (EUR m): 2018 8.4; 2019 423.8; 2020 214.2; 2021 324.2; 2022 11.8; 2023 2,170.4; 2024 1,202.0; 2025 228.5. Programme rows are dated at launch, so the years are lumpy: the Bavarian PV-Speicher programme sits in 2019 and NRW's FFB in 2019.

Excluded by status (face): cancelled EUR 710.6m, announced EUR 1,480.9m, conditional EUR 100m.

- **Cancelled:** IPCEI Land shares for Northvolt Germany and Cellforce; Northvolt TCTF Land share 137; Tesla IPCEI Land share 120; ArcelorMittal Bremen 251 and Eisenhuettenstadt 139; SVOLT (no amount).
- **Announced:**
  - SH Northvolt counter-guarantee 300 and the 202 extra guarantee;
  - AquaDuctus offshore 30% (295);
  - Hamburg shore-power re-notifications;
  - JTF/ERDF rows (LEAG Brandenburg 66, LEAG Boxberg 48.5, cylib 26.1, Greenlyte 17.9, Lusatian heat 2026);
  - progres.nrw 2023 requested 100;
  - NRW e-mobility residual 81;
  - Bavarian 10,000-Haeuser 2018 ceiling 80;
  - PCK Schwedt Land share ~190;
  - PowerCo placeholder 0.
- **Conditional:** Cuxhaven berths 5-7, Land 100.

## Totals by Land (counted, 2018-25, face EUR m)

| Land | Rows | Clean energy and minerals (A-H) | Equity (J) | Fossil (K) |
|---|---|---|---|---|
| Nordrhein-Westfalen | 21 | 1,435.1 | - | 841.7 |
| Saarland | 5 | 823.8 | - | - |
| Niedersachsen | 16 | 795.5 | - | - |
| Bayern | 13 | 373.1 | - | 15.2 |
| Baden-Wuerttemberg | 12 | 207.5 | 3,000.0 (incl. OEW municipal 1,500) | - |
| Hamburg | 10 | 187.4 | 711.5 | - |
| Sachsen-Anhalt / Sachsen / Brandenburg (ONTRAS pipelines, split unknown) | 6 | 180.8 | - | - |
| Rheinland-Pfalz | 3 | 172.8 | - | - |
| Brandenburg | 5 | 160.7 | - | - |
| Mecklenburg-Vorpommern | 3 | 117.6 | - | - |
| Sachsen | 3 | 67.7 | - | - |
| Hessen | 2 | 39.0 | - | - |
| Sachsen-Anhalt | 1 | 18.3 | - | - |
| Thueringen | 1 | 3.8 | - | - |
| Berlin | 2 | - | 3,540.0 | - |
| Schleswig-Holstein, Bremen | 0 counted | (Northvolt and ArcelorMittal Bremen cancelled; SH guarantee loss ~EUR 233m held as announced) | - | - |

## IPCEI: the federal/Laender split and what the federal ledger holds

- **What the federal ledger holds.** BMWK reports each IPCEI award to TAM as one Bund+Land combined aid element. The federal ledger (blocks A and B) records **only an estimated federal 70%** in `max_amount` and puts the combined TAM amount in `notes`.
- **What this ledger records.** Following the instruction, each Land row is the residual (TAM combined − federal 70%), with status equal to the federal row's. These rows are counted.
- **Counted IPCEI awards:** combined TAM EUR 5,536.5m = federal EUR 3,875.5m (federal ledger) + Laender **EUR 1,660.9m** (this ledger).
  - Batteries: 340.8, spread over Bayern, Baden-Wuerttemberg, Rheinland-Pfalz, Brandenburg and Sachsen.
  - Hydrogen: 1,320.2.
- **Not counted:** cancelled Land shares for Cellforce and Northvolt Germany. AquaDuctus offshore (TM-12443972, EUR 982m combined) is recorded as `announced`, because a pipeline in the EEZ has no Land co-funder. If it is fully federal, the federal ledger understates it by EUR 295m. The onshore AquaDuctus section (TM-12443973) is attributed to Niedersachsen: the Land announced EUR 60m against ~EUR 140m federal, which matches 30%.
- **Checks on the 70:30 rule.**
  - Steel uses reported splits, not 70:30: SALCOS NI 300/1,000; tkH2Steel NRW 700/2,000.
  - Niedersachsen says it puts ~EUR 700m into 12 hydrogen projects (EUR 2.47bn total). This ledger's NI IPCEI-H2 Land share is EUR 464m, so either some NI projects are attributed to other Laender (Gasunie, Nowega, OGE headquarters) or the NI share is above 30% (verify).
  - Per-project shares were not published. All IPCEI Land rows carry "verify".

## Gaps

1. **TAM threshold.** Only awards with an aid element of at least EUR 10m were pulled. Smaller Land grants are missing, which covers most Land R&D, storage, charging and heat-pump awards. Programme rows fill some of this.
2. **Land demand-side programmes without outturn data:**
   - Bavarian 10,000-Haeuser heat-pump and heating components (2018 share);
   - Saxony storage 2018-2021;
   - Berlin (SolarPLUS, WELMO);
   - BW EV/charging (BW-e-Gutschein, Charge@BW);
   - Bavarian charging programme;
   - Hessen, Lower Saxony and Thuringia storage/PV programmes;
   - municipal programmes (Munich, Stuttgart, Hannover and others);
   - NRW progres.nrw Klimaschutztechnik in years other than 2023.
   Haushaltsrechnungen by title would close most of these; they were not parsed.
3. **Land R&D.** Only the NRW FFB buildings and three TAM awards are in. Missing: BW battery and fuel-cell research (ZSW, KIT funding lines), the Bavarian Energy Research Programme totals, NRW and Lower Saxony hydrogen research, Saxony and Thuringia battery centres.
4. **Gigafactories.**
   - CATL: the EUR 7.5m figure (GRW, date) is press-only.
   - PowerCo: no Land aid found.
   - SVOLT: the Land/SHS building cost is not published.
   - ACC: the IPCEI Land share is kept `binding` (project paused, no formal cancellation found).
   - Tesla: the GRW 2025 award is counted (Land half).
5. **GRW.** The federal half of GRW awards (Tesla, Stiebel Eltron, Siemens Gamesa, CATL, Luebesse) is in neither ledger. The Siemens Gamesa funding source (GRW vs Land) is assumed.
6. **Fossil.**
   - Saarland's hard-coal share (ended earlier) is not added.
   - Land support to lignite companies: none found beyond JTF (not counted).
   - Land guarantees for municipal utilities in the 2022 gas crisis were not searched.
   - The PCK Schwedt Land share is an envelope only.
7. **Equity.** Other Land and municipal utility deals are not covered (Thuega, Stadtwerke capital injections, the 2018 Hamburg gas grid buy-back of EUR 275m, which falls in 2017).
8. **Dates.** Programme rows are dated at launch or by year only. Hamburg Waerme closing, Berlin grid closing and the FFB commitment date are approximate.
9. **URLs.** A few source URLs are search results whose figures were not re-read (marked in `notes`: the Bavarian PV-Speicher EUR 100m total, the H2 stations call, the NRW e-mobility 2023 and cumulative figures).

## Sources

- EU State Aid Transparency Award Module (TAM), Germany exports pulled 2026-11-30: https://webgate.ec.europa.eu/competition/transparency/public?lang=en
- Federal ledger: `osi-worktrees/ausub/data/reference/deu_subsidies/` (awards_source.csv, research_summary.md, ratios_evidence.md).
- Landesrechnungshof Baden-Wuerttemberg, Denkschrift 2024 Beitrag 11 (netzdienliche PV-Batteriespeicher).
- NRW Haushaltsplan 2020, Kap. 14 750 (Ist 2018 and Land shares 2019-2023 of hard-coal aid): https://www.haushalt.fm.nrw.de/daten/hh2020.ges/daten/pdf/2020/hh14/kap750.pdf
- Land NRW press: progres.nrw Klimaschutztechnik 2023 (22 Nov 2023); Emissionsarme Mobilitaet 2021.
- Schleswig-Holstein: Vereinbarung Northvolt (Feb 2024); press on the counter-guarantee and losses (Boersen-Zeitung, t-online, zdfheute, onvista/dpa May 2026).
- Bavaria: BayFELI awards (solarserver 2024-07-24; Verkehrsrundschau 2025-04-28); the 10,000-Haeuser closing release (pv-magazine, Sept 2026).
- BW ELY programme release (21 Feb 2025); EnBW capital increase releases (26 Jun and 15 Jul 2025).
- Berlin Senate releases (Stromnetz 2021; BEW 3 May 2024); zfk on the Hamburg Waerme buy-back.
- Fraunhofer FFB public-subsidies page; RWE Lingen release (3 May 2022); Stiebel Eltron grant release (8 Jan 2025); Landtag Niedersachsen minutes UAHuSch 10 Feb 2026 (Cuxhaven).
- electrive (SVOLT cancellation); Auto Bild (CATL); Berliner Zeitung (Tesla IPCEI Land share); Brandenburg Staatskanzlei PCK Task Force releases.
