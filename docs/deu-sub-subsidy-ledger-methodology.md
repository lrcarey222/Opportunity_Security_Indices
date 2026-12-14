# Germany Länder subsidy ledger: methodology (draft, 2026-12-07) — PARTIAL

Länder and municipal support for energy and critical-minerals industrial policy at subsidy value, added to the federal
ledger as a "Germany incl. subnational (partial)" bar (`scripts/53`, `partial_sub`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py deu_sub`), `config/deu_sub_subsidies/ratios.csv` and `overrides.csv`,
and `scripts/52_build_country_subsidies.R --country deu_sub`.

**Why partial.** The EU State Aid Transparency Award Module pull reaches only awards of EUR 10m or more, so most smaller
Länder grant programmes are missing (Berlin, Hesse and municipal schemes; Saxony storage before 2022; Bavarian heat pumps
in 2018; Baden-Württemberg EV and charging; progres.nrw outside 2023), as is most Länder R&D beyond the Münster battery
research factory.

## Federal / Länder splits

- **IPCEI**: the federal ledger holds an estimated federal 70% of each award (the combined TAM amount is in its notes),
  so the Länder 30% here is counted: EUR 1.66bn (batteries 0.34bn, hydrogen 1.32bn). AquaDuctus (offshore pipeline, no
  Land co-funding) is recorded only; if fully federal, the federal ledger understates it by about EUR 295m. Lower
  Saxony's own figure for its hydrogen projects (about EUR 700m) is above the 30% shares here (EUR 464m).
- **Northvolt Heide**: the KfW convertible bond (EUR 600m) was counter-guaranteed half by the Bund and half by
  Schleswig-Holstein. The federal ledger now carries the Bund half (ratio 0.375 on the bond, about 75% realised loss on
  half) and this ledger Schleswig-Holstein's called EUR 300m counter-guarantee at 0.75. The Land's TCTF grant share (EUR
  137m) was unpaid: cancelled.
- **GRW regional aid** is split 50:50; the Land halves (Tesla, CATL, Siemens Gamesa) are here, the federal halves are in
  neither ledger (a federal-ledger gap).
- EU-funded Länder spending (JTF, ERDF) is recorded as announced (it is in the EU bar); federal coal-region structural
  money is excluded.

## Sources

`data/reference/deu_sub_subsidies/awards_source.csv`: 137 researched rows (TAM award data, Länder budgets and audit-court
reports, Landesförderbank reports, ministry releases); research notes in `research_summary.md` and `ratios_evidence.md`.

| Block (EUR m, 2018-2025, face) | Coverage |
|---|---|
| Steel Land shares (1,780) | NRW 700 (thyssenkrupp), Saarland 780 (SHS), Lower Saxony 300 (Salzgitter) |
| IPCEI Land shares (1,661) | Batteries 341, hydrogen 1,320 |
| Länder programmes | Hydrogen (Bavarian electrolyser grants), EV charging (progres.nrw 169), storage (Bavaria PV-Speicher about 100, Baden-Württemberg, Saxony), municipal PV, Länder manufacturing and minerals, NRW battery research factory (about 320) |
| Fossil | NRW share of hard-coal subsidies (842, 2018-23; later years budget figures), a Bavarian gas-plant guarantee (7%) |
| Ratios | Landesförderbank loans 5%, Land guarantees 7%, called guarantees at realised loss; Land and municipal utility equity (EnBW 2025, Berlin grid and heat, Hamburg heat: EUR 7.25bn) on market terms (0) |
| Not counted | Cancelled (Northvolt grant share, SVOLT, ArcelorMittal Bremen) EUR 711m; announced EUR 1,481m (incl. EU-funded rows, PCK Schwedt envelope); conditional Cuxhaven berths |

## Results (2021-2025, share of GDP)

Germany incl. subnational (partial): **0.690% of GDP, 0.657% net** (federal only 0.669% / 0.638%); midstream 0.018% net
(federal 0.012%).
