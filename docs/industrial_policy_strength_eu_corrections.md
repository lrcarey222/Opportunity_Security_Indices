# Industrial Policy Strength: corrections to the EU-level records (methodology 0.9.0, 2026-12-23; draft for NEIS review)

The EU Institutional Atlas checked the 103 technology and stage tags of the EU-level records and flagged 18
(`institutional_atlas/eu/IPS_CORRECTIONS_RECOMMENDED.md`). This note covers the clear errors only. Each was read again at
its source and is **already applied** in `data/reference/industrial_policy/{deu,fra,ita}/`; the checks are in each
`fact_checks.csv`. An AI agent did the checking, not a researcher. The method is unchanged.

## Applied

| # | Record | Change | Source |
|---|---|---|---|
| E1 ★ | EU-ADCVD-SOLAR-GLASS | Repealed from 22 October 2026. Kept as a record with no mappings, as for KOR-RPS | Implementing Regulations (EU) 2026/2314 and 2026/2310 |
| E2 ★ | EU-EIB-CLEAN-ENERGY (Germany only) | Solar Refining removed: the Wacker loan is for semiconductor-grade polysilicon | EIB project 20230306 |
| E3 | EU-HYBRID-SAFEGUARD | An import quota for 200 days from 1 December 2026, not a duty. It stays a trade remedy, the type that includes safeguards | Implementing Regulation (EU) 2026/2614 |
| E4 | EU-ADCVD-SEAMLESS-PIPES | Covers China and Russia. Ukraine removed | Implementing Regulations (EU) 2023/1450, 2024/1475 and 2024/3193 |
| E5 | EU-ADCVD-GOES | Provisional safeguard for 155 days from 25 September 2026 added; the anti-dumping duty is not collected in that time | Implementing Regulation (EU) 2026/2133 |

Two further AI agents read the sources again to look for errors. They confirmed the five changes and led to two wording
fixes in the analyst notes: which developing countries the hybrid quota exempts, and when the duty on Ukraine ended (3
October 2023). They did not query the TARIC database.

## Effect on scores

Strength and support intensity, 0 to 100. All other cells of the three sets are unchanged, and no cell changes class.
Mean strength of all cells: Germany 15.8 -> 15.6, France 18.6 -> 18.4, Italy 13.4 -> 13.2.

| Country | Cell | Strength | Intensity | Item |
|---|---|---|---|---|
| Germany | Solar Components | 13.2 -> 5.9 | 68.4 -> 59.3 | E1 |
| Germany | Solar Refining | 30.2 -> 19.5 | 34.1 -> 22.5 | E2 |
| France | Solar Components | 55.0 -> 42.1 | 82.8 -> 77.8 | E1 |
| Italy | Solar Components | 58.8 -> 45.8 | 72.1 -> 64.0 | E1 |

## Checked and left as it is

- **EU-ETS, Gas Recovery** (flagged as unsupported). The need profile for this stage is flare-gas recovery and methane
  capture. Annex I of Directive 2003/87/EC names flares among the units counted for the capacity threshold, so the carbon
  price can reach flared gas. The tag stays indirect with low confidence.

## Open for NEIS

- **Cell and module plants.** The IPS records use Assembly, the Atlas uses Components. This explains most of the "too broad"
  verdicts and would affect every country set.
- **EU-ADCVD-SILICON, Solar Refining.** The regulation names aluminium and semiconductors, not solar. In Germany it is now
  the only record on this cell.
- **EU-ADCVD-EMD, EU-HYDROGEN-BANK, EU-INNOVATION-FUND (Batteries Extraction).** Tags that look misplaced; see the
  Atlas note.
- **EU-ADCVD-GOES.** The safeguard also covers steel laminations and cores, alone or inside transformers. These Electric Grid
  cells are not mapped. The anti-dumping duty is due to end on 18 January 2027 unless a review opens: recheck its status then.
- **Country briefs.** The published briefs for Germany and France name the solar glass duty. They need a rebuild with
  `scripts/92_export_country_briefs.R` and are not changed here.
