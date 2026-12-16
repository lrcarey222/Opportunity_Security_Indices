# Net-zero-consistent US battery demand, 2030 and 2035 (2026-12-14)

Tags: **[S]** sourced, **[D]** derived, **[J]** judgement. Used as `--demand=net_zero` in `scripts/61` (`segments` in `battery_chain.yml`).

**No US-specific net-zero battery demand figure in GWh exists in 2024–2026 sources.**
- IEA GEVO 2026 models the Current Policies Scenario and STEPS by region. Its NZE scenario is global only.
- The figures below scale global NZE and cross-check against older US pathways (2020–22).

## Sources

| Source | Scenario | EV GWh 2030 / 2035 | Storage GWh 2030 / 2035 | Tag |
|---|---|---|---|---|
| IEA *Global EV Outlook 2026* (May 2026), ch. 5 and 9 | STEPS (regional); NZE global only | Global STEPS: about 3 / 5 TWh. Global NZE: about 9 TWh in 2035. The US was about 10% of global in 2025 (about 120 GWh). US STEPS cell output: <350 / >400 GWh. | no projection | [S] |
| IEA NZE scaled to the US (12–15% US share) | NZE | about 650–750 / 1,100–1,350 | – | [D] |
| IEA *Batteries and Secure Energy Transitions* (Apr 2024) | NZE | – | Global 1,200 GW by 2030. A US share of about 17% at 3.5 h gives about 160–190 GWh/yr in 2030. | [S] global, [D] US |
| Princeton *Net-Zero America*, Annex C (2021), E+ | E+ | 2030 sales shares: cars 62%, LD trucks 32%, MD/HD 32%. Packs: 60 / 90 / 250 / 1,200 kWh. About 630 GWh in 2030. | – | [S] shares, [D] GWh |
| UC Berkeley/GridLab/Energy Innovation *2035 Report 2.0* (2021) | 100% LDV ZEV sales from 2030 | >1,300 GWh/yr in 2035 (press summary) | – | [S] (secondary) |
| NREL *100% Clean Electricity by 2035* (2022) | 4 core scenarios | – | 120–350 GW of storage by 2035. Installs of 10–30 GW/yr, peaking at 20–70 GW/yr. At 4–5 h that is about 80–140 / 100–350 GWh. | [S] GW, [D] GWh |
| Wood Mackenzie/SEIA, Benchmark/SEIA (Mar 2026) | market | – | 2025 actual: 51–58 GWh | [S] reference |

**Licences.**
- IEA report figures are marked CC BY 4.0.
- IEA Data Explorer and WEO data are under separate terms; the WEO free dataset is CC BY-NC-SA.
- BNEF's net-zero scenario figures are paywalled and are not used.

## Model case `net_zero`

| | 2030 | 2035 | Range |
|---|---|---|---|
| EV, GWh/yr | 450 | 1,200 | 300–700 / 900–1,400 |
| Storage, GWh/yr | 160 | 230 | 120–200 / 150–350 |
| EV LFP share | 0.30 | 0.45 | 0.15–0.45 / 0.30–0.60 [J] |
| Storage LFP share | 0.95 | 0.95 | as central |

**How each figure is built:**
- **EV 2030 [D/J]:** a delayed-start net-zero path.
  - Light-duty: 15.5 M LDV sales × 40% EV share × 69 kWh (85% BEV at 78 kWh, 15% PHEV at 20 kWh).
  - Medium and heavy-duty: about 40 GWh.
  - The literal NZE value (about 700 GWh) would mean sixfold growth from 2025 in five years. It is the high end of the range.
- **EV 2035 [D]:**
  - Light-duty: 95% LDV EV share × 72 kWh.
  - Medium and heavy-duty: about 120 GWh.
  - The total sits between NZE scaling (1.1–1.35 TWh) and the *2035 Report* (>1.3 TWh).
  - Today's 90 kWh US BEV average would add about 15%.
- **Storage [D]:**
  - 2030: about 40 GW × 4 h.
  - 2035: about 50 GW × 4.5 h.
  - Both are within NREL's install rates. Data-centre storage is upside not in any net-zero study.
- **LFP share [J]:** no net-zero source gives a US chemistry split. LFP was more than 55% of global EV batteries in 2025. US EV LFP is small, but more than 50 GWh of US capacity switched to LFP in 2025–26.

## Caveats

- Global-to-US scaling, and US pathways built on an earlier policy starting point (2020–22).
- The model holds everything else at the central case: the supply pipeline, partner baselines, programme caps (10 LFP cell plants, 12 LFP cathode plants) and policy options. A net-zero world would also bring more private capacity and partner supply. The net-zero runs show the security gap against today's pipeline, not a forecast of what would be built.
