# Chinese ownership of "trusted" lithium chemical supply (2030, 2035)

Research note for the US battery-chain portfolio pilot. Written 2026-12-11. It does not edit any model code or config.

**Files**

| File | Contents |
|---|---|
| `lithium_ownership_projects.csv` | 39 projects outside China: owners, Chinese equity, operator, classification, nameplate and risk-weighted kt LCE for 2030 and 2035, Chinese offtake notes, tags, sources |
| `lithium_ownership_country.csv` | Country roll-up: trusted, flagged and Chinese-controlled capacity, look-through Chinese equity share, trusted hydroxide, and the IEA comparison |
| `lithium_ownership_offtake_sizing.csv` | How much trusted lithium is left for the US, with every input tagged |
| `lithium_ownership_partner_imports.csv` | UN Comtrade 2023-25 imports of lithium carbonate (HS 283691) and hydroxide (282520) for KOR, JPN, USA, DEU, BEL, POL, FIN, CAN and HUN, by partner, in kt LCE |
| `_work/` | Scripts (`build_projects.py`, `sizing.py`, `comtrade_li.R`, `summ.py`) and raw pulls |

**Tags.** [S] = sourced and checked in this pass (URL in the CSV; "snippet" means the number comes from a search-result summary, not the primary document). [S-prior] = a well-known company disclosure that was **not** re-checked in this pass; check it before relying on it. [D] = derived. [J] = judgement.

**Units.** kt LCE per year. Conversion factors [D]: LiOH·H2O × 0.88 (the factor the model config uses), LiCl × 0.872, Li2SO4 × 0.672, Li metal × 5.323.

## 1. Classification rule

- **Chinese-controlled** (not trusted in a cutoff): Chinese look-through equity is above 50%, **or** a Chinese company is the operator or joint operator.
- **Trusted, flagged**: a minority Chinese look-through stake of 50% or less, with a non-Chinese operator.
- **Trusted**: no Chinese equity.
- **Offtake is recorded separately.** Classification follows control. Output contractually committed to Chinese buyers is a second, independent haircut (section 4).

Each plant's status sets a risk weight [J]: operating 1.0, ramping 0.9, under construction 0.75, FID 0.5, announced or stalled 0.2, idled 0. This matches the model's existing rule of counting 75% of plants under construction. Where an expansion sits on top of an operating plant, the expected increment is folded into the kt figure; for example, SQM 2035 = 210 + 0.5 × 30.

**Double counting.** Conversion-only plants that process lithium already counted upstream have `counts_in_totals = N`:
- Toyota Tsusho Naraha (converts Olaroz carbonate);
- POSCO Yulchon (converts POSCO's Argentine phase-2 carbonate);
- Zimbabwe lithium sulphate plants (an intermediate shipped to China, not a battery chemical).

## 2. The ownership facts that matter (changes since the model's framing)

| Item | Finding | Tag |
|---|---|---|
| **Eramet Centenario** | Tsingshan **exited**. Eramet bought back Tsingshan's 49.9% for $699m on 24 Oct 2024 and now owns 100%. Phase 1 is 24 kt LCE. **Trusted.** | [S] eramet.com |
| **Cauchari-Olaroz** (Minera Exar) | Ganfeng 46.7%, Lithium Argentina 44.8%, JEMSE 8.5%. Jointly operated with Ganfeng. 40 ktpa; 2026 guidance 35-40 kt; stage 2 adds 45 kt (first 10 kt in 2028). Offtake: Lithium Argentina is entitled to 49%, of which Ganfeng takes 80% of the first 12,250 tpa, Bangchak up to 6 ktpa, and about 3.8 ktpa is uncommitted. So **about 75% of output goes to Ganfeng.** **Chinese-controlled** (joint operator). | [S] LAR Q3-2026 MD&A, SEC 6-K |
| **PPG JV** | Ganfeng 67% / Lithium Argentina 33%, closed 12 Oct 2026. Up to 50% of Lithium Argentina's initial offtake (capped at 6 ktpa) goes to Ganfeng. Production comes after 2030. **Chinese-controlled.** | [S] same filing |
| **Ganfeng Mariana** | 100% Ganfeng. 20 kt **lithium chloride**, started Feb 2025. The product is an intermediate converted in China, not a battery chemical. | [S] snippets (mining.com, S&P) |
| **Zijin 3Q** | 100% Zijin. 20 kt **industrial-grade** carbonate started Sep 2025; expansion to 40-60 kt. **Chinese-controlled.** | [S] Argus snippet |
| **SQM / NovaAndino** | Tianqi holds about 22% of SQM (Class A). Tianqi announced a sell-down in Feb 2026: up to 1.25% approved, a full-exit authorisation filed and then withdrawn. The Codelco JV (NovaAndino) gives Codelco 50%+1 from 2031, which halves Tianqi's look-through to about 11% by 2035. About 50 kt of NovaAndino's 2025 product was made **in China** from Atacama lithium. **Trusted, flagged.** | [S] mining.com, La Tercera snippets |
| **Tsingshan / BYD in Chile** | Both dropped their CORFO preferential-price lithium projects (LFP/cathode) in 2025; BYD's status was revoked in Jan 2026. Chinese "value-added" offtake from SQM is therefore no longer a claim on Chilean supply. | [S] mining.com, DF snippets |
| **Albemarle Kemerton** (85% Albemarle) | Train 2 went into care and maintenance in 2024; Train 1 was **idled 11 Feb 2026**. Albemarle has since said it **will not restart**. 0 kt in 2030; 0.2 restart option for 2035. | [S] PRN/mining-technology snippets |
| **Tianqi Kwinana** (TLEA: Tianqi 51%, IGO 49%) | Train 1 is 24 kt LiOH, running at about 20% of nameplate in 2025. Train 2 is halted. **Chinese-controlled.** | [S] S&P snippet |
| **Covalent Kwinana** (Wesfarmers 50 / SQM 50) | 50 kt LiOH. First product Jul 2025; the ramp-up stays below design through FY2027. **Trusted, flagged** (Tianqi look-through about 11%). | [S] S&P snippet |
| **POSCO Argentina** | Güemes hydroxide plant, 25 kt LiOH (Oct 2024). Phase-2 upstream, 23 kt carbonate (Oct 2026), converted to 25 kt LiOH at Yulchon, Korea, from 2027. **Trusted.** | [S] BNamericas, Korea Times |
| **Rio Tinto** (ex-Arcadium) | Fenix plus 1B (about 30 kt), Sal de Vida 15 kt (commissioning 2026), Rincon (3 kt starter; 60 kt total), Olaroz 42.5 kt (66.5%; Toyota Tsusho 25%), Nemaska Bécancour 28 ktpa LCE (2028, construction slowed). 2026 guidance 61-64 kt LCE. **Trusted.** | [S] Rio Tinto 6-K / snippets; Olaroz shares [S-prior] |
| **Korea** | POSCO Pilbara Lithium Solution: 43 kt LiOH (POSCO 82%, Pilbara 18%). EcoPro Innovation: 13 kt. Korea became a **net exporter** of LiOH in 2026 because NMC demand is weak, and part of the surplus goes to China. | [S] snippets |
| **EU** | AMG Bitterfeld 20 kt LiOH (operating since 2024; [S] cm_fdi_projects). Keliber 15 kt (Sibanye 79.8%; hot commissioning Q4 2026, steady state 2028). Vulcan 24 kt (GCIM). No Chinese-controlled EU refinery was identified. | [S] |
| **Morocco** | LGES-Yahua hydroxide JV, announced 2023 ($612m; cm_fdi_projects). Yahua holds about 49% [S-prior]. **Trusted, flagged.** Weighted at 0.2. | [S]/[J] |
| **Bolivia** | YLB contracts with CBC (a CATL consortium) and Uranium One (Rosatom), 49 kt intended. **Not trusted.** | [S] GCIM, [J] weight |

`cm_fdi_projects.csv` is a battery, EV, solar and wind FDI file. It has almost no lithium refining entries (only AMG Germany and the LGES-Yahua Morocco project). The GCIM facility sheet has capacity but **no owner column**. Ownership therefore comes from filings and press.

## 3. Results: Chinese-controlled share of non-China lithium chemical capacity

Risk-weighted kt LCE per year [D] (`lithium_ownership_country.csv`):

| Country | 2030 weighted | Chinese-controlled | **Share** | Look-through CN equity | 2035 weighted | **Share** |
|---|---|---|---|---|---|---|
| Chile | 330 | 0 | **0%** | 16% (Tianqi in SQM) | 378 | **0%** (equity 8%) |
| Argentina | 292 | 93 | **32%** | 24% | 358 | **37%** |
| Australia | 59 | 19 | **32%** | 24% | 74 | **29%** |
| USA | 77 | 0 | 0% | 0% | 98 | 0% |
| South Korea | 49 | 0 | 0% | 0% | 55 | 0% |
| Germany, Finland, France, other EU/UK | 64 | 0 | 0% | 0% | 92 | 0% |
| Canada | 14 | 0 | 0% | 0% | 28 | 0% |
| Bolivia | 10 | 10 | 100% | 70% | 25 | 100% |
| Morocco | 9 | 0 (flagged) | 0% | 49% | 9 | 0% |
| **All non-China** | **904** | **122** | **13.5%** | 16% | **1,116** | **15.9%** |
| Non-China, excluding USA | 827 | 122 | **14.8%** | 18% | 1,017 | **17.4%** |

**Cross-check against the IEA** (Critical Minerals Dataset 2026, sheet 2, base-case refining supply in kt Li × 5.323) [S]/[D]:

| | IEA 2030 | This table 2030 | IEA 2035 | This table 2035 |
|---|---|---|---|---|
| Chile | 301 | 330 | 311 | 378 |
| Argentina | 274 | 292 | 288 | 358 |
| Australia | 87 | 59 | 138 | 74 |
| USA | 102 | 77 | 105 | 98 |
| All non-China | 932 | 904 | 1,027 | 1,116 |

The table's figures are capacity and the IEA's are production. The totals reconcile within about 5% in 2030. Australia is lower here because the Kemerton idling (2026) came after the IEA's cut-off.

**Reading.**
- Chinese control is **concentrated in Argentina**: Ganfeng's Cauchari-Olaroz, Mariana and PPG, Zijin's 3Q, and Tibet Summit.
- **Australian hydroxide** is also affected: Tianqi Kwinana is Chinese-controlled, and Albemarle's Kemerton exit leaves only Covalent as a trusted Australian refinery.
- **Chile has no Chinese-controlled refining.** It is exposed only through Tianqi's minority stake in SQM and through SQM's sales and tolling in China.

**Cauchari-Olaroz is the swing case** (40-62 kt). If it were classed as trusted (Ganfeng is below 50% equity), Argentina's 2030 Chinese-controlled share would fall from 32% to about 15%. It is classed as Chinese-controlled because Ganfeng is joint operator and buys about 75% of the output.

Hydroxide is the tighter product. **Trusted** non-China, non-US hydroxide capacity is only about **230 kt LCE in 2030** [D], against about 470 kt of trusted carbonate. NMC cathode needs hydroxide, so non-China hydroxide conversion, not brine, is the binding stage.

## 4. Trusted lithium available to the US beyond its 2024 imports

Method (`lithium_ownership_offtake_sizing.csv`):

> available = 0.85 [J] × (trusted + flagged capacity, non-China ex-USA) − partner needs [J] − US 2024 imports (16 kt) [S] − China-bound contracts (contracts-hold case only)

**Partner needs** [J] are each partner's **total** lithium-chemical need, not only its non-China share, because the partners lose Chinese supply in the same cutoff. The anchors are Comtrade imports [S] (`lithium_ownership_partner_imports.csv`):

| Partner | Imports, 2023 / 2024 / 2025 (kt LCE) | China share | Other evidence | Need used, 2030 / 2035 [J] |
|---|---|---|---|---|
| Korea | 156 / 116 / 80 | 55% / 64% / 41% | 2024 hydroxide from China 83.9 kt (matches Argus); domestic output about 40-60 kt on top of imports | 150 / 170 |
| Japan | 50 / 45 / 35 | 60% / 68% / 33% | | 60 / 70 |
| EU + UK | about 5 (DEU, BEL, POL, FIN, HUN combined) | | Cathode build-out is slow | 60 / 100 |
| Canada | | | | 15 / 25 |
| Other trusted (India, Taiwan, non-Chinese SE Asia) | | | | 40 / 60 |

The partner totals used are 325 kt in 2030 and 425 kt in 2035.

**China-bound contracts** [J]: 35% of trusted Chile, Argentina and Australia output is assumed to be sold under contracts to Chinese converters and cathode makers (SQM, Albemarle and Rio Tinto all sell heavily into China). No primary source gives a China sales share for 2025. **This is the weakest input.**

| | 2030 | 2035 |
|---|---|---|
| Trusted supply, excluding US (at 85% utilisation) [D] | 599 | 714 |
| − Partner needs [J] | 325 | 425 |
| − US 2024 imports (already in the baseline) [S] | 16 | 16 |
| **Available to the US, redirect case** (producers reallocate China-bound tonnes to the US at a premium) [D] | **258** | **273** |
| − China-bound contracts [D] | 169 | 195 |
| **Available to the US, contracts-hold case** [D] | **89** | **78** |

**Implication for `LI_ALLY_OFFTAKE`.** The current cap of 60 kt LCE is **defensible as a central value for 2030** [J]: it sits below the contracts-hold estimate of about 80-90 kt, which leaves margin for the partner scramble. Two qualifications:

1. **Product mix.** About 80% of the trusted surplus is Chilean and Argentine **carbonate**. Within the 60 kt, no more than about 20 kt [J] should be treated as hydroxide-ready unless US conversion capacity is added (Tesla Robstown, Bessemer City and Albemarle-type converters).
2. **Price.** A +$1,000/t premium is plausible for the first tranches, which come from uncommitted spot and contract tonnes. Pulling tonnes away from Chinese and partner contracts in a cutoff would cost more.

## 5. Recommended model parameters

| Parameter | Value | Tag |
|---|---|---|
| `LI_ALLY_OFFTAKE.cap` | 60 kt LCE (2030); 75 kt (2035). Stress case 30 kt (partners also lose China, contracts hold, hydroxide-constrained); upside 120 kt (redirect case, capped by trusted hydroxide and carbonate logistics) | [D]/[J] |
| Offtake premium | Two steps: first 30 kt at +$1,000/t; next 30-45 kt at +$3,000/t (bidding tonnes away from Chinese and partner contracts) | [J] |
| Partner baseline (16 kt) | Keep as trusted. 2024 US imports were from Chile (SQM/Albemarle) and Argentina (Olaroz/Fenix/Centenario-type producers). None are Chinese-controlled; SQM is flagged. | [S] Comtrade (USA imports from CHN < 0.1 kt) |
| Haircut on the IEA "575 kt Chile + Argentina" claim | Treat about **15%** (2030) to **17-20%** (2035) of Chile + Argentina refining as not trusted (Argentina 32-37% Chinese-controlled, Chile 0%) | [D] |
| Haircut on all non-China, non-US refining | 15% (2030), 17% (2035) Chinese-controlled | [D] |
| Trusted non-China, non-US hydroxide | about 230 kt LCE (2030), about 320 kt (2035), before partner needs | [D] |

The BATTERY_CHAIN.md text "Trusted lithium refining is abundant: ~575 kt in Chile + Argentina" should become roughly: "of about 620 kt of risk-weighted Chile + Argentina capacity in 2030, about 530 kt (85%) is trusted; after utilisation, Korea, Japan, EU and Canadian needs and China-bound contracts, about 60-90 kt is realistically available to the US."

## 6. Caveats and gaps

- **Feedstock ownership is not traced.** Trusted refineries can run on Chinese-controlled ore:
  - Greenbushes (Talison) is 51% TLEA, which gives Tianqi about 26% look-through, with Albemarle at 49%.
  - Mt Marion is 50% Ganfeng.
  - Pilgangoora's offtakes go largely to Chinese converters.
  - Tanco (Canada) is owned by Sinomine.
  - Covalent and Kwinana run on Australian spodumene; POSCO PPLS runs on Pilgangoora concentrate.

  A cutoff that also cut Chinese-owned mines would hit Kwinana (already counted as Chinese-controlled) and part of the feed to trusted converters.
- **The China-bound share (35%) is a judgement.** SQM's 20-F gives sales by region and should replace it (not fetched in this pass).
- **Several ownership and capacity facts are [S-prior]** and were not re-checked here: Olaroz 66.5/25/8.5, La Negra 85 kt, SQM 210 kt and 40 kt, Naraha 10 kt, Imerys Emili 34 kt, the LGES-Yahua shares and the Hombre Muerto West (Galan) offtake.
- **Capacity is not output.** Argentine brine ramps are slow: Cauchari-Olaroz took about three years from start-up to reach its 35-40 kt guidance. The 0.85 utilisation is a judgement.
- **Korea's 2025 imports fell to 80 kt LCE and Korea is now a net LiOH exporter.** The partner-need judgements could be too high for 2030 if NMC stays weak, which would raise the US availability.
- **Comtrade gaps.** Belgium 2024 and Poland 2023 returned HTTP 429 and were not retried. Korea's 2025 world-total carbonate weight is NA (partner rows are complete). EU reporters show very small lithium chemical imports, so EU lithium demand today is largely embedded in imported cathode.
- **Chinese-owned converters inside Korea or Japan** (for example through Chinese stakes in Korean precursor and cathode joint ventures) were not checked for lithium refining.
- **Data limits.** The GCIM facility sheet has no owner field, and `cm_fdi_projects.csv` barely covers lithium refining. A Benchmark or Fastmarkets project database would be the right check.
- **Out of scope:** Mali, Nigeria and Zimbabwe ore and sulphate (mostly Chinese-controlled), which matter for feedstock but not for chemical capacity.

## Sources (accessed 2026-12-11)

- Eramet, "Eramet regains full ownership in its flagship lithium business in Argentina", 24 Oct 2024. https://www.eramet.com/en/news/eramet-regains-full-ownership-in-its-flagship-lithium-business-in-argentina/
- Lithium Argentina AG, Form 6-K Q3 2026 MD&A (SEC). https://www.sec.gov/Archives/edgar/data/0001440972/000162828026072491/lar-20260930xexx992mda.htm
- Rio Tinto, Form 6-K 2026 operations reviews (SEC; read via search snippets). https://www.sec.gov/Archives/edgar/data/0000863064/000086306426000035/ex991results.htm ; https://www.sec.gov/Archives/edgar/data/0000863064/000086306426000022/ex1d21rt1q26results.htm
- Argus, "China's Zijin to start Li output in Argentina" (snippet). https://www.argusmedia.com/en/news-and-insights/latest-market-news/2731496-china-s-zijin-to-start-li-output-in-argentina
- Mining.com, "Ganfeng starts lithium production at Argentina's Mariana project" (snippet). https://www.mining.com/web/ganfeng-starts-lithium-production-at-argentinas-mariana-project
- Mining.com, "Tianqi Lithium to trim SQM stake after governance tensions" (snippet). https://www.mining.com/web/tianqi-lithium-to-trim-sqm-stake-after-governance-tensions
- La Tercera, SQM 2025 results and NovaAndino (snippet). https://www.latercera.com/pulso/noticia/sqm-proyecta-aumento-de-12-en-produccion-de-litio-en-firma-conjunta-con-codelco-tras-ganancias-de-us588-millones-en-2025/
- Mining.com, "BYD and Tsingshan scrap plans for Chile lithium plants" (snippet). https://www.mining.com/?p=1178292
- Mining Technology, "Albemarle abandons Kemerton restart" (snippet); Barchart/PRN release, 11 Feb 2026. https://www.mining-technology.com/news/albemarle-abandons-kemerton-restart-lithium-prices/ ; https://www.barchart.com/story/news/166753/albemarle-announces-plans-to-idle-its-kemerton-lithium-hydroxide-processing-plant
- S&P Global, Kwinana (Apr 2026) and Wesfarmers/Covalent (Aug 2026) (snippets). https://www.spglobal.com/energy/en/news-research/latest-news/metals/042226-kwinana-lithium-hydroxide-plant-to-be-competitive-soon-tianqi-jv-ceo ; https://www.spglobal.com/energy/en/news-research/latest-news/metals/082726-wesfarmers-ceo-confident-of-australian-lithium-refinery-ramp-up-amid-challenges
- BNamericas, POSCO Güemes; Korea Times, POSCO plant 2 (snippets). https://bnamericas.com/en/news/posco-opens-argentinas-first-lithium-hydroxide-plant ; https://www.koreatimes.co.kr/business/companies/20261007/posco-completes-upstream-process-of-2nd-lithium-plant-in-argentina
- Mining Weekly, PPLS completion (snippet); Keliber update Sep 2026 (snippet). https://www.miningweekly.com/article/pilbara-and-posco-complete-south-korea-lithium-hydroxide-facility-2024-11-29 ; https://www.miningweekly.com/article/keliber-lithium-hydroxide-project-finland-update-2026-09-04
- EVwire, Tesla Robstown refinery (snippet; 20 kt LiOH figure from Tesla's 2025 Impact Report as quoted). https://evwire.com/p/tesla-lithium-day-refinery-fully-ramped-giga-texas
- Asiae, EcoPro Innovation (snippet). https://www.asiae.co.kr/en/article/2024061109044853845
- IEA, Critical Minerals Dataset 2026 (local: cib/data/raw/IEA Critical Minerals Dataset 2026.xlsx, sheet "2 Total supply for key minerals"; licence: see project memory on IEA licences).
- GCIM_Investment_Capacity.xlsx, sheet facilities_capacity (local; no owner field); cm_fdi_projects.csv (local).
- UN Comtrade API v1, HS 283691 and 282520, flow M, 2023-2025, pulled 2026-12-11 (`_work/comtrade_li_imports_raw.csv`).

## Verification

Adversarial check, 2026-12-12. Detail in `lithium_ownership_verification.csv`; recompute script `_work/verify_lo/recompute.py`; IEA and Comtrade re-reads in `_work/verify_lo/check.R`.

**What was re-derived**
- **IEA figures confirmed [S].** Sheet "2 Total supply for key minerals", Lithium - Refining, 2030/2035 columns: total 544/567 kt Li, China 369/374 kt Li, Chile 56.6/58.4 and Argentina 51.4/54.1 kt Li. So non-China = 931.5 / 1,027.3 kt LCE, and Chile + Argentina 2030 = 575 kt LCE. The x5.323 Li-to-LCE factor and the LiOH.H2O x0.88, LiCl x0.872 and Li2SO4 x0.672 factors were all checked against molar masses.
- **Comtrade confirmed [S].** USA 2024 was re-pulled (HS 283691+282520, imports, C00 / mot 0 / partner2 0): 16.09 kt LCE, China 0.05, Chile 9.03, Argentina 6.78. Korea 2024 was also re-pulled: 116.2 kt LCE, 64% from China. **Unit slip:** section 4 gives "2024 hydroxide from China 83.9 kt". That is product tonnes; it equals 73.8 kt LCE.
- **Roll-up arithmetic reproduces exactly** (country CSV and sizing CSV).

**Error found: double counting in the project table.** The table's own rule sets conversion-only plants to `counts_in_totals = N` (Naraha, Yulchon). Two plants that convert lithium already counted upstream still have `Y`:
- `CL-SQM-OH` (35.2 kt in 2030, 61.6 kt in 2035). SQM makes its Salar del Carmen hydroxide from its own Atacama carbonate (SQM 2022 annual report describes carbonate-to-hydroxide conversion), so these tonnes are already inside the 210-225 kt carbonate figure.
- `US-BESSEMER` (13.2 kt). The Livent/Rio Tinto hydroxide is made from Fenix carbonate. **This feed link comes from prior knowledge and is not confirmed in the Fenix technical report summary (SEC Ex 96.1).** [J]

Removing both [D]:

| | Published | Corrected |
|---|---|---|
| Risk-weighted non-China capacity, 2030 / 2035 (kt LCE) | 904 / 1,116 | **855 / 1,041** |
| Chile 2030 (IEA 301) | 330 | **295** |
| Chinese-controlled share, all non-China, 2030 / 2035 | 13.5% / 15.9% | **14.3% / 17.1%** |
| Chinese-controlled share, ex-USA, 2030 / 2035 | 14.8% / 17.4% | **15.4% / 18.6%** |
| Chile + Argentina haircut, 2030 / 2035 | 15% / 18% | **15.9% / 19.6%** |
| Trusted capacity ex-US, 2030 / 2035 | 705 / 840 | **670 / 778** |
| Available to US, redirect case, 2030 / 2035 | 258 / 273 | **228 / 221** |
| **Available to US, contracts-hold case, 2030 / 2035** | **89 / 78** | **69 / 44** |

**Consequence for `LI_ALLY_OFFTAKE` [J].**
- The 60 kt cap for 2030 (the current config value, `battery_chain.yml` line 95) still sits below the corrected contracts-hold estimate of 69 kt, but with little margin.
- **The recommended 75 kt for 2035 is not supported.** The corrected contracts-hold figure is 44 kt. Use about 45 kt for 2035, or keep 60 kt and label it the redirect case.

**Sensitivities and inconsistencies [D]**
- **Mariana is treated inconsistently.** Mariana lithium chloride is counted in Argentine capacity (as Chinese-controlled), while Zimbabwe sulphate is excluded as "an intermediate shipped to China". Excluding Mariana as well cuts Argentina to 28% (2030) and 34% (2035), and Chile + Argentina to 13.6% / 17.4%.
- So the 15% / 18% haircut on the 575 kt holds within a range of **13.6-15.9% (2030)** and **17.4-19.6% (2035)**.
- **AMG Bitterfeld upgrades technical-grade hydroxide** whose origin is not traced, so it adds no lithium units. Removing it as well:
  - contracts-hold availability falls to 56 kt (2030) and 29 kt (2035);
  - trusted non-US hydroxide falls from about 230 / 320 to about 215 / 300 kt.

**Spot checks of ownership facts**
- **Matches the analyst's figures [S]:**
  - Cauchari-Olaroz equity 46.7 / 44.8 / 8.5.
  - The roughly 75% Ganfeng offtake: 51% pro rata, plus 80% of 12.25 kt out of Lithium Argentina's 49% at 40 kt, gives 75.5%.
- **Matches my prior knowledge [S-prior]:** Eramet Centenario at 100% after Tsingshan's exit in Oct 2024, Tianqi at about 22% of SQM, and Codelco taking 50%+1 of NovaAndino from 2031.
- **Kemerton confirmed [S]:** Albemarle said on 7 Dec 2026 that it will not restart Kemerton, after idling Train 1 in Feb 2026; restructuring charges are $2.3-2.6bn (mining-technology.com, accessed 2026-12-12).
- **Minor, from memory and not re-checked:** Mineral Resources left Kemerton in the 2023 restructuring of its joint venture with Albemarle, so Kemerton is 100% Albemarle, not 85/15. This does not change the classification.
- **Not verifiable here:** the PPG close date (12 Oct 2026) and the Lithium Argentina Q3-2026 MD&A details. Many [S] tags rest on search snippets, as the note already says.

**Judgement-only inputs, not refutable here:** the offtake premium steps, partner needs (325 / 425 kt), the 35% China-bound share and the 0.85 utilisation.

**Sources for this check (accessed 2026-12-12)**
- IEA Critical Minerals Dataset 2026 (local).
- UN Comtrade API v1 re-pull.
- SQM 2022 annual report: https://ir.sqm.com/system/files-encrypted/nasdaq_kms/assets/2024/12/08/20-10-55/sqm-2022-annual-report.pdf (via search snippet).
- Livent Fenix TRS: https://www.sec.gov/Archives/edgar/data/1742924/000114036123053467/ny20009544x12_ex96-1.htm (checked; it does not mention Bessemer City feed).
- https://www.mining-technology.com/news/albemarle-abandons-kemerton-restart-lithium-prices/
