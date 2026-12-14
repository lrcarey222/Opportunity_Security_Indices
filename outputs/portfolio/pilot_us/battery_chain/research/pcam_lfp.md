# pCAM stage, NMC/LFP cathode split and a two-segment demand driver

Research note for the US battery-chain portfolio pilot. Written 2026-12-12. Tags: [S] sourced, [D] derived, [J] judgement. All web sources were accessed on 2026-12-12 unless stated otherwise.

| File | Contents |
|---|---|
| `pcam_lfp_parameters.csv` | Every recommended parameter: value, unit, tag and source |
| `pcam_lfp_plants.csv` | pCAM and LFP CAM plants outside China (US, Canada, Korea, Japan, EU, Morocco, Indonesia): owner, Chinese share, capacity, status as of Dec 2026, source |
| `pcam_lfp_comtrade_imports.csv` | UN Comtrade imports 2023-2025 (USA, KOR, JPN reporters; HS 2822, 2825.40, 2841.90, 2842.90, 8507.60). This was pulled on 2026-12-11 by an earlier pass on this topic and is reused here, not re-pulled. |
| `_work/pl_stoich.R` | Stoichiometry, intensity, metal-cost and demand-split arithmetic |

## Headline

1. **The IEA driver (340 / 410 GWh) almost certainly includes stationary storage.** On that reading, a 2030 split of **220 GWh EV + 120 GWh storage** reproduces the IEA total. With chemistry shares of 20% LFP in EV and 95% in storage, LFP is **46% of US cells in 2030 and 52% in 2035**. The current config assumes 20%.
2. **LFP CAM becomes the weakest stage:** 340 kt of demand in 2030 against about 69 kt of trusted supply, so **about 80% is untrusted**. No US LFP CAM plant is operating. ICL St. Louis was cancelled in Nov 2025. The only ex-China volume at scale is Korean (L&F from Sept 2026, POSCO Future M from 2027), and it still uses some Chinese iron phosphate.
3. **pCAM is the binding input for NMC cathode.** It needs 0.969 t per t of CAM (1,364 t/GWh for NMC811). 2030 demand is 248 kt. Trusted supply is about 88 kt: 2.5 kt domestic plus 85 kt in partner CAM, so **about 65% is untrusted**. The only US pCAM project, Ascend Elements Apex 1, went into Chapter 11 in April 2026 and was sold to its construction contractors in June 2026.
4. **The current CAM partner baseline cannot be met with trusted pCAM.** That baseline is 45% of CAM demand, about 238 kt in 2030, which would need about 230 kt of pCAM. Korea and Japan have roughly 85 kt of non-China pCAM available for US-bound cathode. Either partner CAM needs a pCAM survival factor, or pCAM needs to be its own stage linked to CAM (Leontief).

## 1. pCAM intensity

**Stoichiometry [D].** NMC811 pCAM, Ni0.8Mn0.1Co0.1(OH)2, has a molar mass of 92.36 g/mol. The CAM, LiNi0.8Mn0.1Co0.1O2, has 97.28 g/mol. Calcination keeps one mole of transition metal, swaps 2 OH for 2 O and adds Li, so:

| Chemistry | t pCAM per t CAM (stoichiometric) | at 98% yield [J] | pCAM t/GWh |
|---|---|---|---|
| NMC811 | 0.9494 | **0.969** | **1,364** (on 1,408 t CAM/GWh) |
| NMC622 | 0.9492 | 0.969 | 1,532 (on 1,582 t CAM/GWh [D/J]) |
| NCA (80/15/5) | 0.9487 | 0.968 | about the same as NMC811 |
| NMCA (89/5/5/1) | 0.9493 | 0.969 | about the same as NMC811 |

- **Lithium enters at the CAM step.** It takes about 0.38 t LCE per t NMC CAM, plus 3–5% excess.
- **Yield.** pCAM-to-CAM losses (kiln, classification, off-spec) are taken as 1–3% [J]. One secondary site (energy-solutions.co, citing GREET) says 0.85–0.90 t pCAM per t CAM. That is below the stoichiometric minimum of 0.949 and violates mass balance, so it is not used.
- **CAM intensities.** The model's CAM numbers are unchanged:
  - NMC811: 1.258 kg/kWh × 1.119 = **1,408 t/GWh**.
  - LFP: 1.92 × 1.119 = **2,148 t/GWh**.
  - At 80/20 these give the config's 1,556 t/GWh.
  - The LFP figure is consistent with DOE's draft EA-2229 (Dec 2024) [S]: a 30 kt/yr ICL LFP CAM plant "will enable 12–15 GWh/yr", which is 2,000–2,500 t/GWh.
- **LFP's precursor is FePO4:** 0.956 t per t LFP, or about 2,100 t/GWh [D]. It is almost all Chinese. I do not propose it as a separate stage; treat it as an embedded input (see the caveats).

## 2. pCAM capacity outside China and who owns it

See `pcam_lfp_plants.csv`.

**United States: effectively zero through 2030.**
- **Ascend Elements Apex 1, Hopkinsville KY.**
  - Plan: 12.5 kt pCAM in phase 1, rising to about 50 kt. Feed is recycled black mass.
  - DOE pCAM grant: $316m federal plus $316m cost share [S, Atlas Public Policy case study, May 2025].
  - The CAM part was dropped in Feb 2025.
  - DOE terminated the remaining grant funds in Oct 2025, after about $206m had been spent.
  - Chapter 11 filing on 9 Apr 2026. Court approved sale of the plant to TKJV (Turner/Kokosing) for $31.7m on 4 Jun 2026 [S, Industrial Info Resources, 16 Jun 2026].
  - I found no restart. Carried at p = 0.2 [J].
- **Redwood (NV/SC) integrated cathode:** paused (see `pipeline.md`).
- **LG Chem Clarksville** (60 kt NCMA CAM) buys pCAM. Its first Toyota shipments may use Korea Precursor Co. (KPC) pCAM from Korea (pipeline.md, The Elec) [S, snippet].
- **Novonix** makes anode material and a dry-process CAM pilot. It does not make pCAM.

**Canada.**
- **Ultium CAM Bécancour** (POSCO Future M 85% / GM 15%):
  - Phase 1 is **20 kt CAM**, starting late Oct 2026. The config uses 30 kt as the plant reference, so check that.
  - Phase 2 would add 45 kt pCAM, with no timeline [S, Korea Herald, 20 Oct 2025].
- **EcoPro BM / SK On / Ford Bécancour:** paused.
- **Umicore Loyalist:** halted (pipeline.md).
- **POSCO Future M–Honda CAM/pCAM JV, Ontario:** announced Apr 2024. Its status is tied to Honda's postponed Ontario EV chain, which I did not verify [J].
- Canadian pCAM before 2030: about 0.

**Korea: non-Chinese-owned pCAM.**

| Plant | Owner | Capacity | Status | Source |
|---|---|---|---|---|
| EcoPro Materials, Pohang | Korean | 50 kt; target 200–210 kt | expansion unverified | [S, undated company page; KED 2023] |
| POSCO Future M, Gwangyang | Korean | 45 kt | operating | [S, snippet] |
| Korea Precursor Co. (KPC), Ulsan | KEMCO/Korea Zinc 51%, LG Chem 49% | >20 kt (KRW 200bn) | mass production from Jan 2025 | [S] |
| LS-L&F Battery Solution (LLBS), Saemangeum | L&F / LS | 40 kt NCM pCAM | built; commercial Q4 2026; marketed as a "non-PFE" supply for North America | [S, Asia Business Daily, 9 Jul 2026] |

**Korea: Chinese JVs.**
- **GEM–SK On–EcoPro, Saemangeum:** 50 kt, KRW 1.21tn. **Cancelled**: land contract cancelled end-Aug 2026, occupancy terminated end-Sep 2026. Reasons given were feasibility and US FEOC uncertainty [S, Nocut News, 21 Oct 2026].
- **LG Chem–Huayou, Saemangeum:** 50 kt rising to 100 kt, KRW 1.2tn. No 2026 status found.
- **Ronbay, Saemangeum:** 80 kt, 100% Chinese. No status found.
- **POSCO–CNGR, Pohang:** no status found.

**Korea's China exposure [S/D].** Korea imported 141 kt of pCAM (HS 2825.90) in 2025, 84% from China. About 53% of Korea's pCAM use is Chinese (china_content.md).

**Japan.** Sumitomo Metal Mining (in-house, for NCA) and Tanaka Chemical produce about 70–75 kt [D, china_content.md], almost all non-Chinese. The nickel comes from Philippine HPAL and from Indonesian matte, which is mostly from Chinese-owned smelters.

**EU.**
- **Umicore Kokkola (FI):** operating; capacity not verified.
- **BASF Harjavalta (FI):** built in 2023; permit cancelled in 2024; 2026 status not found.

**Chinese-controlled plants outside China.** Exclude these from trusted supply [J]:
- **COBCO, Jorf Lasfar (Morocco):** CNGR 50.03% / Al Mada. 40 kt initial, rising to 120 kt pCAM. Umicore offtake [S].
- **GEM, Morowali (Indonesia):** 50 kt pCAM [S].
- **CNGR and Huayou in Indonesia:** not quantified.

**Baseline trusted pCAM for the US chain [J]** (pCAM embedded in US-bound CAM, plus any direct supply):

| | 2030 | 2035 | Basis |
|---|---|---|---|
| Domestic | **2.5 kt** (low 0) | **10 kt** (low 0) | Apex 1 × p 0.2 |
| Partner | **85 kt** (50–120) | **110 kt** (65–160) | See below |
| Untrusted share of demand | 65% (248 kt demand) | 55% (267 kt demand) | |

The partner figure is built from:
- Korea, about 40 kt: KPC; POSCO Gwangyang feeding Ultium CAM; half of LLBS.
- Japan, about 45 kt: SMM pCAM in NCA for Panasonic's US plants.

## 3. US pCAM plant config (same format as `plants:` in battery_chain.yml)

```yaml
  pcam_us:
    label: "US NCM/NCA precursor (pCAM) plant, 30 kt"
    capacity: 30000        # [J] benchmarks: Ascend Apex 1 12.5->50 kt; KPC 20 kt; LLBS 40 kt; Ultium CAM ph.2 45 kt
    capex: 480000000       # [D] ~$16k per t/yr. Korea: KPC KRW200bn/20 kt (~$7.3k), LG-Huayou KRW1.2tn/100 kt (~$8.8k),
                           #     GEM JV KRW1.21tn/50 kt (~$17.7k); Ascend DOE pCAM project $632m for 12.5 kt (ph.1) to ~50 kt; US ~2x Korea [J]
    build_years: 3         # [J] KPC 2022->2025; Ascend 2022 -> (paused)
    life: 20
    utilization: 0.8
    var_cost: 13300        # [J] metal sulphates $10.7k/t at SMM 27 Nov 2026 China prices + 5% ex-China premium $0.5k + US conversion $2.1k
    fixed_opex: 12000000   # [J]
    price: 13000           # [D/J] China 8-series power-grade pCAM CNY96,300/t VAT-incl (SMM 27 Nov 2026) = ~$12.0k ex-VAT at 7.1;
                           #     Korea 2825.90 import unit value $13-14k/t (2024-25 Comtrade)
    price_cv: 0.3          # [J] Ni/Co driven; cobalt sulphate rose 34% in one week (Nov 2026)
    tax_rate: 0.25
    dep_years: 10
    debt_share: 0.5
    cost_of_debt: 0.08
    cost_of_equity: 0.14   # [J] higher than CAM: Ascend failure, merchant pCAM has no US precedent
    loan_tenor: 15
    external_benefit_per_unit: 0
```

- **Price check [D].** At SMM prices on 27 Nov 2026, the metal sulphates in 1 t of NCM811 pCAM cost CNY 85,600: 0.508 t Ni as NiSO4 at CNY 27,200, 0.064 t Co as CoSO4 at 70,500, and 0.059 t Mn as MnSO4 at 7,480. The 8-series pCAM price is CNY 96,300. The implied Chinese processing fee is therefore about **$1.3k/t**.
- **A US plant loses money on variable cost at today's prices.** var_cost (13.3k) exceeds price (13.0k), as Apex 1's history suggests. The CfD carries the whole gap.
- **Avoid double counting.** If pCAM becomes its own stage, the CAM plant's var_cost of $23.5k already prices pCAM as a bought input: 0.969 × $13k = $12.6k, plus about 0.39 t LCE × $15k = $5.9k, plus conversion of about $3.5k, roughly $22k. Do not add pCAM cost again.

## 4. LFP CAM

**Ex-China supply** (see `pcam_lfp_plants.csv`):

- **Korea, the only real ex-China LFP CAM:**
  - **L&F Plus, Daegu:** 30 kt shipping since end-Sep 2026. 60 kt by H1 2027. Plant 2 would add 60 kt, for 120 kt total.
  - L&F contracts: LGES KRW 1.035tn (2028–31), Samsung SDI KRW 1.607tn (2026–29), SK On KRW 161.7bn [S, East Asia Brief, 4 Nov 2026; Seoul Economic Daily, 3 Aug 2026].
  - L&F is building domestic iron phosphate lines and testing ferric-oxide routes to replace "refined Chinese intermediate inputs", so its current FePO4 is partly Chinese.
  - **POSCO Future M:** a converted Pohang line, about 50 kt planned, mass supply end-2026/2027 [S, snippet].
  - **LG Chem:** preparing a line, with volume later [S, snippet].
- **United States:**
  - **ICL St. Louis:** 2 × 15 kt, $400m, DOE $197m. **Cancelled 11 Nov 2025** [S, DOE EA-2229; STLPR].
  - **Mitra Chem with L&F (minority stake):** a 15 kt ESS LFP plant reported for Muskegon MI, with a DOE $100m grant and $25m from Michigan. Groundbreaking was planned for 2026 and mass production for 2028. L&F itself says location, scale and timing are "not decided" [S, Asia Business Daily, 15 Jan 2026].
  - Other candidates are Chinese-owned (Green New Energy Materials, NC) or unidentified (GCIM SC 50 kt, MI 15 kt; pipeline.md).
- **Canada:**
  - **Nano One Candiac:** about 0.8 kt/yr in 2027, with a licensing model [S].
  - **First Phosphate (QC):** plant planned [S, SEC 40-F exhibit 2026].
- **Morocco, Indonesia, Spain: all Chinese-controlled.**
  - **COBCO (CNGR):** 60 kt LFP line not started [S].
  - **LG Chem–Huayou Morocco:** 50 kt planned for 2026; no status found.
  - **Gotion Kenitra:** with a VW cathode JV.
  - **Lopal, Kendal (Indonesia):** operating since 2024.
  - **Huayou/Youshan, Pomalaa (Indonesia):** under construction.
  - **Hunan Yuneng, Mérida (Spain):** under construction.
- **China still supplies the US.** China's LFP exports to the US were **5.8 kt in Oct 2026 alone**, 24% of China's LFP exports [S, SMM, 30 Nov 2026]. That is a run-rate of about 70 kt/yr. US Comtrade under HS 2842.90 shows only 7.7 kt from China in 2025, because the code is broad and LFP is also booked elsewhere.

**Baseline trusted LFP CAM [J]:**

| | 2030 | 2035 | Basis |
|---|---|---|---|
| Domestic | **4 kt** (low 0) | **8 kt** | Mitra/L&F 15 kt × p 0.3 × 0.7 utilisation, plus unidentified GCIM rows |
| Partner | **65 kt** (30–100) | **100 kt** (50–160) | About half of about 130 kt of Korean output in 2030 goes to the Korean-owned LFP ESS lines in the US (LGES MI/AZ/OH, Samsung SDI IN, SK On GA) |
| Untrusted share of demand | 80% (340 kt demand) | 77% (460 kt demand) | |

**US LFP CAM plant config:**

```yaml
  cam_lfp_us:
    label: "US LFP cathode active material plant (ICL St. Louis design, 30 kt)"
    capacity: 30000        # [S] ICL 2 x 15 kt lines (DOE EA-2229)
    capex: 450000000       # [D] ICL $400m (2022) escalated ~12% [J]; ~$15k per t/yr
    build_years: 3         # [S/J] ICL announced 2022, full output planned 2025
    life: 20
    utilization: 0.8
    var_cost: 8500         # [J] 0.24 t LCE x $15k = $3.6k + 0.97 t FePO4 x ~$2.5k (ex-China) = $2.4k + US conversion $2.5k
    fixed_opex: 12000000   # [J]
    price: 8000            # [D/J] SMM China LFP CAM June 2026 avg CNY61,113/t VAT-incl = ~$7.6k ex-VAT, + freight; excludes US duties
    price_cv: 0.35         # [J] lithium-driven
    tax_rate: 0.25
    dep_years: 10
    debt_share: 0.5
    cost_of_debt: 0.08
    cost_of_equity: 0.13
    loan_tenor: 15
    external_benefit_per_unit: 0
```

- **LFP CAM intensity:** 2,148 t/GWh [D], with a 2,000–2,500 cross-check [S, DOE EA-2229].
- **Price context.** Chinese LFP CAM rose from about CNY 33.8k/t (mid-2025) to CNY 61.1k/t (June 2026 average), with iron phosphate up from CNY 10k to 15k/t [S, SMM, 16 Jul 2026]. I found no November 2026 level (paywalled). Use $8k ± 35%.

## 5. Demand driver

**Scope of the IEA number.**
- GEVO 2026 pp.230–231 (special focus, IEA Manufacturing and Trade model) says US cell production is "less than 350 GWh in 2030 and just over 400 GWh in 2035, primarily serving domestic needs, with the remainder exported to Mexico".
- The text does not say "EV-only". Annex C (p.271) defines battery manufacturing capacity and deployment as EV plus stationary storage, excluding portable electronics.
- p.97 says storage was **one-third of US battery deployment in 2025**.
- US EV battery demand alone is about 10% of 1.2 TWh, roughly 120 GWh, in 2025 (p.95). The CPS puts it at under 5% of about 3 TWh in 2030 (p.221). EV demand alone therefore cannot fill 340 GWh.
- **Conclusion [D/J]:** the 340/410 GWh includes storage cells and cells for Mexico-assembled EVs. This is an inference; IEA does not state it.

**US stationary storage demand.**
- 2025: 18.9 GW / **51 GWh** installed [S, Wood Mackenzie via pv magazine, 25 Mar 2026].
- Wood Mackenzie expects about 500 GWh over 2026–31; its Q3 2026 edition puts cumulative storage at 715 GWh by 2031 [S, energy-storage.news snippet].
- SEIA/Benchmark ESMO Q3 2026: 708 GWh cumulative by 2030 and "above 129 GWh" installed in 2030 [S, **summary-page snippet only**].
- BNEF (Oct 2026): 213.9 GW cumulative by 2030 and 434.4 GW by 2036 [S, Utility Dive], which is about 37 GW/yr over 2031–36.
- **Central:** 120 GWh/yr in 2030 (90–150) and 140 GWh/yr in 2035 (100–200) [D/J].

**Chemistry split.**

| Segment | 2025 | 2030 | 2035 | Basis |
|---|---|---|---|---|
| EV, LFP share | ~5% [D] | **20%** (10–35%) [J] | **30%** (15–45%) [J] | IEA: US LFP share "almost halved" in 2025 from under 10%. Ford Marshall LFP is shipping, and GM Spring Hill is converting. S&P: NCM is still 69% of North American output in 2030. |
| Storage, LFP share | >90% globally [S] | **95%** [J] | **95%** [J] | Sodium-ion is not modelled. |

**Recommended two-segment driver** (sums to the IEA production path):

| | EV GWh | Storage GWh | Total | LFP GWh | NMC/NCA GWh | NMC CAM kt | LFP CAM kt | pCAM kt | Total CAM kt |
|---|---|---|---|---|---|---|---|---|---|
| 2030 central | 220 | 120 | 340 | 158 (46%) | 182 | 256 | 340 | 248 | 596 (config: 529) |
| 2035 central | 270 | 140 | 410 | 214 (52%) | 196 | 276 | 460 | 267 | 736 (config: 638) |

- The EV segment is the IEA total minus storage, so it includes cells for Mexico-assembled EVs.
- A demand-only EV basis (US vehicles only) would be about 160 GWh in 2030 and 200 GWh in 2035 [J]. Keep it as the low case.
- Lithium demand barely changes, because LFP uses about 0.085 kg Li/kWh and NMC811 about 0.092.

**US cell demand vs production; imports.**
- 2025 US demand was about 170–180 GWh: about 120 EV plus 51–60 storage [D].
- US 8507.60 imports were **$20.1bn in 2025** (China $11.9bn, 59%) [S, Comtrade]. Benchmark/BNEF put China's 2025 value share at 40% (another basis). S&P counts 387 kt of Li-ion imports in H1 2026, down 31% year on year [S, snippet].
- At $100–160/kWh, the 2025 import value is about **120–200 GWh** [D, wide]. That includes packs and some non-EV/ESS batteries.
- Imports are therefore still a large share of storage supply. Domestic LFP ESS lines (LGES, L-H, Ford KY, Gotion) only started ramping in 2025–26.
- **For the model:** keep the cell stage demand as the driver total, and let the cell baseline (pipeline.md: about 100 GWh of LFP expected US output in 2030) carry the import share.

## Recommendations

1. **Make the driver two segments,** EV and storage, as in the table above (central 220/120 GWh in 2030 and 270/140 in 2035), with LFP shares of 0.20/0.30 for EV and 0.95 for storage.
2. **Split cathode into NMC CAM (1,408 t/GWh) and LFP CAM (2,148 t/GWh), and add pCAM (1,364 t/GWh of NMC cells)** as a stage that feeds NMC CAM. Link them with Leontief logic: trusted NMC CAM ≤ trusted pCAM ÷ 0.969, using the domestic plus partner pCAM survival described in china_content.md.
3. **Baselines:**
   - pCAM: 2.5 + 85 kt (2030) and 10 + 110 kt (2035).
   - LFP CAM: 4 + 65 kt (2030) and 8 + 100 kt (2035).
   - Apply a crisis survival factor below 0.9 to Korean LFP CAM and pCAM, because of the embedded Chinese FePO4, nickel intermediates and precursor.
4. **Add the `pcam_us` and `cam_lfp_us` plants** above with CfD programmes (unit_div 1000), plus two allied options:
   - Korean LFP CAM offtake: cap about 60 kt, premium about +$1,000/t [J].
   - Korean pCAM offtake (e.g. LLBS): cap about 40 kt, premium about +$1,000/t [J].
   - No stockpile for either: pCAM oxidises and LFP CAM degrades with moisture [J].
5. **Recheck the existing CAM config:** Ultium CAM Bécancour phase 1 is 20 kt, not 30 kt. The 45% partner CAM share implies about 230 kt of pCAM that Korea and Japan cannot supply ex-China.

## Caveats and gaps

- **The storage inclusion in IEA's 340/410 GWh is inferred,** not stated. The IEA EV Data Explorer or the ETP 2026 MaT documentation would settle it.
- **The EV LFP shares are judgements.** I found no sourced US 2030/2035 forecast; McKinsey (undated) has North America near parity by 2030, and S&P has NCM at 69% of North American output in 2030.
- **The SEIA 2030 figure (129 GWh/yr) is from a summary-page snippet;** the full report is paywalled. BNEF figures are in GW only, and GWh relies on an assumed duration of about 3.8 h [J].
- **Korean pCAM capacities** (EcoPro 50 vs 200 kt, POSCO Gwangyang 45 kt) come from undated company pages or snippets. The status of LG Chem–Huayou, Ronbay and POSCO–CNGR at Saemangeum/Pohang was not found.
- **The partner baselines** (85/110 kt pCAM, 65/100 kt LFP CAM) are judgements about how much ex-China output goes to US-bound products. No dataset tracks this.
- **Prices:**
  - SMM Nov 2026 pCAM prices are VAT-inclusive Chinese delivered prices. The CNY 7.1/$ exchange rate is assumed.
  - The LFP CAM price is the June 2026 average; the November level is paywalled.
  - US duties (Section 301 on Chinese CAM, any AD/CVD) are not in the price.
- **Capex.** Korean benchmarks are from 2022–23 announcements. Ascend's $632m covered recycling-integrated pCAM, not virgin sulphate pCAM. US capex of about 2× Korea is a judgement (C2ES has about 3× for cathode).
- **The Comtrade codes are imperfect.**
  - HS 2825.90 is a good pCAM proxy for Korea but not for the US, where little pCAM is imported.
  - HS 2842.90 understates LFP imports.
  - HS 8507.60 includes packs and some non-ESS/EV batteries, and its 2025 weights look incomplete (249 kt against S&P's 387 kt for H1 2026 alone).
- **Not covered:** nickel and cobalt sulphate as a stage (the US has almost none), Chinese-owned Indonesian nickel intermediates in Korean and Japanese pCAM, and LMR/LMFP chemistries.

## Sources

- IEA, Global EV Outlook 2026 (local PDF `C:/Users/LCarey/Downloads/GlobalEVOutlook2026.pdf`), pp.95–98, 143–144, 228–231, 235, 271. CC BY 4.0. iea.org returned 403, so it was read locally.
- Industrial Info Resources, "Contractor partnership wins Kentucky battery recycling plant in Chapter 11 auction", 16 Jun 2026: https://www.industrialinfo.com/iirenergy/industry-news/article/contractor-partnership-wins-kentucky-battery-recycling-plant-in-chapter-11-auction--359113
- Atlas Public Policy, Ascend Elements in Hopkinsville case study, May 2025: https://atlaspolicy.com/wp-content/uploads/2025/05/Ascend-Elements-in-Hopkinsville-Case-Study.pdf
- Korea Herald, Ultium CAM Bécancour start-up, 20 Oct 2025: https://www.koreaherald.com/article/10597156
- Nocut News, GEM Saemangeum precursor JV cancelled, 21 Oct 2026: https://en.nocutnews.co.kr/news/6594925
- Asia Business Daily, LLBS Saemangeum precursor plant, 9 Jul 2026: https://view.asiae.co.kr/en/article/IT/2026070910192120658
- Asia Business Daily, KPC mass production, 21 Jan 2025: https://www.asiae.co.kr/en/article/2025012115064882934 ; JV KRW 200bn, 2022: https://www.asiae.co.kr/en/article/2022060208303454041
- KED Global, LG Chem–Huayou precursor plant, 2023: https://www.kedglobal.com/batteries/newsView/ked202304140020 ; LG release: https://www.lgcorp.com/media/release/26171
- EcoPro Materials overview (undated): https://ecopromaterials.com/eng/sub010101
- COBCO ownership and capacity: https://www.theprojectherald.com/intelligence/cobco-cathode-precursor-plant-al-mada-cngr-advanced-materials-jv-jorf-lasfar/ ; https://www.electrive.com/2025/06/26/cobco-starts-ev-battery-material-production-in-morocco/
- BASF Harjavalta, 2024: https://catalysts.basf.com/news/basf-starts-change-negotiations-for-harjavalta-precursor-battery-materials-plant-because-of-lengthy-permitting-process-with-unclear-outcomes
- SMM, NCM precursor prices, 27 Nov 2026: https://news.metal.com/en/newscontent/CRD3UNEFGM3EJ5DFJHETWWMBJ63PEQVVWPTTDXQ-smm-analysis-ncm-precursor-prices-rise-across-all-grades-as-cobalt-sulphate-jumps-34-in-a-week
- SMM, LFP prices and iron phosphate, 16 Jul 2026: https://news.metal.com/en/newscontent/104008680-mounting-cost-pressure-robust-demand-drive-top-player-to-raise-lfp-prices
- SMM, China LFP exports in Oct 2026: https://news.metal.com/newscontent/ZWLQTP4FVZOR76TADBTN6XP3YLW76KN4RTNE33I-smm-analysis-chinas-lfp-exports-exceed-20000-mt-for-the-first-time-in-october-as-non-us-markets-drive-a-new-high
- East Asia Brief, L&F 60 kt LFP plant, 4 Nov 2026: https://eastasiabrief.com/batteries-ev/l-f-builds-60-000-ton-lfp-cathode-plant-1126 ; Seoul Economic Daily, 3 Aug 2026: https://en.sedaily.com/finance/2026/08/03/lf-plus-ships-first-trial-output-from-koreas-first-lfp
- POSCO Future M / L&F LFP (snippet): https://www.metal-powder.tech/lf-and-posco-future-m-scale-korean-lfp-cathode-material-production/
- Asia Business Daily, L&F–Mitra Chem US LFP plant, 15 Jan 2026: https://view.asiae.co.kr/en/article/2026011508400927034
- DOE draft EA-2229 (ICL), Dec 2024: https://www.energy.gov/sites/default/files/2024-12/draft-ea-2229-icl-specialty-products-domestic-battery-cathode-mftg-2024-12.pdf ; ICL cancellation: https://www.stlpr.org/news-briefs/2025-11-12/battery-plant-north-st-louis-officially-dead-trump-administration-cancels-grants
- Nano One corporate update, 2026: https://nanoone.ca/news/nano-one-provides-corporate-update-2026/
- First Phosphate 40-F exhibit, 2026: https://www.sec.gov/Archives/edgar/data/0001490078/000175392626001249/g085796_ex99-15.htm
- pv magazine, US storage installs in 2025, 25 Mar 2026: https://www.pv-magazine.com/2026/03/25/us-installs-record-18-9-gw-of-energy-storage-in-2025/
- Utility Dive, BNEF US storage outlook, 27 Oct 2026: https://www.utilitydive.com/news/bnef-ups-us-energy-storage-deployment-forecast-by-30/872870
- SEIA ESMO (403 on fetch; snippet only): https://seia.org/research-resources/energy-storage-market-outlook/
- Energy-storage.news, Wood Mackenzie forecasts (snippets): https://www.energy-storage.news/us-energy-storage-installations-will-quadruple-by-2031-wood-mackenzie-forecasts/
- S&P Global, LFP/NCM North American output shares (snippet): https://www.spglobal.com/automotive-insights/en/blogs/2026/01/cam-international-market-navigates-shifting-ev-supply-and-demand
- Local: `C:/Users/LCarey/osi-worktrees/cib/data/raw/cm_fdi_projects.csv`, `GCIM_Investment_Capacity.xlsx`. Sibling notes `pipeline.md` and `china_content.md` in this folder.

## Verification

Adversarial check, 2026-12-12. The detail is in `pcam_lfp_verification.csv`. The Comtrade re-pull script is `_work/vf_pcam_lfp_ct.R`.

**Re-derived and confirmed**
- **Stoichiometry.** Independent molar masses give 92.36 / 97.28 = 0.9494 t pCAM per t CAM. Re-running `pl_stoich.R` reproduces every intensity and demand figure: 1,364 / 1,408 / 2,148 t/GWh and 248 / 256 / 340 / 596 kt in 2030. Config 529 kt = 340 × 1,556.
- **LFP CAM intensity.** The DOE draft EA-2229 text (downloaded and extracted) says 30 kt/yr "would enable 12–15 gigawatt hours (GWh) per year" [S].
- **IEA text** (local GEVO 2026 extract):
  - p.230: "less than 350 GWh in 2030 and just over 400 GWh in 2035 … remainder exported to Mexico".
  - fn.21: LFP was >90% of global stationary installations in 2025.
  - fn.22: US "battery deployment" counts EV and storage.
  - Annex C p.271: capacity scope is EV plus stationary storage.
  - Storage inclusion in 340/410 remains an inference.
  - Caveat: the "<5% of ~3 TWh" US EV share cited is the **CPS** (p.221). The 340/410 GWh is **STEPS**.
- **SMM, 27 Nov 2026** [S]. The precursor, NiSO4 and CoSO4 prices are VAT-inclusive delivered prices; MnSO4 is ex-works.

  | Product | CNY/t |
  |---|---|
  | 8-series pCAM | 96,300 |
  | NiSO4 | 27,200 |
  | CoSO4 | 70,500 |
  | MnSO4 | 7,480 |

  - The implied processing fee is $1.33k/t. At the 20 Nov prices, before the 34% CoSO4 jump fed through, it is about $1.48k/t. Read the fee as $1.3–1.5k.
- **Comtrade re-pull (2026-12-12): exact match.**

  | Flow | Year | Result |
  |---|---|---|
  | KOR imports, HS 2825.90 | 2025 | 140.5 kt, 83.8% from China, $13.8k/t |
  | KOR imports, HS 2825.90 | 2024 | 196.3 kt, $13.4k/t |
  | USA imports, HS 2842.90 | 2025 | 18.5 kt; China 7.7 kt |
  | USA imports, HS 8507.60 | 2025 | $20.08bn; China $11.91bn (59%) |

  - New point: China's 2842.90 unit value to the US is $2.6k/t. Most of it is therefore not LFP CAM, which costs about $7.6k/t.
- **Ascend Apex 1.** The Chapter 11 filing (9 Apr 2026) and the $31.7m sale to TKJV, approved 4 Jun 2026, are confirmed (Industrial Info). That article gives no pCAM capacity, so 12.5 kt is not verified here.
- **Ultium CAM Bécancour.** Phase 1 of 20 kt, starting late Oct 2026, is confirmed (Korea Herald). Phase 2 takes the plant to **33 kt CAM in total** plus 45 kt precursor, with no timeline. The config's "30 kt official" matches neither phase.
- **KPC.** Kemco 51% / LG Chem 49%, over 20 kt, over KRW 200bn: confirmed.
- **LG Chem–Huayou.** KRW 1.2tn for 50 kt initially, rising to 100 kt by 2028 (LG release). KED quotes 50 kt for the same sum. The capex benchmark is therefore $8.8k–18.5k per t/yr, not a single $8.8k. The $16k per t/yr [J] used for `pcam_us` is inside that range.
- **Storage.**
  - WoodMac 2025 actual: 18.9 GW / 51 GWh.
  - WoodMac forecast: 500 GWh over **2026–2031**, which runs to 2031, not 2030.
  - BNEF: 213.9 GW (2030) and 434.4 GW (2036), in GW only.

**Corrected**
- **`cam_lfp_us` capex: about $500m, not $450m.**
  - EA-2229 (Dec 2024) gives total project cost of **$494,364,477**, with ICL's cost share $297.0m and DOE's $197.3m. That is about $16.5k per t/yr.
  - The $400m figure is the 2022 announcement.
- **ICL design inputs.** For 30 kt of output, the design uses:
  - iron powder, 12 kt;
  - phosphoric acid, 25 kt;
  - LiOH, 7.5 kt;
  - Li2CO3, 1.5 kt;
  - electricity, 219 GWh (7.3 MWh/t).
  - It does not use FePO4.
  - This route avoids Chinese iron phosphate and uses about 0.27 t LCE per t (LiOH·H2O basis), above the 0.234 stoichiometric figure.
  - The var_cost of $8.5k is still plausible, but its build-up should cite this route rather than "0.97 t FePO4".
- **SMM LFP June 2026 average.** CNY 61,113 is confirmed, but the article does not say whether it is VAT-inclusive, or which grade. Treat the ex-VAT $7.6k as an assumption.
- **Storage 2035.** The 3.8 h duration is above the 2025 fleet average of 2.7 h (51 GWh / 18.9 GW). At 2.7 h, BNEF's 2031–36 additions are about 100 GWh/yr. Keep 140 as central but use 100 as the low case.

**Not refutable here (judgements)**
- EV LFP shares of 0.20 / 0.30. IEA does not give a US 2024 or 2025 percentage ("almost halved … from an already low base"), so the 5% value is the agent's own estimate.
- If S&P's "NCM 69% of North American output in 2030" covers ESS output, total LFP would be about 31%, not 46%. Check the scope of the S&P figure before adopting the two-segment mix.
- Partner baselines: pCAM 85 / 110 kt and LFP CAM 65 / 100 kt.
- Domestic Apex 1 probability.
- `pcam_us` var_cost and fixed opex.
