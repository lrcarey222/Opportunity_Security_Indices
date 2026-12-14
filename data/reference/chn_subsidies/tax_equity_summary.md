# China manufacturer tax breaks and SOE below-market equity, 2018-2025: summary

This pass fills two gaps in the China ledgers:

- **Gap 1: tax breaks.** Corporate income tax (CIT) preferences and the VAT 5% additional deduction for the 42 listed firms
  in the subnational ledger.
- **Gap 2: below-market equity.** CEEPR-style return shortfalls at state-owned carmakers and battery makers.

Amounts are full CNY. USD figures use the same IMF annual average rates as the subnational ledger (6.62, 6.91, 6.90, 6.45,
6.73, 7.05, 7.19, 7.18; 2025 verify). They are nominal, not CEEPR's 2024 dollars.

## Files

Both CSVs use the ledger columns exactly. Each file holds 3 memo rows (status `announced`) and the rest are `awarded`.

| File | Rows | CIT firm-year | VAT firm-year | SOE equity |
|---|---|---|---|---|
| `chn_tax_central.csv` | 329 | 258 (60% central share) | 52 (50% central share) | 16 (central SOEs: Changan, Dongfeng, COSCO's 5.9% of SAIC) |
| `chn_tax_local.csv` | 346 | 258 (40% local share) | 52 (50% local share) | 33 (local SOEs: SAIC, GAC, BAIC BluePark, JAC, CALB) |

- Each firm-year tax benefit appears twice, once per file, with the share stated in the notes.
- 57 CIT row pairs are flagged **ESTIMATE**: years whose reconciliation was not in the retrieved reports. They total RMB
  6.37 bn (3.82 bn central, 2.55 bn local).

**Build**

- Scripts are in `scratchpad\chn_tax_tools\`: `build_tax.py` (with `soe_data.py`) and `totals_tax.py`. Run
  `python -I build_tax.py <scratchpad> <scratchpad>\chn_tax`.
- Extraction: `ext_tax.py` (reconciliation notes), `ext_vat.py` (other-income VAT line), `ext_pbt2.py` (prior-year profit
  before tax). Their outputs are `tax_raw*.jsonl`, `vat_raw.jsonl` and `pbt.jsonl` in `chn_tax\`.

**Reports used**

- The 116 cninfo, 12 HKEX and 20-F files from the earlier pass.
- 66 even-year cninfo reports added for 18 firms in `chn_tax_dl\even\`. Most A-share reconciliations show the current year
  only.
- 12 reports for Changan, JAC and BAIC BluePark in `chn_tax_dl\ar\`.
- 4 Dongfeng HKEX results announcements in `chn_tax_dl\hk\`.

## Method

### CIT preferences (instrument `tax_credit`)

Source: the income-tax reconciliation note (会计利润与所得税费用调整过程; IFRS/US GAAP equivalents for Geely, CALB, GCL,
Chery and Li Auto).

**Preferential-rate effect**

- **Reconciliation starts at 25%:** the benefit is the "subsidiaries at different/preferential rates" line when it is
  negative, plus any explicit preference lines (税收优惠, 三免三减半, special-equipment credit).
- **Reconciliation starts at the parent's 15% HNTE rate** (CATL, EVE, Sunwoda, Ganfeng, LONGi, Northern RE and others):
  - The parent's own 10-point preference is not shown, so it is estimated as 10% x (profit before tax - exempt and
    equity-method income) - the "different rates" line. This follows CEEPR's "estimated from applicable rates and financial
    statement items".
  - For CATL 2025: 10% x (89.5 - 14.9) bn - 1.73 bn = 5.73 bn.
- **Mixed base rate** (SAIC 2023 and 2025, Shanshan 2019-23): only explicit lines are counted.
- The line can include overseas subsidiaries' lower rates (verify, especially solar firms with SE Asian plants).

**R&D additional deduction:** the reported tax effect (研发费用加计扣除的影响 / 加成扣除 / 附加扣除; IFRS "super deduction").
Great Wall's 2022 HNTE equipment additional deduction (RMB 731 m) is added to it.

**Guards**

- Nothing is counted in loss-before-tax years. The deduction only adds to tax losses; carry-forward value is not counted.
- The two components together are capped at 25% x profit before tax.
- NIO and XPeng (loss-making in every year), Li Auto 2018-22, and the solar loss years 2024-25 are therefore zero.

**Attribution:** the same EV, battery and solar shares as the subnational ledger (`firm_data.py`):

- BYD: 0.45 / 0.70 / 0.80.
- SAIC: 3% to 36%.
- GAC: 5% to 40%.
- Great Wall: 2% to 30%.
- Geely: 5% to 55%.
- Chery: 22% and 30%.
- Seres: 5% to 95%.
- Tongwei: 0.60 to 0.90.
- TCL Zhonghuan: 0.90.
- Shanshan: 0.80 / 0.60.

**Revenue sharing:** ordinary CIT is shared 60% central / 40% local. Central rows carry 60% of the benefit and local rows
carry 40%.

**Missing years** (17 firms without even-year reports, plus Mingyang 2024):

- The benefit is the average of the adjacent years' benefit/profit ratios times that year's profit before tax, taken from
  the income-statement prior-year column.
- Where that profit is not known, the mean of the adjacent years' benefits is used.
- If that year's profit is negative, nothing is counted.
- No extrapolation before a firm's first report.

### VAT 5% additional deduction (instrument `tax_credit`)

Source: MOF/STA Announcement 2023 No. 43. Counted only where the firm's other-income note shows 增值税加计抵减 for 2023-25:
21 firms, including LONGi, TCL Zhonghuan, Great Wall, Northern RE, Chery, Sunwoda and Goldwind.

- Domestic VAT is shared 50/50.
- These amounts are not in the subnational grant rows, whose basis excludes the VAT super-deduction.
- The largest firms do not split the line out: CATL, BYD, Tongwei, EVE, Gotion, JA, Trina, SAIC and GAC.

### Memo rows (status `announced`, not counted), each split 50/50

| Item | Amount | Why not counted |
|---|---|---|
| 2022 VAT excess-credit refunds (留抵退税) to all manufacturing | RMB 617.6 bn, cumulative to 10 Nov 2022 (STA, State Council briefing) | A refund of input VAT already paid: timing, not a net subsidy. No split for electrical equipment or autos was found. |
| 2024 STA combined figure: advanced-manufacturing VAT additional deduction plus refunds | RMB 1,109.4 bn | The two are not published separately and no sector split was found. |
| 2023-27 VAT 5% additional deduction policy | no amount | No national or sector outturn was found. |

### SOE below-market equity (instrument `other`, `max_amount` = shortfall, counted at 100%)

**Formula.** Shortfall(y) = (k x average book equity attributable to parent - net profit attributable) x state share x NEV
(or battery) share.

- k is the cost of equity. Average equity = (end of y-1 + end of y) / 2.
- Losses are included: the return the state accepts can be negative.
- This replicates CEEPR's "returns on capital of firms with substantial government-backed ownership vs an estimated global
  sector benchmark" as far as its text allows. CEEPR does not publish its benchmark.

**Cost of equity.** k = 10% (range 8-12%). Built up as China equity risk premium about 6%, plus 10-year CGB 2.5-3.5%, with
an autos beta of about 1.1 (verify).

**Coverage**

| Owner level | Ledger | Firms |
|---|---|---|
| Central SOEs | central | Changan (CSGC and Changan Auto Group, 40-43%); Dongfeng Motor Group (Dongfeng Motor Corp, ~67%; 2018-24); COSCO's 5.9% of SAIC from 2021 |
| Local SOEs | local | SAIC (Shanghai SASAC and Yuejin, 74.8% then 67.3%); GAC (Guangzhou, ~59%); BAIC BluePark (Beijing BAIC group, 41-42%, NEV share 1.0); JAC (Anhui, 25% then ~17% look-through after VW bought 50% of JAC Group); CALB (Jintan, Xiamen and Chengdu, ~40%, 2022-25) |

**No double counting**

- The subnational channel-2 injections (Hefei-NIO, Xiamen-CALB base, XPeng) are not in parent equity of these SOEs.
- The CALB Xiamen stake sits in non-controlling interests, outside parent equity.

## Totals, 2018-2025 (counted rows), bn CNY

### By channel and level

| Channel | Central | Local | Total bn CNY | Total bn USD |
|---|---|---|---|---|
| CIT preferences (HNTE/preferential rate + R&D deduction) | 76.98 | 51.32 | **128.31** | 18.47 |
| of which preferential-rate effect | | | 88.36 | 12.76 |
| of which R&D additional deduction | | | 39.95 | 5.72 |
| VAT 5% additional deduction (disclosing firms only) | 3.27 | 3.27 | **6.53** | 0.91 |
| SOE below-market equity (k = 10%) | 7.35 | 46.22 | **53.57** | 7.63 |
| **Total** | **87.60** | **100.81** | **188.41** | **27.01** |

### By technology group (central + local)

| Group | CIT | VAT | SOE equity | Total bn CNY | Total bn USD |
|---|---|---|---|---|---|
| Batteries (cells and materials) | 45.41 | 1.14 | 3.99 (CALB) | 50.54 | 7.25 |
| Lithium refining (Ganfeng, Tianqi; outside CEEPR scope) | 2.93 | 0.36 | - | 3.29 | 0.48 |
| EVs (attributable shares) | 40.23 | 1.16 | 49.58 | 90.97 | 12.91 |
| Solar | 29.96 | 2.24 | - | 32.21 | 4.71 |
| Wind | 5.90 | 0.84 | - | 6.74 | 0.98 |
| Rare earths and magnets | 3.88 | 0.79 | - | 4.67 | 0.68 |

### By year

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| CIT, bn CNY | 3.25 | 4.42 | 6.54 | 12.28 | 26.27 | 27.47 | 24.81 | 23.27 |
| VAT, bn CNY | - | - | - | - | - | 1.45 | 2.98 | 2.10 |
| SOE equity, bn CNY | 0.83 | 0.88 | 3.72 | 3.18 | 6.07 | 10.18 | 15.45 | 13.27 |
| **Total, bn CNY** | 4.09 | 5.30 | 10.26 | 15.46 | 32.34 | 39.09 | 43.23 | 38.64 |
| **Total, bn USD** | 0.62 | 0.77 | 1.49 | 2.40 | 4.81 | 5.54 | 6.01 | 5.38 |

**Shape of the series**

- CIT jumps in 2022 on CATL, BYD and the polysilicon boom (Tongwei 3.6 bn, GCL 3.0 bn).
- Solar CIT drops to about zero in 2024-25 because the solar firms made losses.
- SOE equity rises as SAIC, GAC and Dongfeng returns collapse and BAIC BluePark keeps losing RMB 5-7 bn a year.

### Largest recipients, bn CNY, 2018-25

| Channel | Firms |
|---|---|
| CIT | CATL 29.6; BYD 25.6 (EV share); Tongwei 7.5; LONGi 7.1; Li Auto 4.7; EVE 4.0; GCL 3.7; Geely 3.5; JA 3.0; Daqo 3.0; Ganfeng 2.9; Goldwind 2.8 |
| VAT | LONGi 1.1; TCL Zhonghuan 0.8; Great Wall 0.7; Northern RE 0.5; Chery 0.5 |
| SOE equity | BAIC BluePark 17.6; SAIC 15.4; GAC 9.9; Dongfeng 5.4; CALB 4.0; Changan 0.75; JAC 0.64 |

## Cost-of-equity assumption and sensitivity (SOE equity, bn CNY, 2018-25)

| Firm (level) | k = 10% (central) | k = 8% | k = 12% | Losses floored at zero | Full firm (state share, no NEV share), k = 10% |
|---|---|---|---|---|---|
| BAIC BluePark (local) | 17.57 | 16.88 | 18.26 | 3.37 | 17.57 |
| SAIC (local) | 14.15 | 9.60 | 19.04 | 14.15 | 53.68 |
| SAIC (central, COSCO) | 1.23 | 0.84 | 1.63 | 1.23 | 4.38 |
| GAC (local) | 9.87 | 7.43 | 12.38 | 7.80 | 26.19 |
| Dongfeng (central) | 5.37 | 4.04 | 6.77 | 4.93 | 29.76 |
| CALB (local) | 3.99 | 2.95 | 5.04 | 3.99 | 3.99 |
| Changan (central) | 0.75 | 0.46 | 1.19 | 0.72 | 7.71 |
| JAC (local) | 0.64 | 0.56 | 0.72 | 0.39 | 3.03 |
| **Total** | **53.57 (USD 7.6 bn)** | **42.77 (6.1)** | **65.03 (9.3)** | **36.57 (5.2)** | **146.31 (about 20.8)** |

**How to read the sensitivity**

- The result is most sensitive to two choices:
  - **Treating losses as forgone return.** This matters for BAIC BluePark, where the central estimate is 17.6 bn and the
    floored estimate 3.4 bn.
  - **The NEV share applied to diversified carmakers.** Full-firm figures are 2.7 times larger.
- Changan's and FAW's high profits (largely JV income) leave little or no shortfall at 10%.
- Each firm-year's notes show the full arithmetic, both k bounds and the floored value.

## Updated comparison with CEEPR RC-2026-10 (China, 2018-25, bn USD)

CEEPR figures are in 2024 USD; ledger figures are nominal USD.

| Group | CEEPR | Existing ledgers (subnational grants + local equity) | This pass | New total | New total excl. R&D deduction (CEEPR excludes R&D support) |
|---|---|---|---|---|---|
| Batteries | ~31.6 (derived) | 8.33 | 7.25 (CIT 6.52, VAT 0.16, CALB equity 0.57) | **15.6** | 13.5 |
| EVs | ~70.3, of which equity 45.7 | 7.79 | 12.91 (CIT 5.69, VAT 0.16, SOE equity 7.06) | **20.7** | 17.8 |
| Wind | 14.0 | 0.71 | 0.98 (CIT 0.86, VAT 0.12) | **1.7** | 1.3 |
| Rare earths and magnets | 3.85 | 0.41 | 0.68 (CIT 0.57, VAT 0.11) | **1.1** | 1.0 |
| **CEEPR groups** | **119.7** | **17.2** | **21.8** | **39.1** | **33.5** |
| Solar (not in CEEPR) | - | 4.08 | 4.71 | 8.8 | |
| Lithium refining (outside CEEPR) | - | 0.47 | 0.48 | 0.95 | |

**Reading the comparison**

- **Adding tax and SOE equity more than doubles the ledger's CEEPR-group total**, from about USD 17 bn to about 39 bn. That
  is roughly a third of CEEPR's 119.7 bn.
- **Batteries now reach about half of CEEPR.** CATL's HNTE and R&D benefits alone are USD 4.2 bn.
- **EV equity remains the largest gap.**
  - This pass gives USD 7.1 bn on NEV shares (21 bn on full-firm state shares) against CEEPR's 45.7 bn.
  - Matching CEEPR would need a combination of:
    - full-firm (not NEV-share) attribution;
    - a benchmark well above 10% (for example a global sector ROIC);
    - FAW, BAIC Motor, Chery before 2024 and the other SOEs;
    - extrapolation to the uncovered market.
- **Wind is still far below CEEPR**, at USD 1.7 bn against 14.0 bn. Turbine makers report modest grants and tax benefits,
  and Envision, Dongfang and Shanghai Electric Wind are not covered. CEEPR's wind figure probably rests on loan-cost gaps
  and extrapolation (verify).
- **Combined ledger, all instruments.** National plus subnational, about RMB 1,917 bn before this pass, rises to about
  RMB 2,105 bn with these 188.4 bn. The central ledger's devolved optional additions are still excluded.

## Gaps and cautions

1. **VAT additional deduction is under-covered.**
   - The largest firms do not disclose it separately: CATL, BYD, Tongwei, EVE, Gotion, JA, Trina, SAIC and GAC.
   - CATL's other income exceeds its grants by RMB 1.8-1.9 bn a year in 2024-25, probably mostly this deduction.
   - The likely missing amount is several bn CNY a year for 2023-25.
2. **Estimated even years.** Interpolated values are RMB 6.4 bn of CIT across 57 row pairs. The Daqo 2022 estimate (0.67
   bn) is probably low, because Daqo's 2022 profit was about RMB 22 bn and that year's profit was not retrieved.
3. **The preferential-rate line can include foreign subsidiaries' lower rates.** This matters most for JA Solar 2023
   (RMB 1.7 bn line) and other solar firms with SE Asian plants. For 15%-base firms the estimate relies on the
   exempt-income adjustment (verify for SAIC 2019/21 and Huayou).
4. **Small items not parsed.** Shanshan 2019-23 and SAIC 2023/25 have mixed base rates, so only explicit lines and R&D are
   counted. GCL has no separate R&D line.
5. **CIT sharing exceptions are ignored.** Some enterprises remit 100% of CIT to the centre. The provincial/municipal split
   of the local 40% is not attempted.
6. **SOE inputs to verify:**
   - State shares, which are look-through approximations: JAC after the VW deal, CALB's city holders, GAC's minor holders,
     and COSCO's timing.
   - Derived year-end equities: GAC 2020, BAIC BluePark 2017-18 and 2022, CALB 2021, Dongfeng 2017-18.
   - Dongfeng's 2018 profit and its 2025 omission (privatisation).
   - Approximate NEV shares for Changan, JAC and Dongfeng.
7. **SOEs not covered:**
   - FAW Group: unlisted. Its high JV-driven returns likely mean a small shortfall (verify).
   - BAIC Motor (Benz JV; small NEV share).
   - Chery before listing: high ROE.
   - Jiangling, and state battery makers Tianjin Lishen and CETC units.
   - Rare-earth SOEs: Northern RE (Inner Mongolia/Baotou) and China Rare Earth Group.
   - Wind SOEs: Dongfang Electric, Shanghai Electric, CSSC Haizhuang.
8. **Benchmark choice.** CEEPR benchmarks "returns on capital" against a global sector benchmark. This pass uses ROE
   against a cost of equity, on book equity, which is not the same measure.
9. **Excess-credit refunds are memo only.** The time-value subsidy element (roughly 2-4% a year of RMB 617.6 bn for
   manufacturing in 2022) is not estimated, and no electrical-equipment or auto split was found.

## Sources

- **Annual reports:**
  - cninfo (static.cninfo.com.cn) for 35 A-share firms plus Changan, JAC and BAIC BluePark. The URL is in each row.
  - HKEX for Geely, CALB, GCL and Chery, plus Dongfeng results announcements: 2021033000271, 2023032902075,
    2024032800653 and 2025032601492.
  - SEC 20-F for Li Auto, NIO and XPeng.
- **STA / State Council briefing, 16 Nov 2022 (留抵退税):** https://www.gov.cn/xinwen/2022-11/17/content_5727415.htm
- **STA 2024 figures via Xinhua, 12 Feb 2025:**
  https://www.news.cn/world/20250212/fff4dc89595f4d14abc37d3d155059d2/c.html
- **MOF/STA Announcement 2023 No. 43:** https://fgk.chinatax.gov.cn/zcfgk/c102416/c5212095/content.html
- **CEEPR RC-2026-10** (Berit & Reese, "Apples-to-Apples"): China methods text in `scratchpad\ceepr\paper.txt`.
- **Existing ledgers:** `osi-worktrees\ausub\data\reference\chn_subsidies\` and `chn_sub_subsidies\` (read only; not
  modified).
