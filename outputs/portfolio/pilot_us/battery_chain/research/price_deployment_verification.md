# Price and deployment research: adversarial check (2026-12-16)

Adversarial check of the four reports, 2026-12-16. I changed no repo files. I re-read or re-searched these sources: the Allcott et al. WP350R full text (Mar-2026), Muehlegger-Rapson JPubE 2022, BNEF pack survey 2026-12-01, BNEF storage costs 2026-12-09, Modo 2026-11-17, SMM and EY/HK Law on the forced-labour 301, and the USTR fact sheet. Tags: [S] sourced, [D] derived, [J] judgement.

WHAT I CHANGED, AND WHY
1. EV aggregate elasticity: -2.6 lowered to central -2.0, range -0.9 to -2.8.
   - Allcott et al. 2026 Table 6 lists -2.6 as an untargeted output of their model, not an estimate.
   - The same table cites -0.92 (Allcott et al. 2023, empirical) as the reference value. That sets the low end, not -1.5.
   - Xing-Leard-Li 2021 gives -2.8 (high end).
2. Muehlegger-Rapson: the published JPubE 2022 abstract says -2.1, with buyers capturing 73-85% of the subsidy. The price-gaps report's -3.3 with about 100% pass-through comes from the older NBER w25359 draft and is superseded.
3. BNEF pack prices: the EV report used the Dec-2025 survey ($108 global, NA about $121), which the 2026-12-01 survey replaces.
   - 2026 survey: global $117, China $88, North America $145 (+16%), BEV pack $104, BEV cell $78, LFP cell $58, stationary rack $89.
   - Cell share of a BEV pack becomes 78/104 = 0.75, up from 0.69.
   - For the EV pack price I kept ICCT's EV-specific $122/kWh (2026) as central, with NA $145 as the high case.
4. ATP: changed to the latest Nov-2026 KBB figure, $57,096.
5. Recomputed EV response: e x pt x kWh/P.
   - Central -0.28% per $1/kWh. Elasticity of GWh to pack price -0.34 (range -0.09 to -0.62).
   - The old central of -0.36% per $1/kWh rested on e = -2.6.
6. Forced-labour 301 (from 2026-07-24): for China it adds 12.5% on top of MFN and the older 301 duties. The MFN-floor treatment applies only to JPN/KOR/CHE (12.5% combined) and EU/TWN (10%). It does not stack with 232 goods.
   - SMM, citing USTR's list, says 8507.60, 2836.91, 2825.20 and nickel/cobalt items are exempt. Graphite is not mentioned.
   - The price-gaps report's 40.9% stack on non-EV cells wrongly adds the 12.5%. The correct stack is MFN 3.4 + 301 25 = 28.4%.
   - The storage report's "~55% stack" counts IEEPA, which ended 2026-02-24, so it is superseded.
7. Landed Chinese LFP cell price: corrected from about $72 to about $64/kWh.
   - Calculation: $48 x (1 + 0.284 x 0.94) + $3.5 freight [D].
   - That is about the same as the model's $64.7 CfD strike. Under current duties the market gap is near zero; the social gap is unchanged.
8. Steady-state tariffs on graphite and LFP CAM raised.
   - The collected Jun-Aug 2026 rates mix about 9 weeks before the forced-labour duty and about 5 weeks after it.
   - Under the stack-on rule they understate the rate from August on, provided the goods are not exempt.
   - The partial rises in the collected rates fit non-exemption: natural graphite 28.1 vs 25, artificial graphite 36.0 vs 28.7, LFP CAM 34.8 vs 28.7.
   - New central values [D]: natural graphite 37.5%, artificial graphite/AAM 41.2%, LFP CAM 41.2%. The low case is the statutory rate before the forced-labour duty.
9. Cell share of storage system price: the price-gaps report's 0.6 is a DC-block share.
   - IRS MACR cost table: cells are about 52% of equipment cost [S via Modo].
   - Against the US turnkey price it is about 0.26-0.35: $58-80 against about $225/kWh, which BNEF 2026 gives as "about 3x" China's $75 [D].
   - Use 0.30 for turnkey pass-through. Use 0.5 only if the elasticity is defined on DC-block price.
10. Trusted-vs-China storage gap: the BNEF and Modo figures differ by roughly 2.6x.
   - BNEF 2026: a US-made turnkey system costs 17% more than one with Chinese cells, about $38/kWh [D].
   - Modo/Benchmark: $215 vs $115/kWh, a $100 gap. The basis is unstated, probably DC system.
   - I set central $40/kWh on turnkey, range $30-100.
   - The ITC covers up to $125/kWh of extra non-FEOC cost ($194 with the domestic-content adder), so most of the premium is absorbed while the credit lasts [S].

KEPT, AFTER CHECKING
- 30D/45W ended for vehicles acquired after 2025-09-30.
- Allcott et al.: removing the credits cuts EV registrations by 22%; additionality 28%; credit pass-through $7,024 (range $6,879-8,865).
- No AD/CVD order on Chinese active anode material (USITC negative 2026-03-12).
- IEEPA tariffs ended 2026-02-24; the Section 122 surcharge expired 2026-07-23.
- Non-EV 301 rate is 25% from 2026-01-01.
- Short-run storage elasticity -0.8 [J] and long-run -1.5 [J].
- Border pass-through 0.94 (Gopinath-Neiman). Not re-opened, given the token budget.

STILL WEAK
- No US estimate exists for how battery cost shocks pass through to EV or storage prices. 0.9 is a judgement. Retail figures of 0.14-0.35 are short-run averages across consumer goods, so do not use them for long-run EV prices.
- Every EV elasticity was estimated in subsidy contexts with credits in place. They are applied here to a lower base share with no credits.
- The forced-labour Annex II has not been read for 2504.10, 3801.10 or 2842.90. Exemption status is inferred from collected rates. The action is also under challenge at the Court of International Trade.
- 232 auto parts on 8507.60.0010: the collected rate of 30.6% shows it is mostly not applied, so 53.4% stays as the high case.
- Storage elasticity has no econometric basis. The long-run anchor (AEO2022) is 4 years old, measured in GW, and driven by thresholds.
- US-made cell premium: the $15-25 source is low quality. CEA's 2024 gap was about $45.
- EV import exposure is small. US EV cells are 96% NMC/NCA, mostly from Korean and Japanese plants in the US. Apply cell tariffs only to the import-exposed share.
- Pending 25 Nov 2026 excess-capacity 301: +20% (10% on Annex A). Scenario only.

Sources:
- https://escholarship.org/uc/item/2j6423ws
- https://ideas.repec.org/a/eee/pubeco/v216y2022ics0047272722001542.html
- https://about.bnef.com/insights/clean-transport/battery-pack-prices-rise-5-to-117-per-kilowatt-hour-as-storage-demand-and-policy-changes-push-up-costs-bloombergnef/
- https://about.bnef.com/insights/commodities/energy-storage-costs-2026/
- https://modoenergy.com/research/feoc-rules-bess-tax-credit-non-feoc-battery-supply
- https://news.metal.com/newscontent/104021517-us-imposes-forced-labor-related-section-301-tariffs-lithium-ion-batteries-and-key-raw-materials-exempt
- https://taxnews.ey.com/news/2026-1607-ustr-finalizes-section-301-forced-labor-tariffs-on-60-economies-additional-tariffs-of-10-percent-or-125-percent-take-effect-24-july-2026
- https://www.hklaw.com/en/insights/publications/2026/07/and-the-tariff-beat-goes-on

## Topic reports (before the check)

---

## Price gaps, pass-through and the model's own price assumptions (2026-12-16)

I did not modify any repo files. Tags: [S] sourced, [D] derived, [J] judgement. URLs are in the parameter table.

### 1. What the model assumes now (battery_chain.yml, graphite_plants.yml)
The `price` field holds China-origin prices with no US duties added (import parity):
- LFP cell: $50/kWh, "China LFP storage cell mid-2026"; CfD strike $64.7/kWh.
- LFP CAM: $8,000/t, with the comment "excludes US duties"; strike $11.7k.
- NMC CAM: $25,000/t (NCM622 China DDP, Benchmark Q3 2026).
- pCAM: $13,000/t; strike $15.7k.
- Lithium carbonate: $15,000/t.
- AAM: $4,000/t (China DDP), with scenarios of $6k (protected) and $8k.

### 2. Inconsistencies to fix before adding tariffs
1. **US buyers do not pay these prices.** The model sells at the China-origin price, but research/current_law.md §6 lists current Chinese duties:
   - non-EV Li-ion cells: about 25% + 12.5% + 3.4% = 40.9%;
   - EV cells: probably 25% (301) + 25% (232) + 3.4% = 53.4%;
   - graphite: 25%, plus 12.5% that is not verified;
   - no AD/CVD on AAM (USITC negative, Mar 2026).
   A Chinese LFP storage cell therefore lands at about $50 × 1.41 + ~$3–4 freight ≈ **$74/kWh** [D], well above the $64.7 strike. The CfD gap is right as a social cost, but the market-price gap is overstated. A tariff instrument needs two separate prices: `price_social` (import parity, which the graphite spec §6 already uses) and `price_market` = parity × (1 + τ·ρ_border).
2. **The China cell price may be high.** BNEF's lowest observed LFP storage cell was $36/kWh (Dec 2025), and Teneo put tier-1 Chinese LFP cells near $45/kWh in 2025. $50 is defensible for mid-2026, after lithium rose and China's VAT rebate was removed (cathodes Apr 2026; batteries Jan 2027), but the low end should be about $40.
3. **The cell var_cost cites CEA's $123.9 vs $78.7/kWh.** That is 2024-cycle data whose China figure is all-in. Today's China cell is about $45–50, so the US–China gap ($62 var_cost vs $50 price) is probably understated, not overstated. More recent figures: Energy-Solutions puts the US ramp cost at about $84/kWh all-in, and the qualified-cell premium at $15–25/kWh over Chinese cells.
4. **Lithium at $15k/t is high for late 2026.** GFEX was about CNY 90k/t on 17–20 Nov 2026, roughly $12.6k including VAT and about $11.2k without it [D]. Platts CIF N. Asia was $13.6k in Dec 2025, and CEA says about $20/kg in Q2–Q3 2026, which conflicts. Suggest central $13k, range $10k–20k.
5. **LFP CAM.** Chinese LFP CAM is $5–7/kg (Korea Herald 2026). $8k including freight is at the top of that range, which is OK.
6. **There is no NMC cell plant,** so the NMC cell price gap enters only through Korean/Japanese offtake premiums. Any tariff on Chinese NMC cells needs an NMC cell price: BNEF puts the average NMC pack at $128 vs $81/kWh for LFP.
7. **No source found for the Korean NMC CAM price premium** (gap). The CAMN_ALLY_JV `var_cost_mult` of 0.97 is unverified.

### 3. Pass-through evidence
- **Border (duty-inclusive import price):** close to complete.
  - 2018–19: Amiti–Redding–Weinstein and Fajgelbaum et al. found complete pass-through; Gopinath–Neiman estimate 80%.
  - 2025: 94% (Gopinath–Neiman, NBER w34620; 92% in the JEP version) and about 100% (Richmond Fed WP 26-08).
  - Central ρ_border = 0.94.
- **Retail:** 14–20% after 6 months (Cavallo et al., NBER w34496), about 25% after a year (VoxEU column), and at least 30% for China goods by Dec 2025 (Fed note, Mar 2026). This is the right number for EVs, where the battery is roughly 15–20% of the vehicle price [D], but not for storage.
- **Storage (B2B, cell-heavy):** CEA estimated that the 17.5 pp 301 step (10.9%→28.4%) raises integrator costs 11–16%, i.e. 0.63–0.91 of the tariff per unit cost [D]. Wood Mackenzie estimated 6.1% (about 0.35) [D]. Both forecasts date from 2024.
- **FEOC/domestic-content premium (storage system):** US-made $215 vs China $115/kWh, a $100/kWh premium before tariffs (Modo, 17 Nov 2026). The 30% ITC covers up to $125/kWh, or $194 with the domestic-content adder. The premium is therefore absorbed while the ITC lasts, which keeps storage demand response small until the credit phases down.
- **Demand elasticities:**
  - EV: −3.3 for low- and middle-income California buyers, with about 100% subsidy pass-through (Muehlegger–Rapson); Archsmith et al. assume −2.0. Central −2.0 [J].
  - Storage: no peer-reviewed estimate found. CEA says the demand effect is "limited". Central −0.8 [J].

### 4. Suggested wiring
```
P_market = P_china × (1 + τ·ρ_border) + freight
ΔP_final = s_battery × (P_market − P_baseline_market)
ΔGWh     = GWh_0 × ε × ΔP_final / P_final
```
Here s_battery is the battery's share of the final good's price: about 0.17 for EVs, and about 0.6 (the cell/DC-block share) for storage. Avoided emissions use the existing deploy_avoided_mt_per_gwh. Affordability = Σ ΔP_market × GWh_bought (including domestic units, since domestic sellers price up to import parity, as Amiti et al. found in 2019) + ΔP × GWh not deployed / 2 (Harberger triangle).

### Gaps
- Korean/Japanese cell and CAM contract prices.
- A dated 2026 ex-China graphite premium (Benchmark is paywalled; S&P, 3 Dec 2026, calls the premium "permanent").
- Whether the 12.5% forced-labor 301 duty stacks on graphite.
- The status of the 25 Nov 2026 proposed 20% excess-capacity 301 duty.

Files read: C:/Users/LCarey/osi-worktrees/portfolio/config/portfolio/pilot_us/battery_chain.yml, C:/Users/LCarey/osi-worktrees/portfolio/config/portfolio/pilot_us/graphite_plants.yml, C:/Users/LCarey/osi-worktrees/portfolio/docs/portfolio/BATTERY_CHAIN.md, C:/Users/LCarey/osi-worktrees/portfolio/outputs/portfolio/pilot_us/battery_chain/research/current_law.md.

---

EV demand response to battery and vehicle prices (US). Researched 2026-12-16. No repo files were changed.

BASELINE CONTEXT
- P.L. 119-21 s.70502 ends 30D for vehicles acquired after 2025-09-30. s.70503 ends 45W, the commercial and leased credit, on the same date. Source: IRS OBBB FAQ, https://www.irs.gov/newsroom/faqs-for-modification-of-sections-25c-25d-25e-30c-30d-45l-45w-and-179d-under-public-law-119-21-139-stat-72-july-4-2025-commonly-known-as-the-one-big-beautiful-bill-act-obbb [S].
- The model's demand baseline should therefore be post-credit. The elasticities below were estimated while the credits were in place, and the base EV share is now lower.
- Allcott, Kane, Maydanchik, Shapiro and Tintelnot, "Effects of Buy American", Energy Institute WP 350R, revised 2026-03-04 (https://escholarship.org/uc/item/2j6423ws) [S]:
  - Removing all EV credits cuts EV registrations by 22% (about 260k a year; CI 247-272k).
  - Additionality is 28%.
  - Government cost is $26.5k-$36.5k per additional EV.
  - Purchase credits were largely passed through: $7,024 of $7,500, CI $6,879-$8,865.
  - Cox data show October 2025 EV sales 30% below a year earlier, but that figure includes the pull-forward before the deadline.
- Check: a $7,500 increase on a $58.6k vehicle is about 12.8% of price. Multiplied by 0.94 pass-through and an elasticity of -2.6, that gives about -31%. That is the same order as the model's -22% [D].

ELASTICITIES
- Use the aggregate EV-category elasticity for a price shock that hits every EV at once, such as a cell tariff or FEOC cost. Do not use the model-level own-price elasticity, which mostly captures switching between EV brands.
- Allcott et al. 2026 estimates:
  - Aggregate EV elasticity -2.6 [S].
  - Model-level elasticity -5.36, calibrated to Grieco, Murry and Yurukoglu (QJE 2024) [S].
  - Aggregate new-vehicle elasticity -1.1 [S].
- Xing, Leard and Li, JEEM 107 (2021), 102432: -2.8, as cited in Allcott et al. Table 6 [S].
- Muehlegger and Rapson, J Pub Econ 216 (2022), 104752, for low- and middle-income California buyers: -2.1, with buyers capturing 73-85% of the subsidy (https://ideas.repec.org/a/eee/pubeco/v216y2022ics0047272722001542.html) [S].
- I did not retrieve Springel or Cole et al. (AEA P&P 2023) at full text. They are not used.

PACK PRICES AND COST SHARE
- BNEF survey, 2025-12-09 (https://about.bnef.com/insights/clean-transport/lithium-ion-battery-pack-prices-fall-to-108-per-kilowatt-hour/) [S]:
  - Global pack price $108/kWh; BEV packs $99/kWh; China $84/kWh.
  - North America is 44% above China, which implies about $121/kWh [D].
  - Global cell price is $74/kWh (Energy-Storage.news report of BNEF), so cells are about 69% of pack cost [D].
- ICCT ID 746, December 2026 (https://theicct.org/wp-content/uploads/2026/11/ID-746-–-US-LDV-costs_report_final.pdf) [S]:
  - US pack cost $122/kWh in 2026, falling to $92 by 2030.
  - NMC/NCA was 96% of US EV battery deployment in 2025; LFP about 4%, which ICCT links partly to tariffs and the credit sourcing rules.
  - 300-mile packs: car 78 kWh at $124; crossover 89 kWh at $122, about $10,850; SUV 104 kWh; pickup 128 kWh at $118.
  - 45X's $45/kWh is worth about $3,600-$4,500 on an 80-100 kWh pack, if fully passed through.
- Kelley Blue Book / Cox, November 2025 EV average transaction price: $58,638. November 2026: $57,096 (https://www.coxautoinc.com/insights-hub/nov-2025-atp-report/) [S].
- Pack share of EV transaction price: $10,850 / $58,638 = 18.5%. Segment range is about 14-22% [D].

REDUCED FORM [D]
- Formula: %dGWh = e x pt x (dp x kWh / P).
  - e is the elasticity, pt the pass-through, dp the change in pack price per kWh, kWh the pack size, P the vehicle price.
- Central inputs: e = -2.6, pt = 0.9, kWh = 89, P = $58.6k.
- Result: each +$1/kWh on the pack cuts EV GWh demand by about 0.36%. Low case -0.14% (e -1.5, pt 0.6); high case -0.55% (e -3.3, pt 1.0, 104 kWh).
- Equivalent elasticity of GWh to pack price, at $121/kWh: about -0.43 (range -0.17 to -0.67).
- Worked example: a cell tariff that adds $10/kWh at the pack lowers EV GWh by about 3.6%.
- Caveats:
  - This covers the extensive margin only. Automakers may also shrink packs or move to PHEVs and hybrids; leave pack size fixed, or treat any shrink as a judgement add-on.
  - Pass-through of a cost shock is a judgement anchored on credit pass-through. No US estimate exists for battery cost pass-through.

MEDIUM AND HEAVY DUTY
- I found no US econometric elasticity.
- A system-dynamics model (arXiv 2610.41042, preprint, Australia) gives -0.17 to -0.45 for zero-emission truck sales with respect to purchase price [S, weak].
- ICCT (2026-07-27, https://theicct.org/californias-new-incentive-program-could-cause-battery-electric-tractor-truck-sales-to-skyrocket-jul26/) [S]:
  - A battery-electric tractor costs about 2.4 times a diesel.
  - 3-year TCO is 98% above diesel without incentives.
  - More than $330k of incentives would be needed for TCO parity.
  - Stacked CFR and HVIP incentives would lift California Class 8 zero-emission share from 9% to about 41% in 2026.
- Truck demand is driven by TCO and regulation. Use a separate, lower elasticity (central -0.5) and note that the pack is a larger share of truck price [J].

ANSWERS TO THE TASK'S THREE QUESTIONS
- Use e = -2.6 aggregate (range -1.5 to -3.3).
- Use pass-through 0.9 (0.6-1.0).
- Apply the pack-price change to the import-exposed share only.
- Base pack price $121/kWh; kWh/P ratio 0.0015.
- Affordability: buyers pay pt x dp x kWh on each EV still sold. At +$10/kWh that is about $800 per vehicle; consumer surplus loss on top is about half of the forgone units times that amount (Harberger triangle) [D].

---

## US measures on the Chinese battery supply chain, December 2026, by stage

Most of this was already researched and checked against the statute on 2026-12-11/12. The work is in `C:/Users/LCarey/osi-worktrees/portfolio/outputs/portfolio/pilot_us/battery_chain/research/current_law.md` (with `current_law_45x_schedule.csv` and `current_law_verification.csv`). The 45X, 48E and 30D numbers below come from that file, which read the enrolled P.L. 119-21 text. I added observed collected duty rates from the TRI goods data and two web checks.

**Tariffs: what is in force on 2026-12-04**
- **Section 301 on China, four-year-review increases** (89 FR 76581, https://www.federalregister.gov/d/2024-21217). EV lithium-ion batteries 25% from 2024-09-27. Non-EV lithium-ion batteries 25% from 2026-01-01, up from 7.5%. Battery parts 25% (2024). Natural graphite and permanent magnets 25% from 2026-01-01. Other critical minerals 25% (2024). USTR continued these actions on 2026-10-07. The 178 exclusions run to 2027-01-09. [S]
- **IEEPA tariffs are gone.** The Supreme Court struck them down in *Learning Resources v. Trump* (2026-02-20). EO 14389 followed, and collection stopped for entries from 2026-02-24 (https://www.federalregister.gov/d/2026-03832). Until then China paid 10% fentanyl plus 10% reciprocal. A Section 122 surcharge of 10% then ran from 2026-02-24 to 2026-07-23 and has expired. [S]
- **Section 301 forced-labour action** (from 2026-07-24, https://www.federalregister.gov/d/2026-15181). China pays 12.5% on top of existing duties. It exempts goods under Section 232 and an Annex II list. A trade-press source (SMM, July 2026) says 8507.60 lithium-ion batteries, lithium carbonate (2836.91) and lithium hydroxide (2825.20) are exempt. Whether natural graphite is exempt is not verified. The action is under challenge at the Court of International Trade (heard 2026-09-30). [S, press]
- **Section 232 auto parts** lists 8507.60 at 25% (15% for deal partners). Collected data show it is not applied to most Chinese lithium-ion entries. [S/D]
- **Section 232 critical minerals** (Proclamation 11001, 2026-01-14) imposed no tariff; it ordered negotiations and floated minimum import prices. I found no tariff after the 180-day window. [S]
- **Pending:** USTR's 25 Nov 2026 Section 301 excess-capacity proposal would add 20% on China (10% on Annex A goods). It is not final. [S]
- **AD/CVD on Chinese active anode material (graphite): no order.** Commerce's final margins were AD 93.5% named / 102.72% China-wide and CVD 66.86%. The USITC voted negative (2-1) on 2026-03-12 (Pub. 5719; 91 FR 16968), so deposits were refunded. Do not model it. [S]
- **Large graphite electrodes** (steel input, not anode) have preliminary duties only: AD 95.61% and CVD 103.49% for China. [S]

**Effective rates on Chinese goods, collected Jun-Aug 2026** (duties / customs value; Census data in the TRI goods file) [D]

| Stage / good | China 2024 | China 2026 |
|---|---|---|
| EV lithium-ion batteries 8507.60.0010 | 10.8% | 30.6% |
| Non-EV 8507.60.0020 | 6.7% | recoded HS10, no 2026 match |
| Battery parts 8507.90 | 28.3% | 37.7% |
| Natural graphite 2504.10 | 0% | 28.1% |
| Artificial graphite 3801.10 | 17.6% | 36.0% |
| Lithium carbonate 2836.91 | 28.7% | 31.1% |
| Lithium hydroxide 2825.20 | 0.5% | 29.6% |
| Lithium-metal phosphates (LFP CAM) 2842.90 | 28.0% | 34.8% |

Trusted suppliers mostly pay 0-10%.

Chinese lithium-ion imports fell from $3.8bn in Jun-Aug 2024 to $0.2bn matched in 2026. Most of that fall is likely the HS10 recode, so use the rate, not the volume.

**Sourcing rules (P.L. 119-21)** [S, statute]
- **45X** (taxable years beginning after 2025-07-04): no credit if the taxpayer is a specified foreign entity or foreign-influenced entity. Components must also pass a material assistance cost ratio (MACR), which rises by year sold:
  - battery components: 60% (2026), 65% (2027), 70% (2028), 80% (2029), 85% (2030+);
  - critical minerals: 0% through 2029, then 25%, 30%, 40%, 50% for 2030-33.
- **Interim MACR guidance:** IRS Notice 2026-15 (2026-02-12). New safe-harbour tables are due by 2026-12-31; none found yet.
- **48E storage** (construction beginning after 2025-12-31): MACR 55%, 60%, 65%, 70%, then 75% from 2030.
- **30D, 25E and 45W** ended for vehicles acquired after 2025-09-30. There is no consumer EV credit.

**Existing tariff work in the repo**
- `C:/Users/LCarey/osi-worktrees/tri`, branch feat/trade-fence-explainer; scripts/28 and the TRI core are on main via PR #347.
  - `scripts/28_build_us_trade_restrictiveness.R` and `R/strategic_position/trade_restrictiveness.R`.
  - `data/processed/outputs/us_trade_restrictiveness_cells.csv`: TRI by tech x stage x supplier group, both collected and statutory. Batteries, China, collected Aug 2026: Refining 42.8, Components 38.7, Assembly 34.3, Extraction 28.2. Trusted: 21.3, 7.2, 9.0, 2.0.
  - `data/processed/outputs/us_trade_restrictiveness_goods.rds`: HS10 x partner duties and values for 2024 and 2026, with 232 and AD/CVD flags.
  - `data/reference/adcvd_orders.csv` (active anode material row: no order).
  - `data/dec4_2026_policy_snapshot.csv`: 56 measures with dates, rates, stacking rules and FR URLs. It also has the DPAS 100%-domestic order on black mass and the PVDF Section 337 case.
  - `data/reference/trade_fence_explainer/ustr_301_excess_capacity_*.csv`.
  - `outputs/trade_fence_explainer/` (WHAT_CHANGED_NOV25.md, data/*.csv, `carbon_tariff/`).
- Fence-tools workbook: `C:/Users/LCarey/OneDrive - RMI/Documents/GitHub/Opportunity_Security_Indices/diagnostics/us_trade_restrictiveness/`.

**Gaps**
- The forced-labour annex has not been read for 2504.10 and 3801.
- The HS10 codes behind the non-EV battery recode have not been found.
- No Section 232 critical-minerals outcome found after July 2026.
- Whether the PFE safe-harbour tables were published in December is unknown.

Sources:
- [USTR forced-labour fact sheet](https://ustr.gov/about/policy-offices/press-office/fact-sheets/2026/july/fact-sheet-ustr-section-301-action-response-failure-60-economies-ban-imports-produced-forced-labor)
- [FR 2026-15181](https://www.federalregister.gov/documents/2026/07/28/2026-15181/notice-of-actions-in-section-301-investigations-of-acts-policies-and-practices-of-various-economies)
- [SMM on the exemptions](https://news.metal.com/newscontent/104021517-us-imposes-forced-labor-related-section-301-tariffs-lithium-ion-batteries-and-key-raw-materials-exempt)
- [Proclamation 11001](https://www.federalregister.gov/documents/full_text/html/2026/01/20/2026-01045.html)
- [USITC Pub. 5719](https://www.usitc.gov/sites/default/files/publications/701_731/pub5719.pdf)
- [P.L. 119-21](https://www.congress.gov/119/plaws/publ21/PLAW-119publ21.pdf)

---

## How US stationary storage deployment responds to battery prices (research as of 2026-12-16; no repo files changed)

**Answer:** set the elasticity of US storage GWh with respect to installed system price at **-0.8 (range -0.3 to -1.5)** for a 1-3 year horizon, and at **-1.5 (range -0.8 to -3.0)** for 2030-35 capacity expansion. No published econometric estimate exists. Searches of LBNL, NREL, EIA and the economics literature found only structural or scenario results. The central value is therefore a judgement [J] bracketed by three derived anchors [D]:

1. **Observed 2025-26: close to 0 in the short run.** US costs rose but deployment held:
   - Lazard's unsubsidized 4-hour LCOS went from $115-254/MWh (2025) to $210-292/MWh (Jul 2026), about +36% at the midpoint, or about +30% with the ITC.
   - BNEF's North American pack price rose 16% to $145/kWh in 2026.
   - Yet utility-scale installs were up 5% in H1 2026 (GWh), and Wood Mackenzie expects 2026 to be flat on 2025's record 47.3 GWh.
   - Caveat: demand moved at the same time (data-center load, ITC safe harbors), so this mostly shows short-run inelasticity, not zero long-run response.
2. **Wood Mackenzie's tariff scenario (Jun 2025): about -0.6 to -1.0.** It forecast a 29% fall in 2026 grid-scale installs against tariff cost increases of 12% to more than 50%. If all of the fall is put on tariffs at a +30-50% cost increase, the elasticity is about -0.6 to -1.0. This is an upper bound because tax-credit risk was bundled into the same forecast.
3. **EIA AEO2022 (2022-08-31): about -3.0 by 2050.** Its Low Renewables Cost case cuts costs about 40% and lifts 2050 battery capacity from 28 GW to 133 GW: ln(133/28)/ln(0.6) ≈ -3.0. This is the long-run, threshold-driven upper tail.
4. **Butters, Dorsey and Gowrisankaran (Econometrica 2025), qualitative support:** in California, a 30% capex subsidy moves 2024 storage from near zero to about 5 GWh. Response is very elastic near the break-even point.

**Converting a cell price change into GWh:** the elasticity with respect to cell price is roughly the system elasticity times the cell share of system price, about -0.8 × 0.30 ≈ **-0.24**.

**Cell share of system cost** [D]:
- **Against a global turnkey price:** about 54%. BNEF 2026 has the 4-hour turnkey system at $108/kWh and LFP cells at $58/kWh.
- **Against a US turnkey price:** about 25-35%, using BNEF's 2025 US 4-hour turnkey price of $219/kWh and delivered cells of $58-80/kWh.
- **Against US all-in project capex:** about 15-20%, using LBNL's co-located battery capex of $412/kWh for 2025.
- **What to use:** use the turnkey share for buyer pass-through. Use the all-in share only if the deployment elasticity is defined on all-in capex.

**Tariff state as of Dec 2026** [S]:
- **Section 301:** the rate on Chinese non-EV lithium-ion batteries rose from 7.5% to 25% on 2026-01-01. Energy-storage.news estimates the total stack on Chinese BESS went from about 37.5% to about 55% that day.
- **IEEPA:** the Supreme Court ruled on 2026-02-20 that IEEPA does not authorize tariffs. A Section 122 tariff of 10% for 150 days followed; I could not confirm what replaced it after it expired, so check before modelling.
- **Graphite anode AD/CVD:** Commerce set final rates of 93.5% AD and 67% CVD, but the ITC voted negative on 2026-03-12, so **no orders were issued**. Set this anode duty to 0 in the base case and keep the rates only as a scenario.
- **FEOC:** the OBBBA material-assistance limits on ITC/45X apply to projects beginning construction on or after 2026-01-01. Anza rates 51% of the 79 BESS products it tracks as high or highest FEOC risk.
- **Domestic premium:** BNEF finds a US-made-battery turnkey system costs 17% more than one with Chinese cells in 2026. ING (Apr 2026) puts the gap at 31% even after 45X.

**Price data conflicts to note:**
- Wood Mackenzie has utility-scale systems at $916/kW in Q2 2026, down 2% year on year. That is about $262/kWh at 3.5 hours [D].
- LBNL's summary text says co-located battery capex "increased to $413/kWh", but slide 69 says it fell from $463/kWh to $412/kWh. Use the slide.
- Anza reports distribution-scale DC systems at about $175/kWh and AC at about $203/kWh in Q1 2026.

**Suggested model use** [J]:
- ΔP_system = tariff × pass-through × cell share × imported share.
- %ΔGWh = ε × %ΔP_system.
- Emissions not avoided: lost GWh × 0.10 Mt/GWh. This is the existing storage value in deployment_emissions.md, and its sign is uncertain.
- Affordability (extra cost to buyers): ΔP × GWh still deployed, plus about ½ × ΔP × ΔGWh of deadweight loss.

### Sources
- BNEF pack price survey, 2026-12-01: https://about.bnef.com/insights/clean-transport/battery-pack-prices-rise-5-to-117-per-kilowatt-hour-as-storage-demand-and-policy-changes-push-up-costs-bloombergnef/
- BNEF energy storage costs 2026 (2026-12-09): https://about.bnef.com/insights/commodities/energy-storage-costs-2026/
- LBNL Utility-Scale Solar 2026 edition: https://eta-publications.lbl.gov/sites/default/files/2026-10/utility_scale_solar_2026_edition_slides.pdf
- Wood Mackenzie Q2 2026 storage monitor (via Solar Power World, 2026-09-22): https://www.solarpowerworldonline.com/2026/09/no-future-quarterly-declines-predicted-for-us-energy-storage-installation-market/
- Wood Mackenzie 2025 installs (Utility Dive): https://www.utilitydive.com/news/forecast-uncertainty-tempers-a-banner-2025-for-us-energy-storage-reports/816236/
- Anza Q1 2026 (Utility Dive, 2026-04-07): https://www.utilitydive.com/news/energy-storage-pricing-anza-woodmac/816857/
- Wood Mackenzie -29% forecast (Jun 2025): https://www.energy-storage.news/us-grid-scale-bess-market-could-shrink-by-almost-a-third-in-2026-wood-mackenzie-says/
- Lazard LCOE+ 2026: https://www.energy-storage.news/lazard-us-utility-scale-energy-storage-lcos-has-increased-since-restrictions-on-chinese-cells-came-into-force/
- Lazard 2025: https://www.energy-storage.news/lazard-says-us-energy-storage-cost-reduction-in-2025-offsets-prior-pandemic-driven-increases/
- EIA AEO2022 battery analysis: https://www.eia.gov/outlooks/aeo/IIF_battery/
- Butters, Dorsey and Gowrisankaran: https://www.econometricsociety.org/doi/10.3982/ECTA20411
- Morgan Lewis on tariffs and IEEPA (2026-03): https://www.morganlewis.com/pubs/2026/03/tariffs-and-trade-risk-in-energy-storage-projects-2026-and-beyond
- USITC graphite vote: https://www.usitc.gov/press_room/news_release/2026/er0312_68281.htm
- Section 301 stack: https://www.energy-storage.news/?p=93938
- ING (Apr 2026): https://think.ing.com/articles/us-battery-storage-needs-innovation-for-long-term-growth/

### Not checked
- The NREL ReEDS / Standard Scenarios battery-cost sensitivities, because nrel.gov did not resolve (DNS).
- The full Wood Mackenzie, SEIA and Anza reports, which are paywalled; the press figures above are secondary reports of them.
