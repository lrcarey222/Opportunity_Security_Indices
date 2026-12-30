# Cost recipes for GDP and supplier jobs (2026-12-22)

The rows used are in `config/portfolio/pilot_us/economy/stage_recipes.csv`, with the corrections below applied. Leftover rows are coded UNALLOCATED: a purchase with no supplier effect.

## Operating costs: research notes

EVIDENCE QUALITY. Only US_LI_CHEM rests on a sourced line-item opex table. The two graphite stages are partly sourced. The splits for cells, CAM and pCAM are mostly judgement: cell foil, separator, electrolyte and can values were fitted to the config's ~$57/kWh materials figure, not read from BatPaC. BatPaC 5/6 cost sheets and ANL 187177 were blocked (403) and I found no public CAM or pCAM opex table. Rows with no low/high have no assessed range.

SUMS (checked by script, rounding under $0.02). NMC cells 73,428,571/GWh = 70m + 60m/(25 x 0.70). LFP cells 63,764,706/GWh = 62m + 15m/(10 x 0.85). CAM NMC 24,333.33 = 23,500 + 20m/24,000. CAM LFP 9,000. pCAM 13,800. Lithium 5,924. GRA_SYN 5,492.06 = 4,500 + 25m/25,200. GRA_NAT 4,865.56 = 4,310 + 15m/27,000.

DECISIONS NEEDED BEFORE USE
1. Direct value added is tiny or negative at the config `price` values. Price minus purchased inputs [D]: NMC cells +26.2m/GWh; LFP cells -5.9m/GWh; CAM NMC +1,675/t; CAM LFP -160/t; pCAM +180/t; lithium +11,018/t (royalties count as value added, sustaining capital excluded); GRA_SYN +328/t; GRA_NAT +184/t. These plants cost more to run than China-parity prices pay. Choose the valuation basis explicitly: market price with a negative operating surplus shown, or the price actually received under the CfD with the support shown separately. Do not present the second as value created at market prices.
2. Non-IO codes. Two special codes besides LABOUR: VALUE_ADDED (royalties) and CAPEX (sustaining capital, closure). They appear only in US_LI_CHEM, because the config's $5,924/t is an all-in figure; DFS cash opex is $4,516/t. Exclude both from the intermediate-input vector. A join on BEA codes must handle all three.
3. Labour uses full config jobs_per_unit / utilisation. The jobs outcome multiplies by realisation_factor 0.75; for consistency either apply 0.75 to labour too (the low values) or drop it in both. If labour is cut, the total no longer matches config unless the difference goes to the residual.
4. NMC cell labour here is $9.6m/GWh; the config comment says ~$5m (60 x $85k / 0.7 = $7.3m, not $5.1m, so that comment's arithmetic does not hold). I offset this with the model-consistent CAM cost (35.2m, not ~40m).

IMPORT CONTENT. Applying BEA's average import share by code will overstate US supplier jobs for these rows; override if possible: nickel/cobalt sulphate (81% of pCAM cost; the US has almost no production per pcam_lfp.md) sits in 325180, a broad code; flake graphite is imported from Mozambique; battery-grade foil, separator, electrolyte and crucibles are probably largely imported [J].

BEA CODES. All codes were checked against the 2017 detail Use table (BEA AllTablesSUP.zip, Use_SUT_Framework_2017_DET.xlsx, https://apps.bea.gov/industry/iTables%20Static%20Files/AllTablesSUP.zip). Exact labels there: aluminium products 33131B, non-life insurance 5241XX, other mining support 21311A. Assignment of each input to a code is my judgement. Weakest: cell cans (332430; 332119 is an alternative), binder mix (325211), crucibles plus packing coke (335991; packing coke itself is 324110/324190), residual overheads (550000; could be spread over 541 and 561).

SOURCES
[L1] South West Arkansas NI 43-101 DFS, 14 Oct 2025, Tables 21-18 to 21-21, sections 21.4 and 22: https://www.standardlithium.com/_resources/reports/South-West-Arkansas-NI-43-101-DFS.pdf. Table 21-18 labels and values are displaced in the extracted PDF text; I realigned them and the rows reproduce the fixed ($1,690.95) and variable ($2,825.10) subtotals. Loaded pay $112k [D] = $9.5m/yr / 85 plant staff, all burden included; applied to every other stage as [J].
[L2] BLS QCEW 2025 annual, US private, average pay excluding benefits: NAICS 33591 $97,272; 325180 $123,381; 335991 $87,799: https://data.bls.gov/cew/data/api/2025/a/industry/33591.csv (same path for the others).
[L3] BLS ECEC June 2026, wages 70.0% of compensation, all private industry, not manufacturing (search snippet): https://www.bls.gov/news.release/ecec.nr0.htm
[E1] EIA Electric Power Monthly Table 5.3, industrial 9.14c/kWh, Jan-Sep 2026: https://www.eia.gov/electricity/monthly/epm_table_grapher.php?t=epmt_5_3
[E2] EIA industrial gas price, simple mean Jan-Sep 2026 $5.12/Mcf / 1.038 = $4.93/MMBtu: https://www.eia.gov/dnav/ng/hist/n3035us3m.htm
[B1] BatPaC 4 update summary (NHTSA-hosted, Oct 2020), default prices: Cu foil $1.20/m2, Al foil $0.30/m2, separator $1.10/m2, electrolyte $15/L. Much higher than used here; dated.
[B2] Fastmarkets, 60 kWh Model 3 masses (search snippet, not opened): https://fastmarkets.com/?p=67964
[B3] SMM electrolyte prices, late Sep 2026 (search snippet): https://news.metal.com/newscontent/104144127-electrolyte-prices-rose-at-end-september-with-peak-season-expectations-supporting-the-market-outlook
[B4] SMM 280 Ah LFP cell cost structure, Jan 2024: https://news.metal.com/newscontent/102640078-detailed-breakdown-of-the-cost-composition-of-280ah-energy-storage-cells-accelerated-iteration-of-300ah+-cells-underway-in-2024
[G1] "Securing the supply of graphite for batteries", arXiv 2503.21521, results section and Fig. 3: US synthetic opex ~$6,000/t (config 5,492), US natural ~$4,300/t [D: 8,400 - 4,100] (config 4,866), coke ~$1,200, packing coke ~$1,000, acids $400, power 6.5c: https://arxiv.org/pdf/2503.21521
[G2] Syrah 45 ktpa DFS (2023): opex ~$3,023/t at $425/t Balama feed (search snippet): https://www.syrahresources.com.au/news/robust-definitive-feasibility-study-results-for-vidalia-45ktpa-aam-facility. The config's $4,310/t is for the existing 11.25 kt plant, while the config plant is 33.75 kt, so GRA_NAT var_cost may be too high.
[G3] NMG updated feasibility study, Mar 2025, Table 1-11: 2,810/t AAM total (micronising 444, purification 1,490, coating 371, finishing 245, G&A 195, sales 64); currency (US$ or C$) and feedstock treatment not confirmed: https://www.sec.gov/Archives/edgar/data/0001649752/000110465925030062/tm2510463d2_ex99-1.htm
Repo inputs: config/portfolio/pilot_us/battery_chain.yml, config/portfolio/pilot_us/graphite_plants.yml, outputs/portfolio/pilot_us/battery_chain/research/pcam_lfp.md, production_emissions.md, data_gaps_2026_12.md. No Rhodium TAF numbers used; no repo file edited.

### Verification

Verdict: usable after corrections, but only lithium rests on a sourced cost table; the cell, CAM and pCAM splits remain mostly judgement.

1. Sums: all eight stages match the config totals to the cent, but by construction, because each has a residual or balancing row.

2. BEA codes: all exist in the 2017 detail Use table. 550000 (head-office services) is a poor home for the residuals; show them as unallocated or spread them. CAM NMC's $2,122/t residual is largely slack in the config var_cost.

3. Large items:
- NMC electrolyte is wrong. The 70.8 kg/60 kWh source is an LFP pack; the NCM-811 pack in the same article has 25.4 kg. Use ~$2.3m/GWh, not $5.5m. The NMC copper and aluminium foil quantities come from the same LFP pack and are probably too high.
- LFP electrolyte should be ~$6.5m/GWh. Separator prices in both cell stages are about 2.5 times current Chinese prices, with no source for the premium.
- Lithium: soda ash is 2.24 t/t in the DFS ($784/t, not $600). Sustaining capital is $122.7m, not $106m, which removes the 'unexplained' $38/t.
- Synthetic graphite packing coke and crucibles ($500/t) are half the source's figure for packing coke alone. At $1,000/t the stage exceeds the config total, so the config var_cost looks low for an Acheson plant.
- Cathode, pCAM, lithium, nickel and cobalt rows reproduce from config or repo-note values. That confirms consistency, not the underlying prices.

4. Labour: every row equals jobs_per_unit / utilisation x $112k, except lithium, which uses the DFS. But $112k is a lithium brine plant wage. Matching-industry pay (QCEW 2025) with the manufacturing benefits share (BLS, wages 66.9% of compensation) gives ~$145k for cells and ~$131k for graphite. That means NMC $12.46m/GWh, LFP $10.26m/GWh, synthetic $2,133/t and natural $1,230/t. For CAM and pCAM $112k is probably low, but I have no clean replacement.

Fit after correction: with the electrolyte and labour changes both applied, the residuals are ~$2.28m/GWh (NMC) and ~$1.91m/GWh (LFP), so config totals still hold. Do not apply the NMC labour change alone; the residual would go negative.

The direct value-added figures in the notes recompute correctly from the original rows, but they must be rerun after these changes. At fixed config totals, higher labour raises value added one for one.

Limits: the corrected electrolyte, foil and separator values are derived from pack teardown masses, Chinese spot prices and my own geometry, with CNY 7.0 per dollar assumed. I found no BatPaC bill of materials and did not re-check the SMM metal prices, the NMG table or the EIA gas price. No repo files were edited.

- [ok] ALL, check 1: row sums: I re-summed all eight stages. NMC cells 73,428,571.43 = 70m + 60m/(25x0.70). LFP cells 63,764,705.88 = 62m + 15m/(10x0.85). CAM NMC 24,333.33 = 23,500 + 20m/24,000. CAM LFP 9,000 = 8,500 + 12m/24,000. pCAM 13,800 = 13,300 + 12m/24,000. Lithium 5,924. GRA_SYN 5,492.06 = 4,500 + 25m/25,200. GRA_NAT 4,865.56 = 4,310 + 15m/27,000. All differences are zero to the cent. The match is by construction: seven stages have a residual row and lithium has a balancing CAPEX row. It is not evidence that the recipes are right.
- [ok] ALL, check 2: BEA codes: Every BEA code used is in the 2017 sheet of Use_SUT_Framework_2017_DET.xlsx, with matching labels. LABOUR, VALUE_ADDED and CAPEX are not BEA codes and need special handling. Two fits are weak; see the 550000 and 332430 rows.
- [implausible] ALL, residual overheads coded 550000: The code exists, but 550000 is 'Management of companies and enterprises', i.e. head-office services. It is a poor fit for a residual of freight, IT, contract services, packaging and config slack. Spread it over professional, administrative, freight and wholesale codes, or report it as unallocated. It is up to 14.6% of cost (GRA_NAT), 13.7% (CAM LFP) and 8.7% (CAM NMC).
- [ok] US_CELLS_NMC, cathode active material (NMC): 1,408 t x $25,000 = $35.2m, using config quantity and price. IDTechEx puts all NMC811 cell materials at about $39-40/kWh for 2025 (search snippet), so $35.2/kWh for cathode alone is high against that, but it follows the config price. The config comment of ~$40m is inconsistent with the config's own quantity x price.
- [corrected] US_CELLS_NMC, electrolyte: The quantity source is misread. In the Fastmarkets article (page opened), the 60 kWh Model 3 Base pack with 70.8 kg is an LFP pack. The NCM-811 pack in the same article (Model 3 LR) has 25.4 kg, or ~0.33 kg/kWh at ~78 kWh [capacity J]. A pouch-cell loading of 1 g/Ah (PMC9879955) gives ~0.27 kg/kWh. Correction [D/J]: ~0.45 kg/kWh including losses and non-cylindrical formats x ~$5/kg = ~$2.3m, range $1.5-3.5m. TrendForce ternary electrolyte, 15 Dec 2026: CNY 30,800/t, ~$3.9/kg if VAT-inclusive at 7.0 [both J].
- [unverified] US_CELLS_NMC, copper foil: The 0.277 kg/kWh guide is also from the LFP pack. My geometry estimate for NMC811 at 6-8 um foil is ~0.17-0.22 kg/kWh including losses [J], so ~$2.7-3.5m at $16/kg. The $16/kg price is plausible: LME ~$11,900/t (18 Dec 2026) plus a CNY 21,200/t 6 um processing fee (TrendForce, 15 Dec 2026) is ~$14.6/kg in China. I found no published NMC quantity.
- [unverified] US_CELLS_NMC, aluminium foil: Same error: 11.2 kg/60 kWh is the LFP pack. Geometry for NMC811 with 12 um foil gives ~0.10-0.12 kg/kWh [J], so ~$0.6m at $5.5/kg.
- [unverified] US_CELLS_NMC, separator: The area is plausible, but $0.36/m2 is about 2.4 times the Chinese coated-film price: CNY 1.205/m2 (TrendForce, 15 Dec 2026) is ~$0.15 ex-VAT at 7.0. At Chinese prices the row would be ~$1.2m. The premium needs a US or Korean price source.
- [unverified] US_CELLS_NMC, cell can, lid, tabs: No source was given and I found none. 332430 (light-gauge cans and boxes) exists; 332119 (metal stamping) is a defensible alternative for deep-drawn cans and lids.
- [corrected] US_CELLS_NMC, labour: The arithmetic holds (60/0.70 x $112k = $9.6m), but the wage comes from an Arkansas lithium brine plant. For the matching industry, QCEW 2025 NAICS 33591 average pay is $97,272 (confirmed). The manufacturing wage share is 66.9% (BLS ECEC Table 4, Sept 2026), not the 70.0% all-private figure used. Loaded pay is therefore ~$145,400, and 60/0.70 x 145,400 = $12.46m. The residual cannot absorb this alone (it would go to -$0.92m); with the electrolyte correction it becomes ~$2.28m.
- [ok] US_CELLS_LFP, cathode active material (LFP): 2,148 t x $8,000 = $17.184m, using config values. SMM's Jan 2024 split put the whole cathode at ~42% of cell cost, which does not contradict this.
- [corrected] US_CELLS_LFP, electrolyte: Fastmarkets LFP packs give 70.8 kg/60 kWh = 1.18 kg/kWh and 78 kg for the BYD Seal, ~0.95 kg/kWh at ~82 kWh [capacity J]. With ~10% loss that is 1.04-1.30, not 1.5. At the recipe's $5.5/kg the row is $5.7-7.1m; central ~$6.5m [D/J]. TrendForce LFP electrolyte was CNY 30,000/t on 15 Dec 2026, down 8.6%, below the September price used. The original value stays inside its own range.
- [ok] US_CELLS_LFP, copper foil: High but plausible. SMM shares (41% of anode x 26% x CNY 0.34/Wh) give ~$4.6/kWh ex-VAT in Jan 2024, or ~$6/kWh at current copper prices [D/J]. The LFP pack quantity of 0.277 kg/kWh plus ~10% loss, at $16/kg, gives ~$4.9m. Central is nearer $5.5m; 0.43 kg/kWh has no source.
- [unverified] US_CELLS_LFP, separator: SMM's 6% share of CNY 0.34/Wh is ~$2.6/kWh ex-VAT (Jan 2024). At the 15 Dec 2026 Chinese coated-film price, 11 m2 costs ~$1.7m. $4.2m needs a large non-China premium that is not sourced. ~$2.5m fits the evidence better [D/J].
- [unverified] US_CELLS_LFP, binder, conductive carbon, solvent: I could not reproduce the note that SMM shares imply ~15% of materials. The two binder shares I read (3% of cathode, 10% of anode) come to ~4% of cell cost, though they exclude conductive carbon and solvent.
- [unverified] US_CELLS_LFP, cell can, lid, tabs: No source was given. The SMM article does not state a casing share.
- [corrected] US_CELLS_LFP, labour: The arithmetic holds (60/0.85 x $112k = $7.906m), but with the matching-industry loaded wage of ~$145,400 it is 60/0.85 x 145,400 = $10.26m. With electrolyte at $6.5m the residual becomes ~$1.91m, so the config total still holds.
- [ok] US_CAM_NMC, NMC precursor (pCAM): 0.969 x $13,000 = $12,597, matching the config quantity and price and the arithmetic in pcam_lfp.md. The price itself is a config assumption.
- [ok] US_CAM_NMC, lithium chemicals: 0.389 x $15,000 = $5,835, consistent with config. The price is volatile: SMM carbonate reached CNY 181,500/t in Jan 2026.
- [implausible] US_CAM_NMC, overheads and business services (residual): $2,122/t is the third-largest row. pcam_lfp.md builds up to only ~$22k/t against the $23.5k var_cost, so ~$1.5k/t is config slack. Do not run it through the input-output tables as purchased services; show it as unallocated.
- [unverified] US_CAM_NMC, labour: The arithmetic holds (7.2/0.80 x 112 = $1,008/t). QCEW 325180 pay is $123,381 before benefits (confirmed), or ~$184k loaded at 66.9%, which would give ~$1,660/t. 325180 is a broad code and may not represent CAM plants, so I give no correction, but $112k is probably low. The same applies to CAM LFP ($840) and pCAM ($980), where the arithmetic also holds.
- [ok] US_CAM_LFP, lithium chemicals: 0.236 x $15,000 = $3,540, consistent with config. The other rows follow the ICL route, which uses ~0.27 t/t and would give $4,050. The recipe mixes two process designs.
- [unverified] US_CAM_LFP, phosphoric acid (purified): The quantity matches the repo note (25 kt per 30 kt). 0.833 t/t against a stoichiometric 0.62 t of pure H3PO4 fits ~75% acid. The $1,400/t price has no source. 325310 is the right family, as phosphoric acid sits in phosphatic fertiliser. Acid plus iron comes to $1,647/t against ~$2,400/t of iron phosphate in the config build-up, so ~$750/t has moved into the residual.
- [ok] US_PCAM, nickel sulphate: I reproduced the shares: 61,962 + 22,010 + 1,388 = CNY 85,360, so 72.6 / 25.8 / 1.6%, x $11,200 = $8,130. Metals of CNY 85,360 ex-VAT at ~7.07 come to ~$10.7k, matching config. I did not re-open the 27 Nov 2026 SMM price.
- [ok] US_PCAM, cobalt sulphate: 25.8% x $11,200, same reproduction. The SMM cobalt sulphate price comes from the repo note and I did not independently confirm it.
- [ok] US_PCAM, caustic soda: Stoichiometry is ~0.87 t NaOH per t of hydroxide, so 0.9 fits. The $500/t price is judgement.
- [ok] US_LI_CHEM, DFS Table 21-18 lines (labour, power, maintenance, wellfield, subsurface, G&A, other): I downloaded the DFS and read Table 21-18. All lines match: labour 429.91, power 541.41, reagents 2,155.88, G&A 420.08, fixed 1,690.95, variable 2,825.10, total 4,516.05. Labour of $534.44/t is ~107 people at $112k, against 85 plant + 21 G&A staff. Config 5 jobs/kt at 85% utilisation gives $659/t, the stated high.
- [corrected] US_LI_CHEM, reagents: soda ash: DFS Table 17-3 gives annual use of 50,380 t. Divided by 22,500 t that is 2.24 t/t, not 1.7. At the recipe's $350/t [J] this is $784/t.
- [corrected] US_LI_CHEM, reagents: CO2: DFS Table 17-3: 2,180 t/yr = 0.097 t/t. The $60/t row implies ~$620 per t of CO2. At ~$250/t [J] it is ~$24/t.
- [corrected] US_LI_CHEM, reagents: HCl, NaOH and other: Balance to the sourced total: 2,155.88 - 784 - 24 = 1,347.88. DFS quantities per year: 32% HCl 40,560 t, 50% NaOH 15,470 t, H2O2 1,520 t. The coding to 325180 fits.
- [ok] US_LI_CHEM, royalties (not an intermediate input): DFS total cash cost 5,599.51 less 4,516.05 = $1,083.46/t, an 8-cent difference. Treating royalties as value added is right.
- [corrected] US_LI_CHEM, sustaining capital (not an intermediate input): The DFS economic summary uses $122.7m of sustaining capital, not the $106m in the section 21 text. 122.7 / 443.1 kt = $276.9/t. The DFS says sustaining capital is mostly media replacement, so part could arguably be an intermediate input.
- [corrected] US_LI_CHEM, closure and unreconciled part of all-in cost: With sustaining at $122.7m, the unexplained $38/t disappears: (122.7 + 21.0) / 443.1 kt = $324.3/t, which equals 5,923.84 - 5,599.51. Closure alone is $47.4/t.
- [ok] GRA_SYN, needle coke feedstock: Confirmed in arXiv 2503.21521: US petroleum coke feedstock ~$1,200/t of product (~$800 in China). 324190 fits calcined coke.
- [implausible] GRA_SYN, packing coke and graphite crucibles: The only source gives ~$1,000/t for packing coke alone and says crucibles are a further substantial cost. The recipe halves this to fit the config total. $1,000 is a floor for an Acheson plant, and it would push the stage ~$150/t over the config total before any labour change. That suggests var_cost is low for this process, or that a different furnace type must be stated. Packing coke belongs in 324190; only crucibles belong in 335991.
- [ok] GRA_SYN, electricity: 14 MWh x $65 = $910. The 6.5c baseline is confirmed in the paper. It is inconsistent with the 9.14c (EIA Jan-Sep 2026 average, confirmed) used for the cell, CAM and pCAM stages; at that price the row is ~$1,280. The 14 MWh covers graphitisation only.
- [corrected] GRA_SYN, labour: The arithmetic holds (13/0.80 x 112 = $1,820). With the matching industry, QCEW 335991 pay of $87,799 (confirmed) / 0.669 = ~$131,200 loaded, and 13/0.80 x 131.2 = ~$2,133/t. The residual falls to ~$41/t, so nothing is left for overheads.
- [ok] GRA_NAT, flake graphite feedstock (imported): 74,600 t of feed for 45,000 t of anode material, $425/t FOB and $3,023/t opex are all confirmed (Syrah page and search results). 1.658 x $525 = $870. The $100 freight is judgement. arXiv gives ~$1,600/t, so the upside is large. 2123A0 fits; force the import share to ~100%.
- [unverified] GRA_NAT, purification acids and reagents: The only direct figure is $400/t for acids (arXiv 2503.21521, confirmed). The extra $200 is judgement; it may be lime and other reagents.
- [corrected] GRA_NAT, labour: The arithmetic holds (7.5/0.80 x 112 = $1,050). With the 335991 loaded wage of ~$131,200 it is ~$1,230/t. The residual falls from $708 to ~$528/t.

## Capital costs: research notes

HOW TO USE
- Units are USD per t/yr (or per GWh/yr) of NAMEPLATE capacity. Rows other than SHARE sum to capex / capacity: NMC cells 120m, LFP cells 100m, lithium 64,444.44, pCAM 16,000, NMC cathode 24,000, LFP cathode 16,466.67, synthetic graphite 29,955.56, natural graphite 13,179.26.
- Apply equipment_import_share only to rows starting 'Process equipment:', in place of the BEA dom_share. For electrical, controls and building-services equipment, use BEA's own import share (the 'investment' rows of config/portfolio/pilot_us/economy/io_multipliers.csv). All codes used are in that file.
- This is one-off construction spending, so keep it apart from annual operating GDP and jobs.
- Contingency is split pro rata between construction (233230) and process equipment (33329A).

HOW SOLID EACH STAGE IS
1. Lithium is the strongest. The main lines come from the South West Arkansas DFS Table 1-4 (direct $977m, indirect $146m, owner's $166m, contingency $160m). The equipment, bulk and installation split inside the plant is derived from the 2023 PFS equipment-to-total ratio plus judgement.
2. Cells are derived from BatPaC v5 Table 9.6. Process equipment is about 41% of capex including its contingency, against 33-50% implied by Korean trade press for North American plants. The table's text extraction was misaligned; I matched values to steps in order, and they sum to the stated $4.2bn.
3. Natural graphite borrows shares from NMG's Becancour study (Table 1-10) and contingency from Syrah's DFS. The equipment split is mostly judgement.
4. pCAM, NMC cathode, LFP cathode and synthetic graphite are mostly judgement. I found no public capex breakdown for any of them. The LFP building line does have a real floor area behind it (272,000 sq ft in EA-2229).

IMPORT SHARES ARE ALL JUDGEMENT
No source gave a measured import share for a US battery-chain plant. Evidence is qualitative: Korean cell makers take home-built lines abroad, Syrah says China is its only viable source, and Novonix works with the US furnace maker Harper. Run the low-high ranges as a sensitivity.

CAVEATS
- research/jobs.md assumes building, site and installation are 40-50% of capex. Here 233230 rows including contingency are about 33% for cells and 41-44% for cathode, pCAM and graphite. For lithium they are about 36%, or 54% with drilling and pipelines. The 2.0 construction job-years per $m may therefore be slightly high for cells.
- Do not add construction_job_years_per_usd_m to jobs computed from the 233230 rows; that would count the same workers twice.
- BEA's 233230 recipe already buys some electrical and HVAC equipment, so separate rows for these slightly overstate that content.
- Installation labour is coded as construction, although specialist crews for Asian lines are often sent by the vendor.
- Capex excludes working capital and BatPaC launch costs.
- Two sources were read only as search extracts, not in full: the Syrah contingency and equipment statements, and the Novonix-Harper link. The DFS and NMG tables were read through a page-extraction tool, so check them against the filings before publication.
- No Rhodium TAF numbers were used and no repo file was edited.

### Verification

All eight stages sum exactly to config capex / capacity, and every BEA code used is in io_multipliers.csv, in both the intermediate and investment rows. There is no arithmetic error in the totals.

HOW SOLID EACH STAGE IS
- Lithium: the main lines match the DFS table. The pump row is doubtful.
- Cells: process-equipment and building shares reproduce from BatPaC v5. The splits inside building services do not have a source.
- Natural graphite: the NMG and Syrah figures check out. The equipment split is judgement.
- pCAM, NMC cathode, LFP cathode and synthetic graphite: mostly judgement. I found no public project breakdown to test them.
- Import shares: none is backed by a measured figure. Report GDP and jobs over the low-high range, not only the central value.

MAIN PROBLEMS
1. Lithium pumps and wellhead equipment ($2,802/t, $63m). The 2023 PFS Table 21-3 puts replacement of the submersible pumps at $9.1m per event, about $405/t. The other ~$54m has to be surface equipment, and nothing supports that size. Move the excess to drilling (213111) or wellhead equipment (333130), keeping the stage total.
2. pCAM reactors look low and general equipment high. A 2026 NMC811 techno-economic study (White Rose eprint 241343, integrated pCAM + cathode) puts the precipitator at about 60% of equipment cost and the kiln at 27%. The recipe puts reactors at 39% of pCAM equipment. The study's purchased equipment is only 26% of fixed capital ($15.4m of $59.6m) and installation is 57% ($33.8m). So the 33-36% equipment shares for pCAM and cathode may be high and installation low. It is a generic correlation-based model, so treat this as a direction, not a replacement.
3. Owner costs coded 550000 (management of companies) are a poor fit. That code is 100% domestic with high value added, but owner costs include land, permits, insurance, spares and initial fill. The bias is largest for lithium ($166m, 11.5% of capex).
4. Cell transformers and switchgear (4%) are taken from BatPaC's building-systems pool, but BatPaC puts transformers and wiring in the $3,000/m2 building cost. Take them from the 25% construction row instead, which leaves 21% construction and 4 points to return to building systems.
5. Synthetic graphite import share: the stated arithmetic gives 0.47, but the row says 0.45. This is immaterial.

LABOUR
- outcomes.jobs_per_unit covers operating staff, so it cannot test a capex recipe directly. Those jobs at $85-110k loaded are $5.1-6.6m per GWh for cells and roughly $0.4-1.4k per t for materials. They belong in the operating recipes and must not be added here.
- For construction labour I used jobs.md's 3.8 direct job-years per $m of construction spending on the 233230 rows. Direct job-years per $m of total capex: cells 1.26, lithium 1.36 (2.04 with drilling and pipelines), pCAM 1.57, NMC cathode 1.48, LFP cathode 1.52, synthetic 1.67, natural 1.59.
- The config value of 2.0 is therefore about 20-60% higher than the recipes imply, except for lithium with drilling. All values are inside the 0.8-3.5 range. Use one method or the other, never both.

CORRECTION TO THE RECIPE NOTES
The 233230 share for cathode, pCAM and graphite is 39-44%, not 41-44% (NMC cathode is 39.0%, LFP cathode 40.1%).

NOT CHECKED
- The Syrah DFS was seen only as search text of Syrah's own release, and the engineeringnews page returned 403.
- SEC tables were read through a page-extraction tool, not the raw filing.
- No Rhodium TAF numbers were used and no repo file was edited.

- [ok] cells_nmc_us, Stage sum: In $m: 30+4.8+21.6+4.08+17.28+1.44+1.2+8.4+1.2+3.6+1.8+3+8.4+4.8+4.967742+3.432258 = 120.0. Config: $3.0bn / 25 GWh = $120m.
- [ok] cells_lfp_us, Stage sum: In $m: 25+4+18+3.4+14.4+1.2+1+7+1+3+1.5+2.5+7+4+4.139785+2.860215 = 100.0. Config: $1.0bn / 10 GWh = $100m.
- [ok] lithium_us, Stage sum: 16 rows sum to 64,444.44. Config: $1.45bn / 22,500 t = 64,444.44. The well-drilling row absorbs the rounding.
- [ok] pcam_us, Stage sum: 13 rows sum to 16,000. Config: $480m / 30,000 t = 16,000.
- [ok] cathode_us, Stage sum: 12 rows sum to 24,000. Config: $720m / 30,000 t = 24,000.
- [ok] cathode_lfp_us, Stage sum: 13 rows sum to 16,466.67. Config: $494m / 30,000 t = 16,466.67.
- [ok] synthetic_us, Stage sum: 12 rows sum to 29,955.56. Config: $943.6m / 31,500 t = 29,955.56.
- [ok] natural_us, Stage sum: 12 rows sum to 13,179.26. Config: $444.8m / 33,750 t = 13,179.26.
- [ok] all, BEA detail codes exist: All codes used (233230, 2332D0, 213111, 33329A, 333994, 335999, 333920, 33399A, 333415, 332410, 332420, 333914, 334513, 335311, 335313, 541300, 550000) appear in io_multipliers.csv in both the intermediate and investment rows. Fit is judged from the industry definitions; the file has no code titles. Closer codes also in the file: 333993 for packing machinery and 333413 for dust collection and air handling.
- [ok] cells_nmc_us, Buildings, dry-room shell, piping and utilities construction: Largest-12 item ($750m per plant). Reproduced from BatPaC v5 Tables 9.6 and 9.12: cell-only area = 305,700 - 27,000 - 27,000 - 2/3 x 10,000 = 245,033 m2; x $3,000 = $735m; building systems 1,700 x 0.80 = $1,363m; cell equipment $2,186m; total about $4,284m = 17/32/51%. After the 0.82 scaling the building is 14.1%, plus 11% from systems = 25%. The 11% is judgement, and no independent project split was found.
- [ok] cells_nmc_us, Process equipment: mixers, calenders, notching, slitting, stacking, welding, filling: Largest-12 item ($540m per plant). BatPaC items: 200+280+25+25+29+29+30+170+190+14+11+25+7.3 = $1,035m of $2,186m = 47%; x 38% = 18%. Total equipment of 38-42% sits inside the 33-50% implied by Asiae (50-60bn won/GWh equipment vs 120-150bn won total).
- [ok] cells_nmc_us, Process equipment: formation, ageing and test systems: Largest-12 item ($432m per plant). BatPaC $830m / $2,186m = 38%; x 38% = 14.4%. This is the high end: Asiae's 29% of equipment gives 11.0%, or about $13.2m/GWh. 335999 is an acceptable code. Use $13.2m as the low case and move the difference to 33329A.
- [unverified] cells_nmc_us, Electrical equipment: transformers and switchgear (two rows): BatPaC s.9.5.1 puts transformers and wiring in the $3,000/m2 building cost, but the recipe takes this 4% from the building-systems pool. The amount is judgement. The stage total is unaffected.
- [unverified] cells_nmc_us, Building services equipment: HVAC and dehumidification: BatPaC s.9.3.7.1 confirms the contents (ducts, chillers, dry-room air plant) but gives no split. 7 of the 26 points for building systems is judgement and may be low, because dry-room air plant is a main part of that line.
- [unverified] cells_nmc_us, equipment_import_share: The sources are quoted correctly: about 90% localisation of cell equipment in Korea, and more than half of ARRA-era machinery imported from Asia. Neither measures a current US plant. 0.9 is a plausible direction. Keep 0.75-0.97 as a sensitivity.
- [ok] cells_lfp_us, Buildings, dry-room shell, piping and utilities construction: Largest-12 item ($250m per plant). Same BatPaC shares applied to $100m/GWh. BatPaC's baseline is NMC811, so no LFP-specific split was tested. Thunder Said Energy finds no significant LFP vs non-LFP capex difference outside China, which supports using one set of shares.
- [ok] cells_lfp_us, Process equipment: all rows: Same shares as NMC, reproduced from BatPaC. LFP needs more electrode area per kWh, so the coating share is probably slightly low; the size was not tested.
- [ok] lithium_us, Plant buildings, bulk materials, piping and installation: Largest-12 item ($234m). DFS Table 1-4 process areas confirmed: 67+158+109+100+36+79 = 549; less 250, 37.5 and 27.5 = 234. The $250m equipment base reproduces: PFS equipment 268.5 / 742.0 = 36.2%; / (845/1,063 = 0.795) = 45.5%; x 549 = $250m. The PFS made hydroxide and the DFS makes carbonate, so the transfer is approximate.
- [ok] lithium_us, Well drilling and completion: Largest-12 item ($189m). DFS wellfield line of $324m confirmed; PFS wells share 236.8 / 304.4 = 77.8%, giving $252m. The 75% drilling share is judgement and is probably low, given the pump finding below.
- [implausible] lithium_us, Process equipment: well pumps and wellhead surface equipment: $63m has no source. PFS Table 21-3 gives ESP replacement at $9,122,400 per event (every 4 years), about $405/t on 22,500 t. The remaining ~$54m would have to be wellhead surface equipment, which the PFS does not itemise. No firm corrected value for the combined row. Keep about $405/t in 333914 for pumps and move the rest to 213111 or 333130.
- [unverified] lithium_us, Owner and miscellaneous costs: Largest-12 item ($166m). The amount is confirmed in DFS Table 1-4: 166m / 22,500 = 7,378. The code is a poor fit: 550000 treats the whole amount as domestic head-office activity, while owner costs usually include land, permits, insurance, spares and first fill. Split it, or show it as a separate sensitivity.
- [ok] lithium_us, Infrastructure; engineering; field indirects; contingency: DFS Table 1-4 confirmed: infrastructure $104m, indirects $146m (88+58), contingency $160m (12.3% of 1,289), total $1,449m. The 60/40 split of indirects is judgement.
- [unverified] lithium_us, equipment_import_share: No sourcing data found. 0.35 is close to the investment import shares in io_multipliers.csv for 332420 (25%) and 332410 (24%), and below 33399A (60%).
- [unverified] pcam_us, Process equipment: reactors, tanks and vessels: Probably low. An NMC811 techno-economic study (https://eprints.whiterose.ac.uk/id/eprint/241343/) puts the precipitator at about 60% of equipment for an integrated pCAM + cathode plant, against 39% (13/33) of pCAM equipment here. The study may omit ammonia stripping and sulphate recovery, so no corrected value is given.
- [unverified] pcam_us, Installation, piping and field indirects: The same study has installation at $33.8m of $59.6m fixed capital (57%) and purchased equipment at $15.4m (26%). The recipe has 20% installation plus 15% buildings, and 33% equipment. That suggests equipment is high and installation low, but the study is a generic correlation-based estimate.
- [unverified] cathode_us, Installation, piping and field indirects: Largest-12 item ($130m). No source. The techno-economic study cited for pCAM suggests a higher installation share.
- [unverified] cathode_us, Process equipment: roller hearth kilns and dryers: Large item ($122m). The direction is right: in the techno-economic study the kiln is $4.11m of about $6.1m equipment once the precipitator is removed (about 68%), against 47% (17/36) here. The study says its kiln cost is uncertain. 333994 is the right code.
- [unverified] cathode_us, equipment_import_share: No US order data found. 0.8 is judgement.
- [ok] cathode_lfp_us, Buildings and site construction: Reproduced: 272,000 sq ft (EA-2229) x $280 (BatPaC s.9.5.1) = $76.2m / $494.4m = 15.4%. Probably a floor: the EA describes a 35 ft building with a spray-dryer corner and packing tower about 90 ft high, plus a nitrogen plant, substation and cooling towers outside the building.
- [unverified] cathode_lfp_us, Process equipment rows: The EA confirms the equipment types (reaction tanks, ball and jet mills, spray dryers, electrically heated roller hearth kilns, nitrogen plant) and the total cost only. All shares are judgement.
- [unverified] synthetic_us, Buildings and site construction: Largest-12 item ($189m per plant). No Novonix floor area or capex breakdown found. 20% is judgement.
- [unverified] synthetic_us, Process equipment: graphitisation and carbonisation furnaces: Largest-12 item ($170m per plant). Novonix confirms continuous induction furnaces using Harper technology, but no cost was found. 333994 is the right code.
- [unverified] synthetic_us, Installation, piping and field indirects: Largest-12 item ($156m per plant). Judgement; no source found.
- [corrected] synthetic_us, equipment_import_share: The stated arithmetic (18 x 0.25 + 14 x 0.75)/32 = 0.469, not 0.45. The Harper licence is confirmed by Novonix press text, but a technology licence does not prove the furnaces are US-built. The inputs remain judgement.
- [ok] natural_us, NMG and Syrah transfer shares (engineering, owner costs, contingency): NMG Table 1-10 confirmed: EPCM $81.0m, owner's $41.1m, initial fill $2.6m, contingency $105.4m, total $911.3m; so 8.9%, 4.5%, 11.6%, and 10.05% ex-contingency. Syrah's own release gives $539m including $38m contingency = 7.05%.
- [unverified] natural_us, Process equipment rows: NMG process areas plus services = $561.7m / $911.3m = 61.6%, which x 0.55 gives 34%. The 0.55 and the split between machines are judgement. NMG is a Canadian design with a different purification route.
- [unverified] natural_us, equipment_import_share: Fastmarkets confirms Syrah judged Chinese equipment its only practical option on cost, lead time and risk. No percentage was found.
- [unverified] all, Labour consistency: jobs_per_unit is operating staff and cannot validate a capex recipe. Construction cross-check (233230 share x 3.8 direct job-years per $m): cells 1.26, lithium 1.36 (2.04 with drilling and pipelines), pCAM 1.57, NMC cathode 1.48, LFP cathode 1.52, synthetic 1.67, natural 1.59 per $m of capex. The config uses 2.0, so it is higher than the recipes imply but inside its 0.8-3.5 range.
