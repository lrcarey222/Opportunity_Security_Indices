# Current US law and authorities for battery-chain policy (as of 11 December 2026)

Purpose: make the portfolio model's policy options (loan, grant, contract_for_difference, production_incentive, offtake, stockpile, equity, tariff) match current law after the 2025 reconciliation law (P.L. 119-21, "One Big Beautiful Bill Act", enacted 4 July 2025).

Tags: **[S]** sourced (statute text unless marked "snippet" or "press"), **[D]** derived by arithmetic from [S] values, **[J]** judgement.
Statute quotes for P.L. 119-21 were read from the enrolled text (congress.gov PLAW-119publ21.pdf, text extracted locally; accessed 2026-12-11). Items marked "snippet" come only from search-result summaries and were not checked against the primary document.

Companion tables:
- `current_law_authorities.csv`: one row per authority (authority, instrument, status, amount_usd_m, years, constraint, citation).
- `current_law_45x_schedule.csv`: 45X rate, phase-down factor and FEOC material-assistance threshold by year and stage.
- `current_law_existing_caps.csv`: proposed annual caps for an "existing authorities" scenario (low / central / high).

---

## 1. Section 45X advanced manufacturing production credit

### 1.1 Rates (unchanged by P.L. 119-21) [S]
| Component | Credit | Citation |
|---|---|---|
| Battery cell | $35 per kWh of capacity | 26 USC 45X(b)(1)(K)(i) |
| Battery module | $10 per kWh ($45/kWh if module made without cells) | 45X(b)(1)(K)(ii) |
| Electrode active materials (CAM, anode active material incl. coated spherical / synthetic graphite) | 10% of production costs | 45X(b)(1)(J) |
| Applicable critical minerals (lithium carbonate / hydroxide at battery grade; graphite purified to 99.9% C; nickel, cobalt, manganese at specified purities) | 10% of production costs (2.5% for metallurgical coal, newly added) | 45X(b)(1)(M); (c)(6) |

Production costs (TD 10010, 26 CFR 1.45X-4, 89 FR 85798, 28 Oct 2024): may include extraction costs incurred by the producer and acquired raw-material costs (domestic or imported), but not costs of an acquired input that itself earned 45X, and no double counting across taxpayers [S snippet of law-firm summaries of the final rule; Federal Register text not re-read].

### 1.2 Phase-down by year [S]
- **Cells, modules and electrode active materials** (original IRA 45X(b)(3)(A), not changed): 100% through 2029; 75% in 2030; 50% in 2031; 25% in 2032; 0 from 2033.
- **Critical minerals (new)**: P.L. 119-21 sec. 70514(b) replaced the old permanent exemption with a phase-out: 100% through 2030; 75% in 2031; 50% in 2032; 25% in 2033; 0 for minerals produced after 31 Dec 2033. Metallurgical coal ends after 2029; wind components end after 2027.

Effective full-year-equivalents (undiscounted sum of phase factors from first production year) [D]:

| First production year | Cells / modules / CAM / AAM | Critical minerals (lithium chemicals, purified graphite) |
|---|---|---|
| 2026 | 5.5 | 6.5 |
| 2027 | 4.5 | 5.5 |
| 2028 | 3.5 | 4.5 |
| 2029 | 2.5 | 3.5 |
| 2030 | 1.5 | 2.5 |
| 2031 | 0.75 | 1.5 |

The model currently uses cells $35/kWh x 4 full years (equivalent to first production in mid-2027) and materials 10% x 6 years (equivalent to a critical mineral producing from mid-2026). **The 6-year figure is wrong for CAM and anode graphite**: these are electrode active materials and phase down with cells. For plants first producing in 2028, use 3.5 years for cells, CAM and AAM and 4.5 years for lithium chemicals [D]. Better: apply the year-by-year schedule in `current_law_45x_schedule.csv` to each plant's production path.

### 1.3 Prohibited foreign entity (PFE) rules [S]
Applicable to taxable years beginning after 4 July 2025 (calendar-year taxpayers: from 2026).
1. **Taxpayer test** (45X(d)(4) new): no credit if the taxpayer is a *specified foreign entity* (FEOC lists, 1260H Chinese military companies, UFLPA entity list, sec. 154(b) NDAA FY2024 battery list, or a *foreign-controlled entity*: government, national, entity organised or headquartered in China/Russia/Iran/North Korea, or controlled by one) or a *foreign-influenced entity* (SFE can appoint a covered officer; single SFE owns >=25%; SFEs together own >=40%; or >=15% of debt issued to SFEs). The "effective control" prong (payments to an SFE under a contract giving it effective control over production) also bars the credit (7701(a)(51)(D)).
2. **Material assistance test** (45X(c)(1)(C)): a component is not eligible if its *material assistance cost ratio* (MACR = (total direct material costs - PFE direct material costs) / total direct material costs) is below the threshold (7701(a)(52)(C)):

| Sold in | Qualifying battery components (cells, modules, EAM) | Applicable critical minerals |
|---|---|---|
| 2026 | 60% | 0% |
| 2027 | 65% | 0% |
| 2028 | 70% | 0% |
| 2029 | 80% | 0% |
| 2030 | 85% | 25% |
| 2031 | 85% | 30% |
| 2032 | 85% | 40% |
| 2033+ | 85% (credit 0) | 50% |

Treasury must issue mineral-specific thresholds (at least the statutory ones) by 31 Dec 2027 (7701(a)(52)(C)(ii)). For 45X, the licensing/pre-existing-contract carve-out date is moved to products sold before 1 Jan 2027.
3. **Integrated components** (45X(d)(4) as rewritten, components sold in tax years beginning after 31 Dec 2026): a cell-into-module (or EAM-into-cell) integration counts as a sale only if >=65% of the secondary component's direct material costs are US-made primary components.
4. **Transferability**: 45X credits may still be transferred under 6418 but not to a specified foreign entity (6418(g)(5), P.L. 119-21 sec. 70512(h)) [S]. Elective (direct) pay for 45X remains available for 5 years after the facility is placed in service (6417(d)(1)(D), IRA text, not re-read) [S]. Statute of limitations for MACR errors extended to 6 years; new accuracy penalties.

### 1.4 Treasury guidance status [S snippet]
- **Notice 2026-15** (12 Feb 2026; IRB 2026-11): interim MACR rules for 45X/45Y/48E with three safe harbors (Identification using the 2023-25 domestic-content tables; Cost Percentage using assigned percentages; supplier Certification). IP licence agreements with an SFE entered into or modified on/after 4 July 2025 are treated as effective control. 45X producers may rely on it until new safe-harbor tables are published. (irs.gov newsroom; Mayer Brown, Baker Botts, Cravath summaries.)
- New PFE safe-harbor tables are due by 31 Dec 2026; proposed regulations on effective control are pending. I found no evidence either had been published by 11 Dec 2026 (gap).

**Model implication [J]:** a US LFP cell or CAM plant that uses Chinese precursor, CAM, graphite or a Chinese technology licence signed after July 2025 will likely fail 45X from 2027-2030. In the China-cutoff scenarios this is consistent with the model (trusted supply only), but in the *baseline/counterfactual* it means 45X should not be assumed for plants whose committed supply chain is Chinese-licensed (e.g. CATL-licensed LFP).

## 2. Demand-side credits: 30D, 45W, 48C, 48E/45Y storage [S]
- **30D** new clean vehicle credit: terminated for vehicles acquired after 30 Sep 2025 (P.L. 119-21 sec. 70502). **25E** (used) and **45W** (commercial clean vehicles) also end 30 Sep 2025 (secs. 70501, 70503). 30C charging ends for property placed in service after 30 Jun 2026 (sec. 70504).
- **48C**: revoked allocations no longer refill the $10bn pool, so no further rounds (sec. 70515). Components from a 48C-credited facility cannot also claim 45X (45X(d), IRA). Treat as no new grant capacity.
- **48E / 45Y storage**: energy storage technology keeps the ITC; the wind/solar cliff (placed in service after 2027) explicitly does not apply to storage (48E(e)(4)(C)). Phase-down follows the "applicable year" of 2032 (45Y(d)(3), cross-referenced by 48E): full credit for construction beginning through 2033, 75% in 2034, 50% in 2035, 0 thereafter. FEOC: storage that begins construction after 31 Dec 2025 must meet MACR of 55% (2026), 60% (2027), 65% (2028), 70% (2029), 75% (2030+) (7701(a)(52)(B)(ii)); taxpayer may not be an SFE/FIE; 10-year recapture for payments to PFEs (50(a)(4)).
- **25D** (residential, incl. home batteries) ends for expenditures after 31 Dec 2025 (sec. 70506).

**Effect on storage demand [J]:** utility-scale storage demand stays supported to 2033, but the ITC now pulls storage toward non-Chinese cells: a 55-75% MACR is hard to meet with Chinese LFP cells (cells dominate BESS direct material cost). This raises demand for US/allied LFP cells, and the cell stage's "US demand" in the model should keep stationary storage, while EV demand loses 30D support (lower EV-cell demand vs the IEA STEPS path used by the model).

## 3. DOE Loan Programs Office (now Office of Energy Dominance Financing, EDF)
- **Rescissions** (sec. 50402) [S]: unobligated balances of IRA secs. 50141 (Title 17 credit subsidy), 50144 (1706 EIR), 50145 (Tribal), 50151-50153 (transmission), 50161, 50123 rescinded; IRA sec. 50142 (ATVM $3bn and lifting of the $25bn cap) repealed and rescinded.
- **Energy Dominance Financing** (sec. 50403) [S]: 1706 renamed/repurposed for projects that retool/repower energy infrastructure, increase capacity or output, or support firm supply; scope now includes "processing, ... refining ... needed for energy and critical minerals". **$1,000m** new credit subsidy, available through 30 Sep 2028 (<=3% admin); 1706 commitment authority extended to 30 Sep 2028. DOE interim final rule (90 FR, 28 Oct 2025, doc 2025-19675) cites up to $250bn principal of guarantees [S snippet].
- **Title 17 sec. 1703**: FY2026 enacted credit subsidy $150m; FY2027 request $200m (SMR-focused) and would replace all 1703 authority with $30bn (DOE FY2027 Congressional Justification, Vol. 3 EDF) [S].
- **ATVM**: statute (EISA sec. 136) still exists with a **$2,324m unobligated FY2009 credit-subsidy balance**, but DOE states it "does not anticipate originating or underwriting new loans" and the FY2027 request proposes to cancel the balance (FY2027 CJ Vol. 3) [S]. Treat ATVM as unavailable [J].
- DOE expects to obligate ~$36bn of 1706 in FY2026 and ~$70bn in FY2027, mostly power and grid (FY2027 CJ) [S].
- **Cancellations / restructurings**: 22 Jan 2026 DOE said it will restructure, revise or eliminate >$83bn of loans and conditional commitments (~$30bn de-obligated, ~$53bn revised) [S press]. Lithium Americas Thacker Pass ($2.26bn ATVM loan) restructured Oct 2025: DOE gets $0.01 warrants for 5% of LAC and 5% of the LAC-GM JV; $435m first draw; $182m repayment deferral (DOE release; LAC 10-Q Q1 2026) [S]. BlueOval SK ($9.63bn, closed Dec 2024) to be reduced after Ford and SK On dissolved the JV [S snippet]. StarPlus Energy ($7.54bn, Dec 2024): no 2026 change found (gap). Oct 2025 MESC grant cancellations: Ascend Elements $316m, Anovion (synthetic graphite) $117m, American Battery Technology $57.7m, others (press).

## 4. Department of Defense (Department of War)
P.L. 119-21 sec. 20004 (FY2025 money, available until 30 Sep 2029) [S]:
- (a)(40) **$2,000m National Defense Stockpile Transaction Fund** for critical minerals.
- (b) **$3,300m** Industrial Base Fund (10 USC 4817) grants and purchase commitments (whole defense industrial base).
- (c) **$5,000m** Industrial Base Fund investments in critical minerals supply chains.
- (d) **$500m** Office of Strategic Capital credit subsidy supporting up to **$100bn** of direct-loan / guarantee principal for critical minerals and related industries (10 USC 149(e)).
- Sec. 30004: **$1,000m Defense Production Act** Fund, available until 30 Sep 2027.

Deals and purchases (2025-2026):
- MP Materials (Jul 2025): $400m preferred + 10-yr warrants (~15%), 10-yr NdPr price floor $110/kg (paid as quarterly difference = a CfD), 10-yr 100% offtake of 10X magnets, $150m OSC loan [S press / company]. This is the precedent that **CfDs and offtake for critical minerals are possible under existing DoD authority** (DPA Title III / IBF purchase commitments), funded from these pots.
- Trilogy Metals (Oct 2025): 10% stake + 7.5% warrants ($35.6m) [S snippet]. Vulcan Elements (Nov 2025): OSC $620m + Commerce $50m equity [S snippet, figures inconsistent across sources]. Korea Zinc Tennessee smelter JV (Dec 2025): DoW ~40% of JV, CHIPS $210m, OSC conditional loans [S snippet].
- OSC battery-chain: **Sila** $1.4bn conditional loan (Aug 2026) for silicon-carbon anode and a new cell facility in Moses Lake, WA [S press]; Energy Fuels $725m, Sunrise Energy Metals (Australia) $400m, Niron $150m; ~$4.9bn of OSC conditional commitments by Aug 2026 [S snippet].
- DLA stockpile: battery-grade lithium carbonate IDIQ (16,170 t, $300m ceiling) **cancelled 3 Aug 2026** without award; ~$500m cobalt tender cancelled Oct 2025; separate cobalt delivery orders ($451m, 2026-31) and tungsten IDIQs reported; FY2026 stockpile commitments reported ~$2bn [S snippet]. No DLA graphite purchase found (Graphite One has DPA $37.5m (2023) and a DLA R&D award) [S press].

## 5. DFC and EXIM (allied projects)
- **DFC** reauthorized in the FY2026 NDAA (P.L. 119-60) through 2031: maximum contingent liability $205bn (from $60bn); $5bn equity revolving fund; minority stakes up to 40%; high-income countries limited to 10% of MCL and 25% of project cost, but energy and critical minerals are allowed priority sectors there [S snippet of CRS/CGD/Mintz; enrolled text not read]. Usable for allied lithium (Chile, Argentina, Australia) and graphite projects (equity, loans) [J].
- **EXIM**: Supply Chain Resiliency Initiative finances foreign critical-minerals projects sized to US offtake; Make More in America for domestic plants; Project Vault (Feb 2026) $10bn EXIM loan to a ~$12bn private critical-minerals reserve; Australia LOIs $2.2bn (Oct 2025); Graphite One LOIs $670m + $1.4bn (Dec 2025) [S EXIM releases]. **EXIM's charter expires 31 Dec 2026**; I found no enacted reauthorization as of 11 Dec 2026 (gap). Lapse would stop new approvals.

## 6. Trade measures
- **Section 301 (China)** (USTR four-year review final, 89 FR 76581, 18 Sep 2024) [S snippet + SEC filings]: Li-ion EV batteries 25% (from 27 Sep 2024); Li-ion non-EV batteries 25% (from 1 Jan 2026, up from 7.5%); battery parts 25% (2024); natural graphite 25% (1 Jan 2026); other critical minerals 25% (2024); permanent magnets 25% (2026). USTR confirmed the 2018 actions remain in force (Oct 2026).
- **IEEPA tariffs** struck down by the Supreme Court on 20 Feb 2026. They were replaced by a Section 122 surcharge, then (from 24 Jul 2026) by a **Section 301 "forced-labor" duty of 12.5% on China** that stacks with the existing 301 rates [S snippet: HK TID circular, EY, Holland & Knight]. A further Section 301 excess-capacity action proposed on 25 Nov 2026 (20% for China) is not final.
- **Section 232 processed critical minerals**: Proclamation 11001 (14 Jan 2026; 91 FR, 20 Jan 2026) imposed **no tariffs**; it ordered 180-day negotiations with fallback tariffs or minimum import prices [S]. Outcome after the July 2026 report not found (gap).
- **AD/CVD on active anode material from China**: Commerce final (Feb 2026) AD 93.5% (named) / 102.72% (China-wide), CVD ~66.8%; scope excluded AAM inside Li-ion battery products. **USITC voted negative (Mar 2026), so no orders were issued** (USITC Pub. 5719) [S]. The model must not assume AD/CVD on Chinese graphite anode.
- Combined current tariff on Chinese AAM/natural graphite ~25% + 12.5% + MFN [D]; on Chinese Li-ion cells ~25% + 12.5% + 3.4% MFN [D]. Section 232 auto-parts coverage of EV batteries not checked (gap).

## 7. Mapping to the model's instruments

| Model instrument | Existing authority (no new law) | Key limit | Treat as |
|---|---|---|---|
| production_incentive | 45X (cells, EAM, critical minerals); 48E storage (demand) | Phase-down + FEOC MACR; uncapped | **Existing, uncapped counterfactual** (not a budget line) |
| loan | DOE EDF/1706 ($1bn subsidy to FY2028), DOE 1703 ($150m FY26), OSC ($500m subsidy, $100bn principal to FY2029), DPA Title III loans, DFC/EXIM (allied) | Subsidy budgets; DOE priorities; EXIM charter | **Existing**, cap on budget-scored subsidy |
| grant | DPA Title III, IBF ($3.3bn + part of $5bn) | Defense nexus; 48C closed; DOE MESC being cut | **Existing (DoD only)**, small |
| contract_for_difference | DPA Title III purchase commitments / price guarantees; IBF (MP Materials $110/kg NdPr floor) | Defense nexus + presidential DPA determination; funded from IBF/DPA pots; no precedent for cells | **Existing for materials (lithium, graphite, CAM precursors)** within the DoD pots; **new authority for cells** and for any large commercial-volume programme [J] |
| offtake | DPA/IBF purchase commitments; EXIM SCRI (allied, financing tied to US offtake); Project Vault (private, EXIM-financed) | DoD offtake is for defense / stockpile use | **Existing** for stockpile/defense volumes; commercial-volume offtake is new authority [J] |
| stockpile | NDS Transaction Fund $2bn to FY2029 (+ annual) | DLA has twice cancelled battery-mineral tenders | **Existing**, capped |
| equity | IBF critical minerals ($5bn), DFC ($5bn revolving equity fund), DOE warrants via loan restructuring | Defense nexus (IBF); DFC country rules | **Existing** |
| tariff | Section 301 (modifiable by USTR), Section 232 (negotiations pending), AD/CVD (needs petition + ITC injury) | AAM AD/CVD failed at ITC | **Existing** (301 and 232); AD/CVD on AAM **not available** under current record |

So the current config's claim that "CfDs need new authority" is too strong for **materials**: DoD has used a CfD-style price floor under existing authority. It holds for cells and for civilian-scale programmes [J].

## 8. Caps for an "existing authorities" scenario (annual, $m)
From `current_law_existing_caps.csv` (budget-scored cost; battery shares are [J]):

| | Low | Central | High |
|---|---|---|---|
| FY2027 | 335 | 793 | 1,480 |
| FY2028 | 235 | 585 | 1,010 |
| FY2029 | 235 | 560 | 935 |
| FY2030+ | ~0 | ~0 | ~0 (absent new appropriations) |

Sub-caps by instrument (central, FY2027): stockpile 100; equity/offtake/CfD (IBF) 400; DPA grants/offtake/CfD 200; loans (OSC 60 + EDF 25 + 1703 8 of subsidy). 45X sits outside the budget as an uncapped entitlement. DFC/EXIM add allied loan capacity whose budget cost is near zero (fee-covered) but which is capped by exposure ceilings and EXIM's reauthorization.

## 9. Caveats
- Battery shares of multi-sector DoD/DOE pots are judgements; DoD does not publish allocations by mineral. Remaining unobligated balances at end-2026 are not public; the IBF "one third committed" is a judgement.
- Several 2026 items (Project Vault, OSC commitments, Vulcan, BlueOval SK reduction, DLA tenders, DFC reauthorization terms, the 12.5% 301 duty) rest on press or search snippets, not primary documents.
- 48E's "applicable year" cross-reference to 45Y(d)(3) and the 6417/6418 clause numbering rely on IRA text not re-read here.

## Sources (accessed 2026-12-11)
- P.L. 119-21 enrolled text: https://www.congress.gov/119/plaws/publ21/PLAW-119publ21.pdf (secs. 20004, 30004, 50402, 50403, 70501-70506, 70512-70515)
- IRS, Notice 2026-15 release: https://www.irs.gov/newsroom/treasury-irs-provide-guidance-for-certain-energy-tax-credits-regarding-material-assistance-provided-by-prohibited-foreign-entities-under-the-one-big-beautiful-bill ; IRB 2026-11: https://www.irs.gov/irb/2026-11_IRB ; Mayer Brown summary: https://www.mayerbrown.com/en/insights/publications/2026/02/irs-issues-interim-guidance-on-material-assistance-from-a-prohibited-foreign-entity
- 45X final regulations (TD 10010): https://govinfo.gov/content/pkg/FR-2024-10-28/pdf/2024-24840.pdf
- DOE FY2027 Congressional Justification Vol. 3 (EDF): https://www.energy.gov/documents/doe-fy-2027-volume-3-edf
- DOE EDF interim final rule: https://www.federalregister.gov/documents/2025/10/28/2025-19675/energy-dominance-financing-amendments
- DOE Lithium Americas restructuring: https://www.energy.gov/articles/department-energy-restructures-lithium-americas-deal-protect-taxpayers-and-onshore ; LAC 10-Q Q1 2026: https://www.sec.gov/Archives/edgar/data/0001966983/000119312526222727/lac-20260331.htm
- DOE $83bn loan review (press): https://www.solarpowerworldonline.com/2026/01/doe-cancels-83-billion-in-clean-energy-loans/
- BlueOval SK LPO page: https://www.energy.gov/lpo/blueoval-sk ; StarPlus: https://www.energy.gov/lpo/starplus
- DOE MESC cancellations (press): https://techcrunch.com/2025/10/20/trump-doe-confirms-its-canceling-over-700m-in-manufacturing-grants
- CRS, Office of Strategic Capital: https://www.congress.gov/crs-product/IF13215 ; OSC Sunrise release: https://www.war.gov/News/Releases/Release/Article/4566598/office-of-strategic-capital-signs-400-million-conditional-loan-commitment-with/
- Sila OSC loan (press): https://techcrunch.com/2026/08/10/sila-lands-1-4b-pentagon-loan-as-militaries-demand-more-batteries
- MP Materials deal (analysis): https://fas.org/publication/unpacking-dod-and-mp-partnership/
- DLA lithium tender cancellation (press): https://www.chemanalyst.com/NewsAndDeals/NewsDetails/pentagon-cancels-300-million-lithium-stockpile-tender-43764
- DFC reauthorization: https://www.cgdev.org/blog/dfc-reauthorization-whats-new-and-what-it-means ; https://energyforgrowth.org/article/five-things-to-know-about-dfc-reauthorization/
- EXIM SCRI: https://exim.gov/about/special-initiatives/supply-chain-resiliency-initiative ; Project Vault: https://www.exim.gov/news/week-review-project-vault-and-strategic-critical-mineral-reserve ; EXIM reauthorization (CRS): https://www.everycrsreport.com/reports/IF10017.html
- Section 301 four-year review (summary): https://natlawreview.com/article/ustr-finalizes-new-section-301-tariffs ; forced-labor 301 duty: https://www.tid.gov.hk/en/tradecircular/2026/ci6552026.html ; https://www.hklaw.com/en/insights/publications/2026/07/and-the-tariff-beat-goes-on
- Supreme Court IEEPA ruling (summary): https://www.troutman.com/insights/supreme-court-strikes-down-ieepa-tariffs-trump-responds-with-section-122-global-surcharge/
- Section 232 critical minerals proclamation: https://www.govinfo.gov/content/pkg/FR-2026-01-20/pdf/2026-01045.pdf ; https://www.whitecase.com/insight-alert/president-trump-orders-critical-minerals-trade-negotiations-section-232-action
- AD/CVD active anode material: https://www.usitc.gov/press_room/news_release/2026/er0312_68281.htm ; https://www.usitc.gov/sites/default/files/publications/701_731/pub5719.pdf ; https://www.trade.gov/index.php/final-affirmative-determinations-antidumping-and-countervailing-duty-investigations-active-anode

## Verification

Adversarial check, 2026-12-12. Each key parameter was re-derived from the P.L. 119-21 enrolled text (local copy `_work/dl/pl.txt`, extracted from https://www.congress.gov/119/plaws/publ21/PLAW-119publ21.pdf), the DOE FY2027 CJ Vol. 3 (`_work/dl/edf.txt`), the USTR forced-labor fact sheet (https://ustr.gov/about/policy-offices/press-office/fact-sheets/2026/july/fact-sheet-ustr-section-301-action-response-failure-60-economies-ban-imports-produced-forced-labor, fetched 2026-12-12) and USITC/trade.gov search results (accessed 2026-12-12). Row-by-row results are in `current_law_verification.csv`.

| Parameter | Verdict | Note / corrected value |
|---|---|---|
| 45X cell $35/kWh, 100% to 2029, 75/50/25%, 0 from 2033 | confirmed [S] | (b)(3)(A) unchanged and keyed to year **sold**. Citation slips: cell is 45X(b)(1)(K), module is (b)(1)(L), not (K)(ii). |
| 45X EAM 10%, same phase-down as cells | confirmed [S] | The new (b)(3)(C) covers only critical minerals, so EAM stays on (b)(3)(A). Model graphite either as EAM (coated anode) or as a critical mineral (purified graphite), never both. |
| 45X critical minerals 100% to 2030, 75/50/25%, 0 from 2034 | confirmed [S] | Verbatim 45X(b)(3)(C)(ii); keyed to year **produced**. |
| Full-year equivalents 3.5 / 4.5 (model 4 / 6) | confirmed [D] | Arithmetic correct; config lines 84-87 use 6 and 4. These are upper bounds (no ramp, undiscounted). |
| MACR components 60/65/70/80/85% | confirmed [S] | 7701(a)(52)(C)(i)(IV) verbatim. |
| MACR critical minerals 0% to 2029, 25/30/40/50% | confirmed [S] | 7701(a)(52)(C)(i)(V) verbatim. |
| MACR storage 55/60/65/70/75% | confirmed [S] | 7701(a)(52)(B)(ii) verbatim. |
| 30D / 45W end 30 Sep 2025 | confirmed [S] | Secs 70502, 70503. |
| DOE EDF $1,000m to 30 Sep 2028 | confirmed [S] | 1706(f)(1); commitment authority extended to 2028. |
| ATVM $2,324m | confirmed [S], with a nuance | DOE says it will not originate new loans **because** it proposes the rescission. Under current law the balance stays available until Congress rescinds it, so "unavailable" is a judgement [J]. |
| NDS $2,000m to FY2029 | confirmed [S] | 20004(a)(40). |
| IBF critical minerals $5,000m to FY2029 | confirmed [S] | 20004(c). |
| OSC $500m / $100bn | **corrected** [S] | The file missed sec. 20005(b): a further **$1,000m** of OSC (149(e)) credit subsidy, not limited to critical minerals, with its own $100bn principal ceiling, to 30 Sep 2029. That makes **$1,500m** in total. It matters for cell projects such as Sila, which may not fit "critical minerals and related industries". |
| DPA Fund $1,000m to FY2027 | confirmed [S] | Sec. 30004. |
| Existing-authorities caps | **corrected** [J] | The row sums reproduce, but the IBF row (170/400/650) is 5,000/3 x share and ignores the note's own "one third already committed". Corrected IBF: 111/278/444. Corrected totals (low/central/high): **FY27 276/671/1,274; FY28 176/463/804; FY29 176/438/729**. Add about +17/+33/+67 a year for OSC 20005(b) [J: 5/10/20% battery share]. The NDS row may double-count if the reported ~$2bn of FY2026 stockpile commitments (snippet) used this fund. FY2030+ is not zero: base DPA Title III and NDS appropriations continue. |
| Sec. 301 25% + 12.5% on Chinese batteries and graphite | plausible [S]/[J] | The USTR fact sheet confirms the 10%/12.5% tiers. It does not name China's rate; the 12.5% for China rests on snippets. The action **exempts all articles subject to Section 232** and some supply-constrained raw materials. EV Li-ion batteries (8507.60.0010) appear in the Section 232 auto-parts scope (snippet), so they are likely 25% (301) + 25% (232) + 3.4% MFN, with no 12.5%. Non-EV batteries are likely 25% + 12.5% + 3.4%. For natural graphite, the 25% is confirmed but the 12.5% stack is unverified (annex not read). |
| AD/CVD on Chinese AAM: none in force | confirmed [S] | USITC negative 12 Mar 2026 (2-1), Pub. 5719. Commerce finals were 93.50% / 102.72%. The CVD figure (~66.8%) was not re-checked. |

Other observations:
- In the enrolled text, both the rewritten integrated-components rule (sec. 70514(a)) and the new PFE restriction (sec. 70514(c)(2)) are labelled 45X(d)(4). That is a drafting collision, not an error in the file. The integrated-components rule applies to components sold in tax years beginning after 31 Dec 2026, as the file says.
- Recommendation 6 ("Tariff baseline on Chinese cells and graphite is about 25% + 12.5% + MFN") should split EV and non-EV cells as described above.
