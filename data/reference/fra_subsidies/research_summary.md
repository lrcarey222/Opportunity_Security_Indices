# France subsidy-value ledger: summary

- File: `fra_awards.csv` has 153 rows. Builder: `tools/build_fra.py`, run with `python -I tools/build_fra.py fra_awards.csv`.
- Amounts are in **full EUR**, not millions.
- Status counts: awarded 108, binding 17, eu_level 11, announced 10, conditional 4, cancelled 3.
- 25 rows have no amount. These are memo rows for awards that were reported but whose amount was not published.

## Face value counted, 2018-2025
"Counted" means status awarded or binding, with an award year of 2025 or earlier.

| Block | Rows | EUR m |
|---|---|---|
| Renewable support from the State budget (CSPE, mainland RE + biomethane, net) | 43 | 25,221 |
| Demand side (EV bonus 2019-25, scrappage premium, leasing social, MaPrimeRénov' CP 2021-24, CITE 2018-19, PTZ) | 23 | 17,879 |
| Nuclear (EDF rights issue 2,654 + buyout ~9,700 at 0% ratio; Sizewell C guarantee 6,000 foreign; SMR AAP1 157.6; Nuward 60) | 8 | 18,572 |
| Clean manufacturing + renewable heat (C3IV residual 2,766; Fonds Chaleur 2019-25 3,592) | 9 | 6,358 |
| Hydrogen (Hy2Tech 2,100; ecosystems 2023 126) | 10 | 2,226 |
| Batteries (ACC 690, Verkor 569, residual 541, CDC Verkor 150) | 6 | 1,950 |
| Critical minerals (C3IV metals 809 + MagREEsource 25; France 2030 metals 288.6; Relance 15; metals fund 500) | 8 | 1,641 |
| R&D budget lines (CEA/IFPEN, partial; to be replaced by IEA RD&D) | 4 | 1,648 |
| Industrial decarbonisation (DECARB-IND 570, BCIAT 490, DECARB-FLASH 22) | 3 | 1,082 |
| **Total** | | **76,577** (ex-R&D 74,929) |

- By instrument: grants 26,216; production payments 25,221; equity 12,854; tax credits 6,135; guarantees 6,000; loans 150.
- Equity (~12.4bn EDF + 0.5bn fund) and the Sizewell guarantee carry roughly 0% subsidy ratios (see `fra_ratios.md`).
- The **domestic subsidy-relevant face value is about EUR 57.7bn** (76.6 total, minus 12.9 equity, minus 6.0 Sizewell guarantee).

**CSPE renewable support by year (EUR m, net):**

| 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|
| 4,439 | 5,275 | 5,995 | 3,176 | −1,776 | −3,207 | 3,986 | 7,333 |

In 2022-23 high wholesale prices made renewable contracts pay money back to the State. CRE puts electric renewables at EUR 5.5bn of receipts over those two years. Onshore wind was −2,317 in 2022 and −3,423 in 2023.

**EV demand:** bonus + scrappage premium + leasing social = EUR 9.35bn over 2018-25. MaPrimeRénov' (budget CP, 2021-24) = EUR 6.0bn.

## Not counted
- **Conditional:** ProLogium EUR 1.5bn grant approved by the EC in Aug 2023 (project delayed to 2029); EPR2 loan up to ~EUR 50bn and the EPR2 CfD (2026); LCM C3IV EUR 59M (2026).
- **Cancelled:** ArcelorMittal Dunkirk DRI EUR 850M (convention Jan 2024, abandoned Jul 2025, never paid); McPhy (liquidated 2025); Carbon (reported abandoned May 2026, verify).
- **eu_level (EUR 1,583M where an amount is known):** EIB Verkor 270; IF K6 Eqiom 153; tidal 51; CEF Biscay 578 and Celtic 530.7. Amounts not published for IF24 ACCEPT/AGATHE and IF25 projects (REC2pCAM, DEMONSTR8, Fos3F, AGeLi). France has received EUR 527M from the Innovation Fund since 2021.

## 2026 items (listed separately)
- **GPID 15-year CCfD-style awards (12 Feb 2026), EUR 1,626M:** Heidelberg 416, Aluminium Dunkerque 360, Vicat 331, Ineos 297, Holcim 170, SOF 31, Eurolysine 21. Counted only as paid under CEEPR.
- **Hydrogen production-support tender (29 Jul 2026), EUR 778M**, 161 MW.
- **CSPE 2026 forecast, EUR 8,726M**, of which RE 7,400 and biomethane 1,327.
- **Announced:** C3IV extension EUR 1.1bn; Fonds Chaleur 2026 EUR 800M budget.
- **Amounts not published:** SMR Temps 2 (Jimmy, Calogena); ArcelorMittal EAF aid contract (Apr 2026); gigafactory excise cut.

## Notes only (excluded)
- **Bouclier tarifaire (via CSPE):**

  | Year | EUR m | Detail |
  |---|---|---|
  | 2021 | 340 | gas |
  | 2022 | 3,981 | electricity 826, gas 3,155 |
  | 2023 | 21,498 | electricity 20,162, gas 1,336 |
  | 2024 | ~356 | amortisseurs |
  | **Total** | **~26.2bn** | (CRE 2024-139) |

  Excise cuts on electricity, the remise carburant and the chèque énergie are also excluded, but their totals were not compiled.
- **CEE (utility obligation), excluded:** ADVENIR charging, the 2025 leasing social, the coup de pouce EV premium from 1 Jul 2025 (EUR 98M Jul 2025-Jan 2026), and heavy-vehicle and rural-station aid from 2024. Also excluded: the ARENH +20 TWh in 2022 (borne by EDF) and gas cogeneration support (CSPE, EUR 355-730M/yr).
- **ZNI (non-interconnected zones), "transition énergétique" (RE contracts + plants):**

  | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
  |---|---|---|---|---|---|---|
  | 510 | 507 | 566 | 548 | 846 | 1,222 | 1,495 |

  The solidarity mechanism (tariff equalisation, 1.3-1.9bn/yr) is consumer support. Since Aug 2025 ZNI has been financed by an allocated share of the electricity excise. Neither is in the CSV.

## CEEPR overlap (QC)
- **Battery figure:** ACC EUR 690M (IPCEI 2019) and Verkor EUR 569M (2023) are the likely French components of CEEPR's Europe battery figure. ProLogium EUR 1.5bn is likely excluded as conditional. CEEPR's EIB Verkor EUR 360M / 40% is EU-level.
- **Rare-earth figure:** C3IV for Carester/Caremag (~69M derived), Solvay La Rochelle (~27M), MagREEsource (25M), plus France 2030 grants (Caremag 21.6M, MagREEsource ~26.5M with Relance). C3IV across the rare-earth chain totals EUR 180M (Carester, Solvay, LCM, MagREEsource).

## Gaps
- **Per-project amounts:** not published for the Hy2Tech/Hy2Use/Hy2Infra/Hy2Move French awards (check TAM and the EC decisions, e.g. SA.102821), for individual C3IV approvals (only 73 projects / EUR 3.6bn and the metals subset are public), or for Orano/XTC, Tiamat, Holosolis and AESC (AESC: no national aid found).
- **Years missing:** EV bonus 2018 (CAS P791); MaPrimeRénov' 2020 and 2025 (P135); CITE 2020-21; Fonds Chaleur 2018 (2022 is the budget figure); earlier hydrogen-ecosystem waves.
- **Not compiled:** R&D lines beyond a few CEA/IFPEN figures (use IEA RD&D); ANR and ADEME research totals; workforce (France 2030 Compétences et métiers d'avenir); Bpifrance green loans.
- **Derived values (marked in notes):** 2020 bonus and scrappage premium, battery residual, C3IV splits, AAP1 residual, Fonds Chaleur 2019.
- **Out of scope:** CDC loans (outside the State budget) are flagged. Grid infrastructure is financed by TURPE tariffs, not the budget.

## Sources
- **CSPE:** CRE deliberations 2019-172, 2020-177, 2021-230, 2022-202, 2023-200, 2024-139, 2025-180, 2026-149 (annexe 3).
- **Budget execution:** Senate execution reports (l21-792, l22-771, l24-743, l25-736) and AN r3011-a18.
- **Tax expenditures:** Voies et moyens tome II, PLF 2026.
- **Government press:** DGE press releases (C3IV 12 Aug 2026; critical metals press kit 1 Sep 2025; rare-earth plan 5 May 2026; GPID 12 Feb 2026; H2 tender 29 Jul 2026; industrial decarbonisation point d'étape Feb 2026); DGEC nuclear presentation (Apr 2026).
- **Companies and others:** EDF/AMF releases; Trésor (Sizewell C); EC/CINEA; EIB. Full URLs are in each row's `source_url`.
