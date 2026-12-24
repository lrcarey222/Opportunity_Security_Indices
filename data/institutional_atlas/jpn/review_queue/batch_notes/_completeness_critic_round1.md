# Completeness critique: Japanese Institutional Atlas (staging and merged copy, read 2026-12-22)

**Scope and basis**
- I edited nothing and did not re-fetch any external source. Findings come from scripted id, reference and amount checks on the files.
- Items marked *lead* are my own knowledge and must be verified before use.
- The batch summaries in my prompt were cut off partway through prog_renewables_grid. For later batches I ran the checks on their files and read the P1 and correction lines in most of their notes, not every note in full.
- A merged copy already exists in `data/institutional_atlas/jpn/` (built 2026-12-22 about 12:06). It has already fixed much of what is wrong in `_staging/`. Unless stated otherwise, findings apply to the merged copy.

**What exists (merged)**

| Type | Count | Note |
|---|---|---|
| Institutions | 51 | all master ids; 4 ai_extracted |
| Authorities | 38 | all master ids; all source_checked |
| Programs | 55 | all 41 IPS ids plus 14 Atlas-minted; snapshots correct on every program; 9 ai_extracted |
| Committees | 32 | 222nd Diet only |
| Legislation / provisions | 81 / 124 | |
| Accounts | 25 | |
| Arrangements | 40 | 24 ai_extracted |
| Sources | 632 | no URL used by two ids |

`_staging/merge_report.md` is stale: it says 85 legislation, 26 accounts and 807 sources.

## 1. Important items missing entirely

### Institutions
- **METI Trade and Economic Security Bureau** (proposed `jp_meti_tesb`). It handles export controls and FEFTA screening. (P1; see 3.1)
- **METI Innovation and Environment Bureau** (proposed `jp_meti_ie`). It handles GX, NEDO/AIST oversight and the Resources Effective Use Act. (P1)
- **Nuclear Reprocessing and Decommissioning Facilitation Organization** (`jp_nuro`). It is the administrator and financier of JPN-REPROCESSING-FUND and is already referenced. (P1)
- **MAFF** (`jp_maff`), referenced by the Joint Crediting Mechanism.
- **Flagged by batches, not created:**
  - Ministry of Internal Affairs and Communications (`jp_mic`): parent of the Administrative Evaluation Bureau and competent minister under the 5G Act.
  - Japan Green Investment Corp. for Carbon Neutrality (`jp_jicn`).
  - Atomic Energy Commission, currently mapped to the Cabinet Office.
  - Council on Customs, Tariff, Foreign Exchange and Other Transactions.
- **Japan Growth Strategy Council.** It appears only in inst_core text about its working groups. Decide whether it needs a record.
- *Leads:* Ministry of Health, Labour and Welfare (the brief covers workforce); Nuclear Damage Compensation and Decommissioning Facilitation Corporation (account JP-SA-ENERGY-NUCLEAR-DAMAGE exists but is unused).

### Authorities
- **Referenced but not created:** Atomic Energy Basic Act, Local Tax Act, Subsidies Act 1955 (see section 2).
- **Organic Acts:**
  - Core: Cabinet, Cabinet Office, NSC, National Government Organization, METI, MOF and SME Agency Acts.
  - Other ministries: MOE, MLIT, MEXT, MOFA, MOD and MIC establishment Acts.
  - Agencies and oversight: NRA, AIST, IAA General Rules, JST, Antimonopoly, Board of Audit, NDL, Policy Evaluation and Local Autonomy Acts.
- **Effect:** 14 institutions have no `institution_authority` row: `jp_atla`, `jp_cas`, `jp_cas_gx`, `jp_cefp`, `jp_csti`, `jp_gx_council`, `jp_jftc`, `jp_jst`, `jp_meti_mib`, `jp_meti_sme`, `jp_mic_aeb`, `jp_mod`, `jp_ndl`, `jp_nss`.
- **Substantive Acts:** Defense Production Base Act 2023 (Act No. 54 of 2023) and the Science, Technology and Innovation Activation Act (the assumed basis of the NEDO and JST funds).
- *Lead:* Gas Business Act, because Gas is an Atlas technology and EGC regulates it.

### Legislation
- **Budgets cited by appropriation rows but not created:** FY2020 supplementary No. 1 and No. 3, and FY2021 supplementary No. 1. The FY2021 and FY2022 initial budgets are also absent. (P1)
- **Enacted Acts cited in other records but with no legislation record:**

| Act | Why it matters |
|---|---|
| **No. 45 of 2024** | Created the strategic production credit gateway in the ICE Act; cited in 5 records. (P1) |
| **No. 70 of 2021** | ICE Act amendment behind the carbon neutrality investment tax. (P1) |
| **No. 12 of 2026** and No. 2 of 2026 | National and local tax reform; eco-car and CN tax changes. (P1) |
| No. 92 of 2026 | Crude-oil waterways; amends the JOGMEC Act; content unread |
| No. 41 of 2026, No. 57 of 2026 | NEDO and IPA Act amendments, pending commencement |
| No. 43 of 2026 | Resources Effective Use Act, partly in force |
| No. 29 of 2020 | DBJ specified investment |
| No. 54 of 2021, No. 60 of 2022, No. 56 of 2024 | Global Warming Act |
| No. 68 of 2022, No. 80 of 2022, No. 64 of 2026, No. 98 of 2026 | Cited in 2 to 8 records each; may be consequential amendments, so check scope first |

- **Nine House of Councillors member bills have no `legislation_committee` row:** three comprehensive economic security bills, three FIT surcharge bills, two gasoline-tax bills and the marine minerals bill. State whether they were never referred or are unread.

### Committees
- **Committees on Rules and Administration (both Houses) are missing.** They have jurisdiction over the Diet Library, so `jp_ndl` has no committee link.
- **Only the 222nd session is recorded**, while bills run from the 196th to the 222nd. Standing-committee continuity was not verified, and special committees are re-established each session.

### Programs
- **Energy and fuel price mitigation subsidies have no program**, although the provisions file holds very large enacted lines:

| Budget | Amount |
|---|---|
| FY2022 supp. No. 1 (fuel) | ¥1.17tn |
| FY2022 supp. No. 2 | ¥6.13tn |
| FY2023 supp. | ¥0.77tn |
| FY2024 supp. | ¥1.35tn |
| FY2025 supp. | ¥0.53tn |

  Decide whether they are in scope and document the choice.
- **Other gaps to decide:** the US-Japan strategic investment facility at JBIC/NEXI (now folded into energy exports, see 4B), the capacity market, and the Joint Crediting Mechanism as a program.

### Arrangements
- **IDs exist in the US or Australian Atlas but have no Japan record** (confirm Japanese participation): IA-PAX-SILICA, CCRM-M5 (IEA Critical Minerals Security Programme), AUS-ARR-CEM, AUS-ARR-MI, AUS-ARR-IPHE, Paris Agreement.
- *Leads:* CPTPP, RCEP, Japan-EU EPA, Japan-UK CEPA.

### Roles and evidence
- **Oversight is nearly empty.** There is one `oversight_body` row and one `evaluator` row, both for EGC. The Australian Atlas has 34 and 6. The Board of Audit, Administrative Evaluation Bureau and audit committees have no program role. (P1)
- **Institutions with no program role:** `jp_aist`, `jp_atla`, `jp_boa`, `jp_cas`, `jp_cefp`, `jp_csti`, `jp_gx_council`, `jp_jftc`, `jp_jica`, `jp_meti_sme`, `jp_mic_aeb`, `jp_mod`, `jp_mof_budget`, `jp_mofa`, `jp_ndl`, `jp_nss`, `jp_sub_municipalities`. Check GX Council and SME Agency first.
- **Evidence covers 16 of 55 programs** and 6 institutions. Board of Audit fund findings are identified in the evidence notes but not extracted.
- **JPN-OFFSHORE-WIND-INDUSTRY-VISION** has no authority and no delivery role. If it is a non-statutory vision, say so explicitly.

## 2. IDs referenced but never created

**Merged copy** (the validation report shows 11 errors; all match this list)

| ID | Where used |
|---|---|
| `jp_maff` | arrangement_institution (1), arrangements YAML |
| `jp_nuro` | institution_program_role (2, JPN-REPROCESSING-FUND) |
| `jp_atomic_energy_basic_act` | program_authority (4: GX-POWER-SUPPLY-ACT, NEXTGEN-REACTOR-RDD, NUMO-DISPOSAL, NUCLEAR-SUPPLY-CHAIN) |
| `jp_subsidies_act_1955` | program_authority (3: FY2021 battery, CEV, EV charging) |
| `jp_local_tax_act` | program_authority (1: ECO-CAR-TAX) |
| `jp-fy2020-ga-supp1-2020` | program_appropriations (1: JETRO) |
| `jp-fy2020-ga-supp3-2021` | program_appropriations (2: Green Innovation Fund, JETRO) |
| `jp-fy2021-ga-supp1-2021` | program_appropriations (2: FY2021 battery, K Program) |

The validator reports the missing budgets only as warnings.

**Staging only** (already remapped in the merged copy; a re-merge must keep the mapping)
- About 20 variant budget ids, such as `jp-budget-fy2025`, `jp-initial-budget-fy2025-2025` and `jp-fy2025-special-account-budget`.
- `JP-FILP-INDUSTRIAL-INVESTMENT` and `JP-FUND-JOGMEC-CRITICAL-MINERALS`.

**Accounts never used by a crosswalk:** JP-SA-ENERGY, JP-SA-ENERGY-NUCLEAR-DAMAGE, JP-SA-FILP-INVESTMENT. The first and third look like parent accounts.

## 3. Cross-batch inconsistencies

1. **Export-control administrator is wrong.** `institution_program_role` names `jp_meti_tpb` (Trade Policy Bureau) as administrator of JPN-FEFTA-EXPORT-CONTROLS. inst_core read METI Organization Order art. 6 and says that bureau does not handle export controls or screening. The rows in auth_energy_trade that use `jp_meti_tpb` need the same check. (P1)
2. **Green Innovation Fund, FY2022 ¥300bn, is probably tied to the wrong budget.**
   - The row cites the special-account supplementary No. 2.
   - The only supply-demand items recorded for that budget are ¥192.1bn and ¥7bn, too small to hold it.
   - The general-account supplementary No. 2 holds large METI lines (¥1,018.9bn and ¥600.0bn). Which one carried it is unconfirmed.
3. **CEV subsidy, FY2024 supplementary has three figures:** ¥110bn (METI search summary), ¥36bn (general account) and ¥186bn (general plus special account). The first two are both rows, so any sum double counts. The same ¥110bn also appears for FY2025.
4. **Post-5G fund, FY2025 initial:** ¥161.7bn (MOF fund list) and ¥11.5bn (special account guidebook) are both rows for the same fund. They probably overlap. Keep one basis.
5. **Critical minerals, supplementary budgets.** The rows are MOF outline policy lines attributed to JOGMEC by inference. The general-account JOGMEC equity items are smaller:

| Budget | Row in atlas | JOGMEC equity item |
|---|---|---|
| FY2024 supp. | ¥92.2bn | ¥67.5bn |
| FY2025 supp. | ¥93.7bn | ¥40.0bn |

6. **GX renewables supply chain:** the rows show ¥61.0bn (FY2025) and ¥49.7bn (FY2026). accounts_budget read ¥66.0bn and ¥56.7bn including the MOE deployment part. The higher values are no longer rows, and the program is not `conflict_flagged`.
7. **Battery plan counts:** 44 (Cabinet Office, 2026-12-04) against 42 (NEDO, March 2026). The dates differ, so keep both with dates.
8. **Conflict flags are under-used.** Only JPN-ECONSEC-MINERALS is flagged. CEV, the semiconductor funds and GX renewables supply chain also qualify.
9. **GX Promotion Organization naming.** The institution record uses its official English name, "GX Acceleration Agency". Authorities, legislation, accounts and the program title use "GX Promotion Organization". Add an alias or standardise.
10. **Account for GX lines is inconsistent.** GX project rows sit under both JP-SA-ENERGY-SUPPLY-DEMAND and its -GX child. JPN-GX-RE-SUPPLY-CHAIN uses both.
11. **Duplicate Acts exist in staging only.** Act Nos. 43/2022, 30/2025, 38/2026 and 87/2021 each have two ids, and the FEFTA 2019 and 2026 records are repeated. The merged copy is clean.
12. **Verification status is uneven.** Several institution records are source_checked although their start dates come from general knowledge (NEDO, JOGMEC, OCCTO, NRA, EGC, JAEA, NUMO, AIST, MOD). JFC and ATLA are ai_extracted for a similar reason.

**No conflict found:** promulgation dates agree between authorities and legislation for every Act recorded in both. GX organisation capital (¥120bn + ¥80bn + ¥45bn) matches its ¥245bn government capital. The nuclear project rows reconcile to the GX item totals.

## 4. program_appropriations rows that are not clean enacted budget lines

There are 133 rows: 111 appropriated, 19 loan_authority and 3 tax expenditure. I found no budget request or announced envelope recorded as an appropriation. The problems are these.

**A. Wrong measure for this table**
- JPN-CN-INVESTMENT-TAX, FY2022 to FY2024 (3 rows): tax credits claimed, not appropriations. The Australian file also keeps tax expenditures here, so either document the exception or move them to `funding`.

**B. Enacted, but the amount is not the program's**

| Rows | Problem |
|---|---|
| JPN-GX-BONDS (7) | Whole GX spending item. It contains the CEV FY2023, Green Innovation Fund FY2023, battery and GX supply-chain rows. Never sum. |
| JPN-EV-CHARGING FY2024, ¥164.0bn | Whole supply-demand item; charging is one named use |
| JPN-CCS-BUSINESS-ACT FY2024 and FY2025 | Whole JOGMEC grant item; the program link is inferred |
| JPN-GI-HYDROGEN (3) | Whole Green Innovation Fund (¥2tn, ¥300bn, ¥456.4bn) used as a placeholder for hydrogen. The other three GI programs show none. |
| JPN-JBIC-NEXI-ENERGY-EXPORTS (all) | JBIC-wide FILP. FY2025 supplementary rows (¥1,940bn, ¥1,875bn, ¥270bn) are for the Japan Strategic Investment Facility. |
| JPN-JFC-SME-FINANCE (all) | JFC-wide, including agriculture. The FY2024 supplementary ¥30bn is for farmers and fishers, so it does not belong. |
| JPN-JOGMEC-MINERALS FILP rows | JOGMEC-wide, shared with oil, gas and hydrogen |
| JPN-ECONSEC-BATTERY FY2024 supp., ¥182.9bn | Shared with electronic components and magnets |
| JPN-NEXTGEN-REACTOR-RDD FY2025 supp., ¥6.02bn | Purpose not stated in the source; attribution inferred |
| JPN-STRATEGIC-BUFFER-LNG FY2024 | Link between fund line and program inferred |

**C. Enactment or amount not confirmed on a budget document**
- FY2021 battery ¥100bn (IPS record only).
- Battery FY2022 ¥331.6bn.
- CEV FY2024 and FY2025, ¥110bn each.
- EV charging FY2025 ¥51bn.
- Green Innovation Fund FY2020 ¥2tn (search summary).
- K Program FY2021 and FY2022, ¥250bn each (Cabinet Office document, not a budget book).

**D. Legal vehicle to check**
- FILP government-guarantee rows cite the special-account budget. *Lead:* guarantee limits may be set in the general account budget's general provisions.

**E. Enacted lines recorded as provisions but absent from this table**
- FY2026 NEDO GX grant in the semiconductor account, ¥387.3bn.
- AIST semiconductor lines, ¥31.8bn and ¥98.8bn.
- NEXI equity FY2025, ¥100bn.
- General-account JOGMEC equity, ¥110bn (FY2022), ¥67.5bn (FY2024) and ¥40bn (FY2025).
- FY2022 critical-goods supply subsidy, ¥450.7bn.
- Semiconductor fund payments for FY2019 to FY2023 appear only as outlays, with no matching appropriation.
- JPN-H2-CFD, JPN-H2-HUB-INFRA, JPN-OIL-STOCKPILE and JPN-NUCLEAR-FUEL have no budget row.

## 5. Highest-priority human-review items

1. **Resolve the 11 referential errors** and create the three missing supplementary budgets (section 2).
2. **Correct the FEFTA export-control administrator** and decide on the two METI bureau ids.
3. **Fix double-counting risk before any fiscal chart is used:** GX-BONDS, CEV FY2024, Post-5G FY2025, and the agency-wide FILP rows. An "agency-wide or parent item" flag would be safer than relying on `limitations` text.
4. **Decide the scope of JPN-JBIC-NEXI-ENERGY-EXPORTS.** Separate the strategic investment facility, or relabel the program.
5. **Confirm the nine METI-only or secondary-sourced amounts in 4C** against MOF budget books. METI returned 403 throughout.
6. **Confirm the Green Innovation Fund's legal basis** (NEDO Act art. 16-3 is inferred) and its FY2020 and FY2022 budget vehicles. It is a benchmark.
7. **Confirm the LTDA, capacity market and revenue cap basis** in the Electricity Business Act and OCCTO rules. The Act does not name them, and LTDA is a benchmark.
8. **Strategic production credit (benchmark):** add Act No. 45 of 2024, check FY2025 and FY2026 changes, and look for certified plans.
9. **Confirm commencement of recent Acts:** JOGMEC No. 94 of 2026 (listed 2027-03-15), FEFTA No. 30 of 2026 (2027-01-04), Electricity Business Act No. 68 of 2026 (last stage 2027-07-23), ESPA No. 38 of 2026 (last stage 2027-12-16). These use e-Gov listed dates.
10. **Add oversight roles and Board of Audit findings** for the GI, Post-5G and ESPA funds.
11. **Review weakly verified layers:** program_instrument (82 of 97 rows ai_extracted), provision_authority (80 of 154), institution_program_role (104 of 314), arrangements (24 of 40).
12. **Confirm the coalition statement in `jp_cabinet`**, which rests on press reports only.

The review queue has 159 items, 41 at priority 1. Its priority 1 list is mostly generic benchmark and interpretation flags. Items 2, 3 and 4 above do not appear there as specific issues and should be added.
