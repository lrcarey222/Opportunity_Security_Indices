# Completeness critique: Australian Institutional Atlas staging (2026-12-21)

I compared the 16 batch folders under `data/institutional_atlas/aus/_staging/` against the brief, using scripted id, reference and coverage checks. I edited no files. The scratch scripts are `<session scratchpad>/crit.py` and `<session scratchpad>/refs.py`.

**What exists:**

| Record type | Count | Notes |
|---|---|---|
| Institutions | 62 | All 61 master ids plus `au_adrp` |
| Authorities | 47 | All master ids |
| Programs | 65 | All 46 IPS ids plus 19 Atlas-minted; every program has the three required snapshot dates |
| Committees | 62 | Parliaments 47 and 48 only |
| Legislation | 62 | |
| Provisions | about 72 | |
| Accounts | 33 unique | |
| Arrangements | 27 | |

- Crosswalk headers match the US files, with `amount_aud` in place of `amount_usd`.
- No `source_id` is used without a row in a sources.csv.
- `merge_report.md` is stale: it covers only 3 batches and shows 0 institutions, authorities and programs.

## 1. Important items missing entirely

### Institutions
- **National Environmental Protection Agency (NEPA).** Created by NEPA Act 2025 (No. 69, 2025), operating since 2026-07-01, and its CEO now holds EPBC functions. Needed for AUS-EPBC-APPROVALS. (P1)
- **NOPSEMA.** It acts as the Offshore Infrastructure Regulator (`au_oir`) and regulates offshore petroleum and greenhouse gas storage. Flagged by inst_energy and auth_reg_trade.
- **Offshore Infrastructure Registrar.** An account exists (AU-SA-OIR) but there is no institution.
- **Statutory offices and departments with no record:**
  - Australian Industry Participation Authority (Australian Jobs Act 2013 Pt 7), needed for AUS-AIP-PLANS.
  - Health department (administers the ARPANS Act).
  - Education department (portfolio for the ARC; Australia's Economic Accelerator).
- **Historical body for the 2021-01-01 snapshot:** Energy Security Board (abolished about 2023). Status unverified.
- **Non-government delivery bodies** (no institution type fits; record as an open question, not as a record):
  - Industry Capability Network (AIP plans).
  - Standards Australia (AS/NZS 4777, relevant to AUS-DER-STANDARDS).

### Authorities
- **Referenced in crosswalks but never created:**
  - `au_customs_act_pt_xva` (Customs Act Part XVA, Tariff Concession Orders), used in prog_trade_security/program_authority.
  - `au_dgr_act_2026` (Domestic Gas Reservation Act 2026), used in prog_transport_fuel/program_authority.
- **Needed by `mandate_authority_ids` or institution_authority rows:**
  - PC Act 1998, TAA 1953, IGT Act 2003 and ARC Act 2001 (inst_core).
  - Austrade Act 1985, ABF Act 2015, Auditor-General Act 1997, Parliamentary Service Act Pt 7 Div 2 (PBO) and JSA Act 2022 (inst_finance_security).
  - Public Service Act 1999 s 65 order establishing the ASA (C2023G00621).
  - NEPA Act 2025.
  - Federal Financial Relations Act 2009, the legal basis for state co-contributions (copper smelter, Boyne, Bell Bay); it is also cited as a `legislation_id`.
- **Substantive regimes with no authority at all:**
  - National Gas Law (gas market interventions, AEMO gas functions).
  - Offshore Petroleum and Greenhouse Gas Storage Act 2006 (gas, CCS, NOPSEMA; the ADGSM link).
  - Carbon Credits (Carbon Farming Initiative) Act 2011 (ACCUs, which Safeguard crediting relies on).
  - Fuel Tax Act 2006 (fuel tax credits). In scope only if the IPS or ledger treats it as a support measure.
  - Free TAFE Act 2025, cited in AUS-CLEAN-ENERGY-WORKFORCE.

### Legislation since 2021
- **Domestic Gas Reservation Act 2026, Levy Act and Consequential Amendments Act** (Nos 119-121, 2026, assented 2026-12-02). Enacted and central to AUS-GAS-RESERVATION. prog_transport_fuel asked for `au-domestic-gas-reservation-act-2026`. (P1)
- **Treasury Laws Amendment (Energy Price Relief Plan) Act 2022.** Inserted CCA Part IVBB. It is cited inside au_cca_2010 but has no legislation record.
- **Free TAFE Act 2025.**
- **Act No. 58, 2026** (amends ITAA 1997 ss 355-25 and 355-30; RDTI).
- **ARC Amendment (Review Response) Act 2024** (No. 8, 2024) and **Act No. 86, 2026** (PC Act). Both are cited in inst_core history only.
- **Appropriation Acts:**
  - Nos 1/2 for 2021-22, 2022-23 (March and October budgets) and 2023-24 are missing.
  - All Nos 3/4 additional-estimates Acts are missing.
  - Supply Acts (Nos 1/2) 2025-26 (Nos 19-20, 2025) are cited in status_note only.
- **Principal Acts cited as `legislation_id` in program_appropriations but not created:**
  - `au-australian-renewable-energy-agency-act-2011`
  - `au-clean-energy-finance-corporation-act-2012`
  - `au-northern-australia-infrastructure-facility-act-2016`
  - `au-renewable-energy-electricity-act-2000`
  - `au-federal-financial-relations-act-2009`

  Either create stub records or blank the field. They predate 2021.
- **Legislative instruments:** only 2 instrument records exist (both REE amendments). The CIS instrument (F2023L01481), the hydrogen grid-matching instrument (F2026L01000), the CMPTI Regulations amendment (F2025L01509), the 2026 NRFC Investment Mandate and Priority Areas, the 2026 ARENA GFS, the 2023 Safeguard Rules amendments and the 2025 GO Rules appear only inside authorities. That is acceptable if this is the intended convention; confirm.

### Committees
- **46th Parliament (2019-07-02 to 2022-04-11) is absent.** About 14 legislation records have `congress: 46`, including the OEI, Fuel Security, SOCI 2021, NAIF 2021, EFIC 2021 and IISA 2021 bills. The 2021-01-01 snapshot also falls in the 46th Parliament.
  - Only one 46th-Parliament committee id is referenced, `aus46_sen_fadt_leg`, in leg_other/legislation_committee, and it is not created.
  - Legislation_committee rows for all other 46th-Parliament bills are missing.
- **Joint Standing Committee on Trade and Investment Growth (47th and 48th)** is not recorded. It is relevant to trade and critical minerals.
- **No estimates or oversight committee row for** `au_snowy` (Finance portfolio, so likely FPA), `au_aemo`, `au_aemc`, `au_asl`, `au_ecmc` or `au_adrp`.

### Programs (Atlas additions worth considering)
These run beyond the 46 IPS records but fit the brief's "Atlas additions". Each needs sourcing before it is added.
- Industry programs in force at the 2021-01-01 snapshot:
  - Modern Manufacturing Initiative and Supply Chain Resilience Initiative predecessor streams.
  - Entrepreneurs' Programme, the predecessor to the Industry Growth Program.
  - Underwriting New Generation Investments.
  - CCUS Hubs and Technologies.
- Current programs:
  - Critical Minerals Development Program and Australian Critical Minerals R&D Hub (named in the accounts batch AU-DISR-1.3 note but not modelled).
  - International Partnerships in Critical Minerals.
  - Australia's Economic Accelerator.
  - Cooperative Research Centres.
  - ACCU Scheme (formerly the Emissions Reduction Fund).
- Fuel tax credits, if the IPS or ledger treats them as a subsidy.

### International arrangements
Leads only; verify each before adding.
- Australia-UK FTA and Australia-India ECTA (in-force trade agreements with critical-minerals or energy content).
- Japan-Australia EPA.
- Trilateral Partnership for Infrastructure Investment in the Indo-Pacific (Australia-Japan-US; relevant to the AIFFP and EFA).
- Sustainable Critical Minerals Alliance.
- IEA Critical Minerals Security Programme.
- Clean Energy Ministerial and Mission Innovation.
- IPHE (hydrogen).
- Paris Agreement and NDC (the Climate Change Act s 10 targets refer to it).

### Evidence
- **program_evidence covers only AUS-CEFC (5 rows) and AUS-FIRB-SCREENING (2 rows). institution_evidence covers only `au_cefc` and `au_firb`.** The other 63 programs have no evidence row.
- The evidence base itself has little Australian content, so this is partly a source gap. However, `descriptive_audit` (ANAO performance audits, PC inquiries, Climate Change Authority reviews) and `administrative_record` / `statutory_fact` classes are available and unused. anao.gov.au was unreachable, so this needs a human or a second pass.
- The two AUS-CEFC rows citing geddes2018multiple appear in both intl_evidence and prog_clean_energy; dedupe at merge.

### Crosswalk coverage gaps

| Gap | Items |
|---|---|
| Programs with no program_authority | AUS-ASCA, AUS-COPPER-SMELTER-SUPPORT, AUS-ENERGY-INFRASTRUCTURE-COMMISSIONER, AUS-QLD-MANUFACTURING, AUS-QLD-NORTH-WEST-ENERGY-FUND, AUS-STATE-H2, AUS-WA-LITHIUM-SUPPORT |
| Programs with no program_budget_account | 21, including AUS-NEM-MARKET-RULES, AUS-KURRI-KURRI, AUS-SNOWY-2-EQUITY, AUS-EMDG, AUS-SOCI-REGIME, AUS-EPBC-APPROVALS, AUS-TARIFF-CONCESSIONS, AUS-EV-FBT-EXEMPTION, AUS-GAS-SUPPLY-INTERVENTIONS. Some are regulatory and need none, but EMDG, Snowy 2.0, Kurri Kurri and EV-FBT are fiscal. |
| Institutions with no program role | `au_disr_oscr` (although AUS-SUPPLY-CHAIN-RESILIENCE exists), `au_csiro`, `au_ansto`, `au_nzea`, `au_ia`, `au_asa`, `au_arc`, `au_igt`, `au_pc`, `au_pbo`, `au_national_cabinet`, `au_cabinet_nsc`, `au_cabinet_erc`, `au_adrp` |
| Institutions with no institution_authority | 20, including `au_ga`, `au_pc`, `au_arc`, `au_jsa`, `au_anao`, `au_pbo`, `au_asa`, `au_aeic`, `au_disr_cmo`, `au_dfat_aiffp`, `au_national_cabinet` |
| Authorities with no authority_committee row | `au_cis_authority`, `au_crit_min_reserve_authority`, `au_nel`, `au_adgsm` |
| Authorities with no program_authority row | `au_nzea_act_2024`, `au_ia_act_2008`, `au_sira_1949`, `au_ansto_act_1987`, `au_annps_act_2024`, `au_autonomous_sanctions_act_2011`, `au_cca_act_2011` |

## 2. Ids referenced but never created

| Id | Referenced in | Suggested resolution |
|---|---|---|
| `AU-DISR-1.2` | prog_minerals_industry program_budget_account and program_appropriations (AUS-SUPPLY-CHAIN-RESILIENCE) | accounts_budget created only DISR 1.1 and 1.3; reconcile PBS numbering |
| `AU-DISR-3.1` | prog_minerals_industry, same two files | as above; may be from an older PBS year |
| `AU-SPAPP-FUEL-SECURITY-ACT-S58` | prog_transport_fuel | accounts_budget created `AU-SPAPP-FUEL-SECURITY-ACT`; merge to one |
| `AU-SPAPP-NAIF` | prog_trade_security appropriations_accounts.yml | duplicates accounts_budget `AU-SPAPP-NAIF-ACT`; merge |
| `au_customs_act_pt_xva` | prog_trade_security program_authority | create (authorities) |
| `au_dgr_act_2026` | prog_transport_fuel program_authority | create, with the legislation records |
| `aus46_sen_fadt_leg` | leg_other legislation_committee | create the 46th-Parliament committee set |
| `au-australian-renewable-energy-agency-act-2011`, `au-clean-energy-finance-corporation-act-2012`, `au-northern-australia-infrastructure-facility-act-2016`, `au-renewable-energy-electricity-act-2000`, `au-federal-financial-relations-act-2009` | program_appropriations `legislation_id` (accounts_budget, prog_trade_security) | create stubs or blank |
| `au_adrp` | created by inst_core outside the master list | accept or rename |
| `au_nepa` and others listed in §1 | named only in text by batches | decide at merge |

Also add to the master list: `aus47_sen_fadt_leg`, `aus48_sen_fadt_leg` and `aus48_sen_fpa_leg`. They exist in the parliament batch, but the program batches reported them as missing from the master list.

## 3. Cross-batch inconsistencies

1. **Critical Minerals Facility size.**
   - inst_finance_security (`au_efa`) keeps $5bn (EFA annual report) against AUD 4bn (IPS) as `conflict_flagged`.
   - prog_minerals_industry (verifier, source_checked) has the sequence $2bn (2021), $4bn (PM release 2023-10-24) and $5bn (MYEFO 2025-26). On that evidence, IPS is stale rather than conflicting.
   - accounts_budget AU-DISR-1.3 describes the Strategic Reserve as a "$1 billion Critical Minerals Facility"; prog_minerals_industry says it is $1bn of the $5bn facility.
   - The Strategic Reserve headline is $1.2bn on the EFA page against the $1bn + $150m + $20.4m components.
   - Harmonise all four.
2. **CISC name.** inst_finance_security uses "Critical Infrastructure Security Centre" (conflict_flagged). parliament/committees.yml (two places) and auth_reg_trade (authorities and institution_authority) use "Cyber and Infrastructure Security Centre".
3. **au_adc name.** inst_core renamed it Australian Trade Remedies Commission (Act No. 92, 2026). parliament/committees.yml (lines 20 and 673) and the accounts_budget AU-DISR-1.1 note still say "Anti-Dumping Commission".
4. **au_asl name and role.**
   - inst_energy uses AusEnergy Services Limited (ABR, 2025-07-11) with `parent_id` null.
   - prog_energy_reg labels it as "allocator… runs CIS tenders" from search summaries.
   - auth_finance_tax says the 2023 explanatory statement names DCCEEW and AEMO, not ASL, as CIS delivery partners.
   - Align role wording and verification status.
5. **CIS dates.** The instrument is dated 2023-11-07 (made) and 2023-11-08 (registered) in auth_finance_tax; prog_energy_reg rows use 2023-11-09 (probably commencement). State explicitly which date each field holds.
6. **FF(SP) Regulations "2018".** The brief named this instrument, but the instrument in force is the 1997 Regulations (F1997B02816). auth_finance_tax and prog_clean_energy flagged it; check the other batches' text at merge. The "Regulations 2018" hit in leg_other is the CER Regulations 2018, which is correct.
7. **Duplicate `source_id`s with different URLs (9):**
   - `au_aao_2022` points to two different AAOs (C2022Q00007 vs C2022Q00008), a genuine collision.
   - `au_myefo_2026_27`, `au_bp2_2026_27` and `au_bp2_2024_25` point to different files or PDFs.
   - `au_act_annps_2024` (as made vs latest), `au_pm_seaiff_2024`, `au_senate_allocation_47` and `au_senate_allocation_48` have different URLs.
   - Separately, many sources for the same URL have 3-4 different ids (EFIC, CEFC, ARENA, NAIF and Fuel Security Acts, FF(SP) Regulations, PGPA Act). Dedupe.
   - Some source_ids equal authority ids (`au_fmia_act_2024`, `au_fuel_security_act_2021`, `au_pc_act_1998`, and others); rename them.
8. **Geography values outside the three prescribed labels:**
   - inst_energy: "Australia (Commonwealth and states, intergovernmental)", "...and New South Wales" and "...and Western Australia".
   - prog_trade_security program_sector_node: "Australia (imports from China)", "Australia (imports)" and "Australia (Northern Australia)".
   - prog_trade_security ips_mapping_review has 3 rows with blank geography.
9. **Arrangement fields shared with the US Atlas.**
   - USAU-M2 `signed_date` is 2025-10-21 in the US file and 2025-10-20 in the AU file (US vs Australian time zone). Pick one or flag the conflict.
   - Names differ for CCRM-M1, CSOL-M1, QUAD-M3 and CCRM-M4. CCRM-M4's partner list differs (AU adds IND and KOR as endorsers).
   - The `partners` lists simply mirror each other's home country; that is expected.
10. **RDTI program_sector_node uses tech and stage "All"** (US convention), where the brief says to leave stage blank. Pick one convention.
11. **ARENA special appropriation id.** This is now consistent (`AU-SPAPP-ARENA-ACT`) in accounts_budget and prog_clean_energy, but the account is defined twice with different titles; dedupe.
12. **Defence Trade Controls Amendment Act 2024.** intl_evidence lists its Act number and assent date as open questions, but leg_other already records it (No. 21, 2024, assent 2024-04-08). Link the two.
13. **NZEA estimates committee.** Parliament P1 asks which portfolio administered the NZEA Act before the May 2025 AAO. `committee_institution` has a row for the 48th Parliament only. inst_core's history records the AAO move to Industry.
14. **AUS-HYDROGEN-PTI.** Sch 1 Pt 1 commenced 2026-01-01; CMPTI Sch 2 commenced 2025-04-01. Both are `funded_not_launched`, which is consistent with no claims before 1 July 2027. Make sure inst_core `au_ato` (corrected by its verifier) uses the same commencement dates.

## 4. Highest-priority human-review items

**P1**
1. **AUS-GAS-RESERVATION.** The Domestic Gas Reservation Acts 2026 are enacted but have no legislation or authority records. Update the IPS record to enacted and decide how the scheme relates to the ADGSM, which is phasing out by 2030.
2. **46th Parliament committees.** Create them, or decide to drop committee linkage for 46th-Parliament bills. Confirm all legislation_committee rows: every row is snippet-based or ai_extracted because aph.gov.au returns 403.
3. **Strategic Reserve and Critical Minerals Facility.**
   - Confirm the funding route (EFIC Act Part 5 has no appropriation), any SR transactions (Arafura is unverified), and the $1bn/$1.2bn and $4bn/$5bn figures.
   - Find the vehicle for the USAU-M2 equity (US$200m gallium, US$100m Arafura).
4. **Account reconciliation.** Pull the 2026-27 PBS for DISR, DCCEEW and Treasury, then fix `AU-DISR-1.2` / `AU-DISR-3.1`, merge the duplicate SPAPP ids and add the missing program_budget_account rows (CIS, EMDG, Snowy 2.0, Kurri Kurri).
5. **Kurri Kurri and Snowy 2.0 equity.** Neither the appropriation and authorisation route nor the amount paid is sourced. Kurri Kurri cost is $950m vs about $1.3bn (conflict).
6. **Industry Growth Program.** The status `closed_to_new_awards` is inferred from MYEFO 2026-27 ("ceasing") and the revocation F2026N00832.
7. **EPBC after the EPR and NEPA Acts.** Decide who holds approval powers at 2026-12-20, then create the NEPA institution and authority.
8. **Records still ai_extracted, because industry.gov.au, pmc.gov.au, dcceew.gov.au and the Defence sites were unreachable:**
   - `au_cabinet_nsc` and `au_cabinet_erc` (ERC chair conflict: Gallagher vs Albanese).
   - `au_disr_ausindustry`, `au_disr_cmo` and `au_disr_oscr`.
   - `au_aeic` and `au_asl`.
   - `au_defence_odis`, `au_jscs` and `au_cisc`.

**P2**
- Decide master ids for the missing authorities (§1), especially the Federal Financial Relations Act, which is the basis for state co-contribution payments for copper, Boyne and Bell Bay.
- Green Aluminium Production Credit ($2.0bn, BP2 2025-26): no legislation was found, so the measure is proposed only. Is AUS-ALUMINIUM-SUPPORT correctly `active`?
- ARENA budget-measure programs (Solar Sunshot, Battery Breakthrough, Headstart, FMIA Innovation Fund): do they draw on ARENA Act s 64 or on other appropriations? Their amount conflicts are flagged.
- IPEF entry into force for Australia and its legal form (treaty vs executive agreement).
- Evidence layer: decide whether to add ANAO, PC and CCA reports as `descriptive_audit` evidence.

**P3**
- Normalise geography labels, the RDTI "All" convention and duplicate `source_id`s at merge.
- Choose institution types for ASL, Jobs and Skills Councils, ICN and Standards Australia (the vocab has no non-government type).
- Regenerate `merge_report.md` after all batches are merged.