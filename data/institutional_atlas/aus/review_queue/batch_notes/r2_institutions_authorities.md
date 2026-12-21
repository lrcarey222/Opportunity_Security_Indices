# Batch r2_institutions_authorities: notes

As of 2026-12-20. Descriptive only. Files in this folder contain new ids only:

- `institutions.yml`: 6 records. au_nepa, au_oi_registrar, au_aipa, au_health, au_education, au_esb.
- `authorities.yml`: 16 records. au_pc_act_1998, au_taa_1953, au_igt_act_2003, au_arc_act_2001, au_austrade_act_1985, au_abf_act_2015, au_auditor_general_act_1997, au_parl_service_act_1999_pbo, au_jsa_act_2022, au_asa_ps_order_2023, au_nepa_act_2025, au_ffr_act_2009, au_ngl, au_opggs_act_2006, au_cfi_act_2011, au_free_tafe_act_2025.
- `institution_authority.csv`: 39 rows.
- `sources.csv`: 10 new sources.

## Method

Commonwealth Acts were read from the Word documents of the latest compilation, downloaded through the Federal Register of Legislation API (`/v1/versions/find`, `/v1/documents`). Administering departments come from the `/v1/titles(...)?$expand=administeringDepartments` endpoint (existing source `au_frl_api_admin_depts`). The National Gas Law and the National Electricity Law were read from the South Australian authorised PDFs. Administrative Arrangements Orders of 18 March 2021, 23 June 2022 and 13 May 2025 (latest compilation C2025Q00005) were read through the same API.

The Energy Security Board's end date rests only on a secondary press report. energy.gov.au returned 403 or timed out, so that record is `ai_extracted`.

## Decisions taken in this batch

1. **NOPSEMA: no new record.** OEI Act s 175(1) states that "a reference in this Act to the Regulator is a reference to NOPSEMA". The existing `au_oir` therefore already is NOPSEMA in law, acting in one of its capacities. As instructed, this batch writes a correction proposal (below) instead of `au_nopsema`. A new row links `au_oir` to `au_opggs_act_2006` (relation `regulator`, OPGGS ss 645-652). Its limitations note that the record currently names the OEI capacity only.
2. **NEPA.** The whole NEPA Act commenced on 1 July 2026 (s 2), so `operational_status: active` and `valid_from: 2026-07-01`. The statute was read; NEPA's actual operations (CEO appointment, staff, website) were not checked.
3. **Offshore Infrastructure Registrar.** `parent_id: au_disr` is inferred from the canonical account AU-SA-OIR (DISR in BP4 and the PBS), read with OEI s 171(3) ("Secretary of the Registrar's Department"). The OEI Act itself is administered by DCCEEW. The record is `ai_extracted` for that reason, although the statutory text was read.
4. **Energy Security Board.** The establishment date of 14 July 2017 is source_checked from NEL s 2(1). The termination date (`valid_to: 2023-07-01`) and the successor (Energy Advisory Panel, which has no Atlas record) come from ESD News, 22 May 2023. `parent_id: au_ecmc` maps the "MCE" to the ECMC, the same inference as canonical `au_nel`. Geography is "Australia (state and territory)", following `au_nel`.
5. **Federal Financial Relations Act.** It is recorded as the legal basis for Commonwealth payments to States (s 16 national partnership payments through the Federation Reform Fund; s 15E energy bill relief 2022-23 and 2023-24). It does not govern State co-contributions, which are set in Federation Funding Agreement schedules and State budgets (interpretation flag).
6. **Institutions given no institution_authority rows, for lack of a statute, instrument or AAO link:**
   - au_aeic, au_ga, au_disr_cmo, au_disr_oscr, au_dfat_aiffp, au_national_cabinet, au_cabinet_erc, au_cabinet_nsc, au_asca, au_defence_odis, au_jscs.
   - The general categories au_sub_energy_agencies and au_sub_investment_vehicles.
   - Reasons: GA is a PGPA Rule listed entity with no enabling Act. The EFIC Act functions (s 7(1)(dd)-(de)) do not name the AIFFP. The 2018 ministerial direction to EFA was not read. National Cabinet and the Cabinet committees are non-statutory.

## Corrections for existing records

| id | field | old | new | source |
|---|---|---|---|---|
| au_oir | name / acronym | Offshore Infrastructure Regulator / OIR | National Offshore Petroleum Safety and Environmental Management Authority (also the Offshore Infrastructure Regulator) / NOPSEMA. Keep id au_oir. | au_frl_opggs_c2026c00394 ss 645-652; au_act_oei_2021_comp s 175(1) |
| au_oir | mandate_authority_ids | [au_oei_act_2021] | [au_oei_act_2021, au_opggs_act_2006] | same |
| au_oir | valid_from | 2022-06-02 | 2012-01-01. NOPSEMA was continued under that name from the commencement of No. 112, 2011 Sch 2; it existed earlier as NOPSA. Keep 2022-06-02 in history as the start of the OIR capacity. | au_frl_opggs_c2026c00394 endnote 3 |
| au_oir | status_note | "NOPSEMA itself (OPGGS Act 2006 Part 6.9) is not in the master id list." | Replace with: NOPSEMA is a body corporate (OPGGS s 652). Its CEO is appointed by the responsible Commonwealth Minister on the recommendation of the Ministers responsible for mineral and energy resources matters (s 665). Its Board is advisory (ss 653-654). The responsible Commonwealth Minister may give it legislative-instrument policy principles, which are tabled (s 647). | au_frl_opggs_c2026c00394 |
| au_australian_jobs_act_2013 | implementing_institution_ids; interpretation_flags | [au_disr]; "The AIP Authority has no master institution id; recorded against au_disr." | [au_aipa, au_disr]; drop the flag | au_frl_ajobs_c2024c00577 ss 18, 67-69 |
| institution_authority row au_disr / au_australian_jobs_act_2013 (canonical line 36) | limitations | "The AIP Authority itself has no master institution id." | blank (au_aipa now exists) | — |
| au_epbc_act_1999 | status_note; implementing_institution_ids | "NEPA has no master institution id (listed as missing)."; [au_dcceew] | "See au_nepa."; [au_dcceew, au_nepa] | au_frl_nepa_act_2025 s 13 |
| au_abf | provenance.limitations | "...the ABF Act's own authority record (proposed id au_abf_act_2015) is not in the master list." | Add au_abf_act_2015 to mandate_authority_ids; delete that sentence | au_act_abf_2015_comp |
| au_arc | mandate_authority_ids | [] | [au_arc_act_2001] | au_frl_arc_act_c2024c00245 |
| au_arc | provenance.limitations | "No master authority id for the ARC Act (au_arc_act_2001 proposed)." | delete | — |
| au_pc | mandate_authority_ids | [] | [au_pc_act_1998] | au_frl_pc_act_c2026c00406 |
| au_igt | mandate_authority_ids | [] | [au_igt_act_2003] | au_frl_igt_act_c2025c00678 |
| au_anao | mandate_authority_ids | null | [au_auditor_general_act_1997] | au_act_ag_1997_comp |
| au_pbo | mandate_authority_ids | null | [au_parl_service_act_1999_pbo] | au_ps_act_1999 |
| au_jsa | mandate_authority_ids | null | [au_jsa_act_2022] | au_act_jsa_2022_comp |
| au_asa | mandate_authority_ids | [] | [au_asa_ps_order_2023] | au_asa_order_2023 |
| au_austrade | mandate_authority_ids | [au_emdg_act_1997, au_pgpa_act_2013] | add au_austrade_act_1985 | au_act_austrade_1985_comp |
| au_ato | mandate_authority_ids | (five tax provisions) | add au_taa_1953 | au_frl_taa_c2026c00516 ss 3A, 4, 4A |
| au_treasury | mandate_authority_ids | [au_fata_1975, au_fmia_act_2024] | add au_pc_act_1998, au_taa_1953, au_igt_act_2003, au_ffr_act_2009 | au_frl_api_admin_depts |
| au_dcceew | mandate_authority_ids | (14 ids) | add au_nepa_act_2025, au_cfi_act_2011 | au_frl_api_admin_depts; AAO 2025 Part 3 |
| au_cer | mandate_authority_ids | [au_cer_act_2011, au_ret_act_2000, au_nger_act_2007, au_go_act_2024] | add au_cfi_act_2011 | au_frl_cfi_act_c2024c00490 |
| au_dewr | mandate_authority_ids | null | [au_jsa_act_2022, au_free_tafe_act_2025] | au_frl_api_admin_depts; AAO 2025 Part 6 |
| au_disr | mandate_authority_ids | (9 ids) | add au_opggs_act_2006 | au_frl_api_admin_depts; AAO 2025 Part 11 |
| au_aemo, au_aer, au_aemc | mandate_authority_ids | e.g. [au_nel] | add au_ngl | au_sa_ngl_act_2008 |
| au_arpansa | parent_id | null | au_health (optional). ARPANS Act s 14A: ARPANSA is part of the Department of State administered by the Minister, but separate for finance-law purposes. | au_aao_2025 Part 9; canonical au_arpansa text |
| AU-SA-OIR (appropriations_accounts.yml) | appropriations_bill | "Special account (establishing instrument not read)..." | Established by OEI Act s 171 (special account for PGPA purposes; Secretary of the Registrar's Department responsible); credits s 172; purposes s 173 | au_act_oei_2021_comp ss 171-173 |
| au_pc_act_1998, au_arc_act_2001, au_igt_act_2003, au_taa_1953, au_nepa_act_2025, au_free_tafe_act_2025 (sources.csv) | source_id | these source ids equal the new authority ids | Rename them at merge to the non-colliding ids in this batch's sources.csv: au_frl_pc_act_c2026c00406, au_frl_arc_act_c2024c00245, au_frl_igt_act_c2025c00678, au_frl_taa_c2026c00516, au_frl_nepa_act_2025 (already exists), au_frl_free_tafe_act_c2025a00026. Then update the rows that cite the old ids (e.g. canonical institution_authority line 119 cites au_taa_1953 as a source; programs.yml lines 2394 and 2411 cite au_nepa_act_2025). | critic.md §3 item 7 |
| au_pc_act_1998 (new authority) | status_note | — | PC Act endnote 3 prints commencement "16 Apr 1988 (s 2)". This is recorded as an evident typographical error for 1998, not corrected in the data. | au_frl_pc_act_c2026c00406 endnote 3 |

## Open questions

**P1**
- **NEPA's role in EPBC approvals.** Do approval decisions (EPBC s 133) now sit with the NEPA CEO or remain with the Minister? Read EPR Act Sch 2 items as compiled after 2026-08-24, and any delegations. Update `au_nepa` and the `au_nepa`/`au_epbc_act_1999` row (currently `administrator`) accordingly. Needed for AUS-EPBC-APPROVALS.
- **au_oir rename to NOPSEMA (table above).** NOPSEMA's offshore greenhouse gas storage functions (s 646(gh), (gj)) are the institutional link for CCS programs. Today they sit under a record named after the offshore-electricity capacity.

**P2**
- **Energy Security Board end date and successor.** Confirm from the ECMC communique (May 2023) and the Energy Advisory Panel charter on energy.gov.au, which was blocked. Decide whether to add the Energy Advisory Panel (heads of AEMC, AEMO, AER; ACCC observer) as an institution.
- **Offshore Infrastructure Registrar appointment.** Has the Secretary appointed the National Offshore Petroleum Titles Administrator as Registrar under OEI s 153(3)? Which department is "the Registrar's Department" (s 171(3))? The account is in DISR; the Act is administered by DCCEEW. Consider a separate record for the Titles Administrator (NOPTA; OPGGS s 695A), which IPS owner strings already name ("DCCEEW / NOPTA").
- **FFR Act payment route.** How are national partnership payments under s 16 appropriated (Federation Reform Fund Act 2008; Appropriation Act debit limits under s 16(3))? This matters for the copper smelter, Boyne and Bell Bay co-contribution programs. State co-contributions are outside this Act.
- **AIFFP legal link.** Read the 21 November 2018 ministerial direction to EFA, and DFAT's grant basis for the AIFFP (FF(SP) Regulations item?), before adding any institution_authority row for `au_dfat_aiffp`.
- **AIP Authority.** Find the current office holder and the number of AIP plans approved (industry.gov.au was not fetched). The AIP Rules 2026 content is still unread.

**P3**
- **Australia's Economic Accelerator.** Its program guidelines were Other Grants Guidelines (Research) amendments (repealed versions F2022L00494, F2023L01690). Its legislative basis is the HESA amendment Act No. 5, 2023. Current guidelines and funding were not read; a program record may be warranted.
- **Free TAFE agreements.** Which States are parties to FT agreements, and what are the payment amounts?
- **CFI Act.** Read ss 11, 27, 106 and 255 (only their headings were seen) and any purchasing rounds under Part 2A.
- **Department ministers and acronyms.** Ministerial titles and acronyms for au_health and au_education were not checked.

## Verification

Adversarial verifier, 2026-12-21 (as_of 2026-12-20). Primary sources were fetched again in this pass: Federal Register of Legislation API title metadata, latest-version metadata and Word documents, and the SA authorised National Gas Law PDF. An independent validation script was run over both round-2 batches.

**Confirmed against the primary source**
- **Act numbers and dates.** All 16 authorities' Act numbers and making/assent dates match the Register API, as do the administering departments behind every `administrator` row. The Austrade Act is administered by DFAT (C2004A03225), and the PS and AG Acts by PM&C.
- **Compilation numbers.** These match the Register: PC Act 12 (C2026C00406), TAA 228 (C2026C00516), IGT 8 (C2025C00678), ARC 28 (C2024C00245), OPGGS 61 (C2026C00394), FFR 14 (C2024C00843), CFI 24 (C2024C00490). The Free TAFE Act has no compilation.
- **NEPA Act (No. 69, 2025).** Assent was 2025-12-01, and the whole Act commences 1 July 2026 (s 2 table). Also confirmed: s 9 (listed entity; the CEO is the accountable authority); s 13(1), which names eight other environmental Acts at (c)-(j); s 14 (no direction); and s 45 (Governor-General appoints, full-time, at most 5 years, one reappointment).
- **Australian Jobs Act.** Confirmed: ss 18, 67-70 and 80. s 69(3) says the Authority holds office full-time. Commencement of ss 3-128 on 27 Dec 2013 is in endnote 3.
- **OEI Act** (compilation 4, 20 Feb 2025). Confirmed: s 153 (Registrar is an SES employee appointed by the Secretary; NOPTA may be appointed), s 171 (special account; Secretary of the Registrar's Department) and s 175(1) (the Regulator is NOPSEMA). The proposal not to create au_nopsema is sound.
- **OPGGS.** Confirmed: s 645 (NOPSA continued as NOPSEMA), s 646(gh) and (gj) (greenhouse gas storage functions), s 653 (Board) and s 665 (CEO appointed on recommendation of the resource Ministers).
- **NGL** (version 1.10.2026). Confirmed: the ESB definition, s 294G, s 326A, and the 2008 No 19 history (assent 26.6.2008, commencement 1.7.2008).
- **FFR Act.** Confirmed: s 16 (Minister determines national partnership payments), Part 3C s 15E (temporary energy bill relief) and the Federation Reform Fund definition.
- **ASA Order (C2023G00621).** Dated 27 April 2023, commencing 1 July 2023, made under Public Service Act s 65.

**Corrections made:** none. No value in this batch was contradicted by the sources fetched again.

**Not re-verified; status left as recorded**
- The ESB end date and successor are already `ai_extracted` and rest on one press report.
- The au_oi_registrar parent (DISR) is already `ai_extracted`.
- The au_health and au_education AAO names were not re-fetched. They follow canonical sources au_aao_2021/2022/2025.

**Merge cautions**
1. **Six authority ids equal existing source ids:** au_pc_act_1998, au_arc_act_2001, au_igt_act_2003, au_taa_1953, au_nepa_act_2025 and au_free_tafe_act_2025. The source ids must be renamed in canonical sources.csv, and every citing row updated, in the same merge.
2. **au_frl_cfi_act_c2024c00490 appears in both this batch's and r2_programs' sources.csv.** The URL is the same but the title and note differ. Keep one row; the r2_programs note lists more sections read.
3. **au_education's former_names entry** (Department of Education, Skills and Employment) is described in its own status_note as a functional predecessor, not a renaming. Consider moving it to history at merge.
