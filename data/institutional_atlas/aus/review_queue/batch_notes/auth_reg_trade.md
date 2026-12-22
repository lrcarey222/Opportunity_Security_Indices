# Staging batch auth_reg_trade: notes

Batch scope: 26 authority records covering energy markets, climate regulation, trade, investment screening, export control and security, plus 59 institution_authority rows. as_of 2026-12-20.

## What was done
- Looked up register ids, status and assent (makingDate) for every Act through the Federal Register of Legislation API (`api.prod.legislation.gov.au/v1/titles`). Assent dates were cross-checked against endnote 3 of each compilation.
- Fetched the full compiled text of each Act or instrument from legislation.gov.au (the epub HTML behind `/latest/text`). Multi-volume Acts (Customs Act, Competition and Consumer Act, EPBC Act, Customs Tariff Act) were fetched in full. Every record cites the compilation id and compilation date, in sources.csv.
- National Electricity Law: fetched the authorised PDF of the National Electricity (South Australia) Act 1996 (version 18.12.2025) from legislation.sa.gov.au.
- Each authority record has `citation` and `enacting_law {act, act_number, section, date}`, following the AU conventions. Amendments are listed only where the register endnotes or the API confirmed them.
- 24 of 26 records are `source_checked`. au_nel and au_adgsm are `ai_extracted`: the NEL assent and commencement dates were not read, and the start date of the ADGSM Division was not checked.
- institution_authority: 46 of 59 rows are `source_checked`. The other 13 are `ai_extracted`, because the institution is not named in the legal text (FIRB, CISC, Defence Export Controls, ABF as Comptroller-General or Collector, AEMO and AER under the NEL, ECMC as the "MCE", ASA, SA Parliament as lead legislator).

## Findings worth a reviewer's attention
- **Anti-Dumping Commission renamed.** The Customs Amendment (Safeguard Inquiries) Act 2026 (No. 92, 2026; assent 2026-09-28; commenced 2026-09-29) renamed it the **Australian Trade Remedies Commission** (Customs Act s 269SMB). It also retitled Part XVB "Special provisions relating to trade remedies" and added Div 6B safeguard inquiries on Ministerial referral. Master id `au_adc` still refers to this body.
- **EPBC reform is enacted, not proposed.** The Environment Protection Reform Act 2025 (No. 68, 2025) and the National Environmental Protection Agency Act 2025 (No. 69, 2025) both received assent on 2025-12-01. Sch 1 commences in stages. Sch 2-3 (NEPA, Head of Environment Information Australia) commenced 2026-07-01.
- **Capacity Investment Scheme floor.** The Climate Change Act 2022 Part 4A (inserted by the Electricity Infrastructure Legislation Amendment Act 2025, No. 13, 2025) sets a floor of at least 23 GW renewable plus 9 GW clean dispatchable capacity by end-2030. It also requires both Houses to approve variations of the CIS instrument made under IR&D Act s 33(1). This is relevant to the `au_cis_authority` batch.
- **Cheaper Home Batteries** has no separate Act. It works through REE Regulations regs 3C, 20ACA and 58, inserted by F2025L00765 (commenced 2025-06-28), under REE Act s 23A(1A).
- **Fuel Security Act s 58** is a special appropriation of $2,047 million for the fuel security services payment (FSSP), covering quarters ending on or before 2030-06-30. This matters for the AUS-REFINERY-PRODUCTION-PAYMENT and accounts batches.
- **ADGSM sunset.** Customs (Prohibited Exports) Regulations Division 6 is repealed on 2030-01-01 (reg 13GH).
- **Nuclear carve-outs.** EPBC s 140A(2) and ARPANS s 10(1A), both inserted by Act No. 48, 2023, exclude naval nuclear propulsion plants. The prohibitions otherwise remain in force.

## Could not fetch / not checked
- aph.gov.au and ParlInfo were not attempted, so there are no bills digests or explanatory memoranda. Bill ids are available through the API's originatingBillUri (e.g. GO Act r7245, NZEA r7177, NVES r7182, EPR Act r7398, Safeguard Inquiries s1495) but are not recorded in this batch.
- Foreign Acquisitions and Takeovers Regulation 2015: the API returned 403 to queries containing "Takeovers". Its register id is not recorded.
- Other NEM jurisdictions' NEL application Acts were not read. NEL commencement date is unknown, so the effective_date is a placeholder (1996-01-01).
- The ADGSM Guidelines 2023 were checked only by their register header.

## Open questions (priority 1 = highest)
1. (P1) Does the EPBC approval power now sit with the National Environmental Protection Agency or still with the Minister? Which reform items were uncommenced at 2026-12-20? Needs reading the NEPA Act 2025 and the latest commencement proclamations. NEPA also needs an institution id (listed as missing).
2. (P1) Is there an institution id for the Anti-Dumping Review Panel? Should `au_adc` be retitled "Australian Trade Remedies Commission (formerly Anti-Dumping Commission)" in the institutions batch?
3. (P2) Which administering department or Minister holds CCA Part IVBB (gas market code, emergency price orders)? The register lists five departments.
4. (P2) Did the 2025 review of the ADGSM (reg 13GG) lead to amendments? How does the announced domestic gas reservation scheme relate to it? That scheme was not recorded here and its legal status is unknown.
5. (P2) Confirm which Act inserted NGER s 3(2) safeguard outcomes and Div 4A credits (assumed to be the Safeguard Mechanism (Crediting) Amendment Act 2023, No. 14, 2023).
6. (P3) Verify the mapping of NEL "MCE" to au_ecmc, and the institution roles of AEMO and AER under the NEL.
7. (P3) ARPANS Act: the register header shows no administering department (expected Health portfolio). There is no master id for the Health department.
8. (P3) The Offshore Infrastructure Registrar (OEI Act Ch 5 Part 1) has no institution id.

## Verification

Adversarial verification on 2026-12-20/21. Sources were fetched again independently: Federal Register of Legislation API metadata (number, makingDate, status, administering departments) for 42 titles, the latest-compilation text (epub) of 21 Acts and instruments, the SA National Electricity Act PDF (version 18.12.2025), and the GO and NZEA commencement proclamations.

**Confirmed without change.** Every Act number and assent date in the batch matches the register (26 enacting laws plus the amending Acts listed). All administering departments cited from the "register header" match the API. The ARPANS Act has no administering department on the register, as stated. Text-level checks also passed for:
- Fuel Security Act ss 40, 44 and 58 ($2,047m special appropriation; the commitment period cannot end before 2027-06-30) and the 2025 Omnibus amendment
- Climate Change Act ss 10 and 15A-15D (23 GW / 9 GW; both Houses must approve variations)
- NGER s 3(2) figures
- NVES s 22 table, s 46, s 52 and 1 Jan 2025 commencement
- OEI ('Regulator means NOPSEMA'; licences granted by the Minister; commenced 2022-06-02)
- EPBC s 140A(1)-(2) and ARPANS s 10(1)-(2)
- ANNPS commencement 2025-11-01
- Customs Act s 269SMB rename, Div 6B and commencement 2026-09-29
- TCO ss 269C and 269P
- Customs Tariff Sch 4 item 50
- CT(AD) s 8
- FATA contents (ss 55B, 55D-55G, 66A, 67-74, 79A-79K, 138, Part 7A) and commencement 1976-01-01; FIRB does not appear in the Act
- SOCI Part list
- DTCA ss 5C(1A) and 11, and the 2024 amendment commencing 2024-09-01
- PE Regs reg 13E
- Autonomous Sanctions s 10
- CER Act ss 17-18
- CCA Act s 11
- AEM Act Part 2 contents
- REE Act ss 4 and 40, and REE Regs regs 20ACA(3) and 58
- GO Act commencement 2025-11-03 (from the proclamation)
- NZEA commencement 2024-12-11 (from the proclamation)

**Corrected (material):**
1. `au_cca_2010`: the s 53M gas market emergency price order power has **expired by its own terms**. Under s 53M(6)-(8), no order may be made more than 12 months after the first order commenced. The 2022 Order was repealed by force of s 53M on 2023-12-22 (register status history). The draft listed this as a live authorised activity. effective_date is corrected from 2022-12-16 (assent) to 2022-12-17 (commencement of Part IVBB).
2. `au_adgsm`:
   - The reg 13GE(2)(b) consultation list omitted the **Trade Minister**. Corrected in the record, and an `au_dfat` consulted_party row is added; the register shows DFAT administers the Austrade Act.
   - The amendment entry with unknown number and date is replaced by F2017L00826 (inserted Div 6; commenced 2017-07-01), F2022L01078 (2022-08-18) and F2023L00380 (2023-03-30).
   - Upgraded to source_checked.
3. `au_nel`:
   - Enacting date was 'unknown'; it is now 1996-06-20 (SA Act 44/1996).
   - Effective date was a 1996-01-01 placeholder; it is now 1998-12-13 (commencement, from the SA legislative history).
   - NEL ss 2 (MCE definition), 15 (AER) and 49 (AEMO) were read.
   - Upgraded to source_checked. The MCE-to-ECMC mapping stays flagged as interpretive.
4. `au_aem_act_2004`: effective_date corrected from 2004-06-30 (assent) to 2005-06-30, when ss 3-14 commenced. The two AEMC/AER rows are corrected to match.
5. `au_epbc_act_1999`: status_note rewritten.
   - Under EPR Act s 2 item 2, every Sch 1 Parts 1-2 item had commenced by **2026-12-01 at the latest**. Commenced amendments are flagged on the register as not yet compiled.
   - NEPA commenced 2026-07-01 (NEPA Act s 2) and its CEO has EPBC functions (s 13). Sch 2 substitutes the CEO for the Secretary in ss 130-139.
   - In compilation C70, s 133(1) still says "the Minister may approve".
   - This answers most of open question 1. The uncompiled Sch 1 items remain unread.
6. `au_ret_act_2000`: the draft omitted the 2026 battery amendment, Renewable Energy Legislation Amendment (2026 Measures No. 1) Regulations 2026 (F2026L00093; Sch 1 commenced 2026-05-01; reg 59 applies it to batteries certified on or after that date). It is now added. Its content was not read.
7. `au_climate_change_act_2022`: the draft omitted the 2023 amendment (No. 14, 2023 inserted s 15A and amended Part 4). It is now added.
8. `au_nger_act_2007`: endnote 4 and the as-made Act confirm that No. 14, 2023 inserted s 3(2) and Div 4A. The "not confirmed" caveat is removed. This closes open question 5.
9. `au_customs_act_pt_xvb`:
   - Div 6B runs ss 269ZHGA-269ZHGK, not to 269ZHGF.
   - The statutory name of the panel is "Review Panel".
   - Div 6B gives the Commissioner an inquiry function and, where the Minister requires it, a recommendation function. No power to impose a safeguard measure was found.
10. `au_dtca_2012`: the draft omitted the staged commencement. s 11 (permits) commenced 2015-05-16, and the au_defence row's effective date is corrected to match. ss 10 and 13-15 commenced 2016-04-02.
11. institution_authority rows:
    - `au_aer`→`au_cca_2010`: effective date 2005-07-01 corrected to 2005-05-23 (s 44AE, inserted by No. 108, 2004). Upgraded to source_checked.
    - `au_aer`→`au_nel` and `au_aemo`→`au_nel`: upgraded to source_checked (NEL ss 15 and 49).
    - All NEL rows: effective_date is now the version date read (2025-12-18), replacing the 1996-01-01 placeholder. A 1996 or 1998 date would precede the existence of the AEMC (2005), the AER (2005) and AEMO.
12. sources.csv:
    - Added au_frl_sm_crediting_act_2023, au_frl_go_commencement_proc_2025 and au_frl_nepa_act_2025.
    - Corrected the ADGSM Guidelines date to 2023-03-30, the register making date.

**Deleted (unsupported):** the institution_authority row `au_asa,au_annps_act_2024,consulted_party`. The relation was assumed. The Act mentions the ASA only in the definition of "defence staff member" (its Head and APS employees), which is not a consulted-party role.

**Minor items not changed:**
- The ANNPS C01 amending Act is now identified as No. 14, 2025 (Administrative Review Tribunal (Miscellaneous Measures) Act 2025). The record notes this, but its effect was not read.
- Comptroller-General of Customs is defined in Customs Act s 4 by reference to ABF Act ss 11(3) and 14(2). The ABF rows stay ai_extracted because the ABF Act was not read.
- The CIS instrument mapping (`price_floor_cfd`, `capacity_contract`) on the Climate Change Act remains interpretive, flagged in interpretation_flags.

**Vocabulary and ids:** every enumerated value checks against `config/institutional_atlas/aus/vocab.yml` and `instruments.csv`, and every institution id against the master list. All source_ids resolve to sources.csv. The YAML loads (26 records) and both CSVs parse with a constant column count.

**Result:** authorities 26/26 source_checked; institution_authority 50/59 source_checked, with 1 row deleted and 1 row added; sources 33.

**Open questions added or updated:**
- (P1) Read the EPBC Sch 1 items that commenced on or before 2026-12-01 but are not yet compiled, and any s 2(2) application instruments. Check for delegations of s 133 approval to the NEPA CEO.
- (P2) What do the F2026L00093 battery amendments change (capacity band, certificate factors)? Relevant to AUS-HOME-BATTERIES.
- (P3) Re-run the OPGGS Act administering-department check that failed during verification. It is needed to confirm the "Resources Minister" to DISR mapping, which currently rests only on the ADGSM Guidelines' administering department.
