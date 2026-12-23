# Batch r2_legislation: notes

As of 2026-12-20. This batch adds only new records. No canonical file was edited.

## What was added

- **legislation.yml.** 29 legislation records and 38 provisions.
- **provision_authority.csv.** 20 rows.
- **legislation_committee.csv.** 6 rows.
- **sources.csv.** 23 new sources.

### Domestic Gas Reservation package (Nos 119-121, 2026)

- `au-domestic-gas-reservation-act-2026` has 7 provisions: s 2 commencement, s 14 export licence, the Part 3 Div 2 domestic supply obligation, Part 4 licences, Part 5 Regulator, s 81 levy due date and s 109A review. All 7 map to `au_dgr_act_2026` in provision_authority.
- `au-domestic-gas-reservation-levy-act-2026` has 1 provision, mapped to `au_dgr_act_2026`.
- `au-domestic-gas-reservation-consequential-amendments-act-2026` has 3 provisions:
  - Sch 1 maps to `au_dgr_act_2026` and `au_cca_2010` (amends).
  - Sch 2 maps to `au_dgr_act_2026`.
  - Sch 3 repeals the ADGSM and maps to `au_adgsm` with effect `repeals`, effective 2028-01-01.

### Other Acts

- Treasury Laws Amendment (Energy Price Relief Plan) Act 2022 (No. 96, 2022). Sch 1 maps to `au_cca_2010` (establishes Part IVBB). The Sch 2 FFR Part 3C provision records $1.5 billion as `authorized`.
- Free TAFE Act 2025 (No. 26, 2025).
- Act No. 58, 2026, the Treasury Laws Amendment (Delivering an Efficient and Trusted Tax System) Act 2026. Its Sch 4 maps to `au_itaa97_div355_rdti` (amends).
- ARC Amendment (Review Response) Act 2024 (No. 8, 2024).
- Act No. 86, 2026: see the 2026 Treasury Laws Amendment entry under Findings.

### Principal Acts

The five principal Acts use `category: principal_act`, as the task asked. Each has an establishment or appropriation provision mapped to its authority, except FFR, which has no authority record. The `legislation_id` references in program_appropriations.csv now all resolve.

### Appropriation and Supply Acts

- Records added: Appropriation Acts (No. 1) and (No. 2) for 2021-22, 2022-23 and 2023-24; Supply Acts (No. 1) and (No. 2) 2025-26; and Supply Acts (Nos 1-4) 2022-23.
- Energy provisions: ARENA and CEFC payment items, plain figures, for each Schedule 1 Act (12 provisions).

### EPBC charges imposition Acts

The four EPBC charges imposition Acts 2025 (Nos 64-67) are companions of the Environment Protection Reform Act 2025 and were not in legislation.yml. Before writing them I confirmed that the NEPA Act, the EPR Act and the EIA Act already exist in legislation.yml.

## Method

- **Sources.** Every Act was checked on the FRL titles API for Act number, assent date, status (incl. self-repeal dates) and originating bill. As-made text was downloaded through the FRL API as a Word document; for the principal Acts I used the latest compilation. Records whose fields come from those texts are `source_checked`.
- **Committee rows.** aph.gov.au was not tried this session (known HTTP 403), and the Argus article returned 403. The DGR legislation_committee rows therefore rest on one WebSearch summary and are `ai_extracted`.

## Findings that differ from the brief or the round-1 review

1. **Act No. 86, 2026 is not a Productivity Commission Act.** It is the Treasury Laws Amendment (Strengthening Accountability for Tax Adviser Misconduct and Other Measures) Act 2026.
   - Sch 5 amends the PC Act 1998 (ss 3 and 21: National Competition Policy Agreement, competitive neutrality arrangements).
   - Sch 3 gives foreign residents a 50 percent CGT discount on Australian renewable energy assets until 2040-07-01.
2. **March 2022 Budget.** The FRL has no Appropriation Act (No. 1) or (No. 2) 2022-2023 from the March 2022 Budget.
   - The Acts enacted were Supply Acts (No. 1) and (No. 2) 2022-2023 (Nos 21-22, 2022, assented 2022-04-01). Supply Acts (No. 3) and (No. 4) 2022-2023 (Nos 44-45) followed with the October Budget.
   - The Appropriation Acts (No. 1) and (No. 2) 2022-2023 (Nos 67-68, 2022, assented 2022-11-30) belong to the October 2022 Budget.
   - The March 2022 Appropriation Bills probably lapsed at the 2022 dissolution, but this was not verified (ParlInfo blocked), so no lapsed-bill record was written.
3. **DGR Act: who decides.** The Act does not define "the Minister".
   - The Minister grants licences (s 47).
   - Certain decisions require the Energy Minister (the Minister administering the AEM Act 2004) to be satisfied and the Industry Minister (the Minister administering the IR&D Act 1986) to be consulted.
   - The Regulator is the Australian Energy Regulator (s 9). The Commencement Proclamation was countersigned by the Minister for Resources.
4. **DGR dates.**
   - ss 3-110 commence 2027-01-01 (F2026N00945). Without a Proclamation the default would have been 2027-07-01.
   - Licence requirement, first regulated period and Levy Act: 2028-01-01.
   - Consequential Act: Sch 2 Pt 2 on 2027-07-01; Sch 3 (ADGSM repeal) on 2028-01-01.
   - The ADGSM's own sunset (reg 13GH) is 2030-01-01, so the repeal comes two years earlier.

## Corrections for existing records

| id | field | old | new | source |
|---|---|---|---|---|
| au_dgr_act_2026 | decision_maker | Energy Minister and Industry Minister; the Regulator as defined in s 5 (see Act) | The Minister (not defined in the Act; the Commencement Proclamation was countersigned by the Minister for Resources), with the Energy Minister satisfied and the Industry Minister consulted for certain decisions (s 4, ss 28, 110(3)); the Australian Energy Regulator is the Regulator (s 9) | au_dgr_act_2026 ss 4, 9, 47, 110; au_dgr_commencement_procl_2026 |
| au_dgr_act_2026 | implementing_institution_ids | [au_dcceew, au_disr] | add au_aer (Regulator, s 9, Part 5). Whether DISR or DCCEEW administers the Act was not checked (AAO not read) | au_dgr_act_2026 s 9, s 67 |
| au_dgr_act_2026 | provenance.sources[au_dgr_act_2026].location | ss 2-4, 12-14, s 5 definitions | ss 2-4, 9 (definitions), 12-14, 47, 67 | au_dgr_act_2026 |
| au_dgr_act_2026 | provenance.verification_status | ai_extracted | source_checked is now possible for title, number, dates and Regulator: the Act and Proclamation were read in full this session | au_dgr_act_2026; au_dgr_commencement_procl_2026 |
| au_adgsm | expiration / status_note | Division 6 is repealed on 2030-01-01 (reg 13GH) ... Separate domestic gas reservation proposals are not part of this authority. | Add: Domestic Gas Reservation (Consequential Amendments) Act 2026 (No. 121, 2026) Sch 3 repeals Division 6 on 2028-01-01, with transitional reg 29 for domestic shortfall quarters ending before then. legal_status stays in_force_phasing_out. | au_dgr_cons_act_2026 s 2 table item 5, Sch 3 items 1-2 |
| au_budget_2026_27_fuel (source note) | note | "gas reservation announced to start 2027-07-01" | The note is accurate as a record of the announcement. The enacted Act commences 2027-01-01 by Proclamation and its obligations start 2028-01-01. Do not use the source for the legal start date. | au_dgr_act_2026 s 2; F2026N00945 |

## Open questions

- **P1.** The DGR legislation_committee rows rest on a search summary only:
  - referred to aus48_sen_econ_leg on 2026-10-15
  - reported on 2026-11-11, recommending passage
  - final passage on 2026-11-27, from one government page in the same search, unverified and not recorded

  Verify each against the Journals of the Senate or the committee page when aph.gov.au is reachable.
- **P1.** AUS-GAS-RESERVATION (IPS status `proposed`) should be updated to enacted (Acts assented 2026-12-02), and its relation to the ADGSM set: replacement, with the ADGSM repealed 2028-01-01. This is a program/IPS change and is not made here.
- **P2.** `category: principal_act` is not among the values in docs/institutional_atlas/DATA_DICTIONARY.md: enacted_major, ndaa, appropriations, enacted_pre2021, proposal. Either add it to the dictionary or recode the five records to `enacted_pre2021`.
- **P2.** Supply Act and Appropriation Act provisions for the same year should never be added without checking the year total. The 2022-23 ARENA lines are the example: Supply Act (No. 1) on 2022-07-01, Supply Act (No. 3) on 2022-11-03, and Appropriation Act (No. 1) on 2022-11-30.

  Supply amounts are interim. They appear to be counted towards the main Act, but I did not read the sections that would confirm this. Other Schedule 1 energy items were not transcribed:
  - DCCEEW/DISER outcomes
  - Clean Energy Regulator
  - Appropriation (No. 2) items

  No. 3, 4, 5 and 6 additional-estimates Acts are still missing for every year, apart from the Supply Acts.
- **P2.** No authority record exists for the Free TAFE Act 2025, the FFR Act 2009 or the PC Act 1998. Their provisions here have no provision_authority row.
- **P2.** The ARENA Act s 64 table of annual amounts and the commencement of CEFC Act para 46(1)(ea), the $11.5 billion credit, were not read. Both provisions leave amount_aud blank.
- **P3.** The Levy Act prints the Senate second reading speech as 2026-10-16, while Nos 119 and 121 print 2026-11-16. Both are recorded as printed; check against the Journals of the Senate.
- **P3.** No Commencement Proclamation was searched for ss 3+ of the EPBC charges imposition Acts (Nos 64-67, 2025). The latest default is 12 months after assent (about 2026-12-02).
- **P3.** Parliament numbers for the principal Acts are inferred from the assent date, because compilations do not print second reading dates:
  - ARENA 2011 and CEFC 2012: 43rd Parliament
  - NAIF 2016: 44th
  - REE 2000: 39th
  - FFR 2009: 42nd
- **P3.** The `techs_affected` values on the Act No. 86 Sch 3 provision (Solar, Wind, Batteries) are my reading of "eligible renewable energy source" and "energy storage system". The REE Act list of sources is broader.

## Verification

Adversarial verifier, 2026-12-21.

- **FRL titles API checks.** All 29 records were re-checked against the FRL titles API, matching register id, name, assent date, originating bill id and status. 28 match exactly. For the REE Act 2000, register id C2000A00174 errors in the API. A name query returns C2004A00767, which shows the same name, No. 174, 2000, assent 2000-12-21, bill r1085 and InForce, so it also matches.
  - The repeal dates for the Appropriation and Supply Acts match the status history.
  - Appropriation Act (No. 1) 2023-2024 is still InForce on the register, while No. 2 was repealed 2026-07-01.
- **Re-read in full text (FRL Word documents).**
  - Domestic Gas Reservation Commencement Proclamation 2026 (F2026N00945, made 2026-12-10, countersigned by the Minister for Resources): it fixes 2027-01-01 for ss 3-110. Confirmed.
  - DGR Act: the 20% DSO is confirmed. The second reading notes are House 2026-10-14 and Senate 2026-11-16.
  - Levy Act: commences 2028-01-01. Its Senate second reading date is printed as 2026-10-16, a discrepancy the batch already flagged.
  - Consequential Act: 2028-01-01 commencement items. Confirmed.
  - TLA (Energy Price Relief Plan) Act 2022: commences the day after assent (so 2022-12-17), and FFR s 15F says "$1.5 billion". Confirmed.
- **Appropriation amounts re-read from Schedule 1.** All 12 ARENA and CEFC Act lines match the plain figures in $'000:
  - 2021-22: 54,338 and 4,532.
  - Supply Act No. 1 2022-23: 120,535 and 3,675.
  - Supply Act No. 3 2022-23: 168,750 and 4,102.
  - Appropriation Act No. 1 2022-23: 23,345 and 4,833.
  - 2023-24: 319,090 and 20,811.
  - Supply Act No. 1 2025-26: 25,935 and 8,416.
- **Correction.** The five principal Act records were recoded from `category: principal_act`, which is not in the DATA_DICTIONARY list, to `enacted_pre2021`. All five were enacted between 2000 and 2016, and this matches the canonical convention for pre-2021 Acts.
- **References.** Every provision_id, authority_id, committee_id and source_id resolves. The vocab values (legislative_status, bill_type, provision effects) are valid.
- **Still open.**
  - The DGR committee rows remain ai_extracted, resting on a web-search lead only.
  - The ARENA s 64 and CEFC s 46(1)(ea) amounts were left blank.
- **Verdict:** pass with one vocabulary correction.
