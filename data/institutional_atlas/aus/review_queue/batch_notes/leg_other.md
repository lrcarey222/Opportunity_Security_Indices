# Batch leg_other: notes

Scope: legislation 2021-2026 on finance (EFIC, NAIF), foreign investment, critical infrastructure, defence trade, naval nuclear, fuel security, environment (EPBC reform), trade remedies, the RDTI, the Australian Jobs Act, Cheaper Home Batteries, and lapsed or failed bills. Records are descriptive only. `date_accessed` is 2026-12-20 throughout, as the brief set it. Some fetches ran early on 2026-12-21, after a session pause. They were the bill id for the TLA 2022 Measures No. 3 Act and a re-read of cached text.

Files: `legislation.yml` (34 legislation records, 47 provisions), `provision_authority.csv` (50 rows), `legislation_committee.csv` (13 rows), `sources.csv` (42 sources). All of them parse, and the enumerated fields were checked against `config/institutional_atlas/aus/vocab.yml`, `instruments.csv` and `sectors.csv`.

## Method

- **Act texts.** The as-made text of every Act and instrument was read from the Federal Register of Legislation. I used the API at `api.prod.legislation.gov.au/v1`: the `documents(...)` Word download, plus `titles(...)` for the Act number, assent date, status and `originatingBillUri`, which gives the ParlInfo bill id. I also used `versions` for compilation history, which gives staged commencement dates and lists every amending Act since 2020. The API works from this machine, and the website pages are rendered client-side. Records whose fields were read from these texts are `source_checked`.
- **Committee activity and lapsed bills.** aph.gov.au and parlinfo.aph.gov.au return HTTP 403 to both WebFetch and curl. All `legislation_committee.csv` rows and both lapsed-bill records are therefore `ai_extracted`, from web-search snippets or result titles (leads only).
- **Introduction dates.** These were not checked. Each `status_note` gives the minister's second reading speech dates printed at the end of the Act. The Parliament number is inferred from the first of those dates.
- **Searches.** I ran four WebSearch calls: nuclear bills (twice), the EFIC Strategic Reserve committee, the DTC and ANNPS committees, and the EPR committee. I made one WebFetch to the EFA media release.

## Findings that differ from the brief's wording

1. **"Defence Trade Legislation Amendment Act 2024" does not exist.** The enacted Act is the *Defence Trade Controls Amendment Act 2024* (No. 21, 2024; bill r7121, the Defence Trade Controls Amendment Bill 2023). It is recorded under that title.
2. **The Critical Minerals Strategic Reserve has a statutory basis: the EFIC Amendment (Strategic Reserve) Act 2026** (No. 21, 2026; assent 2026-04-01; Sch 1 in force from 2026-04-02). It does the following:
   - inserts s 7(1)(dh), the Strategic Reserve function, covering strategic materials: the Critical Minerals List, listed fuels and other goods vulnerable to supply disruption;
   - inserts s 23BA, SR arrangements to buy, sell, transport or store strategic materials;
   - inserts ss 27(4C)-(4D) and 29(3A), the ministerial national-interest approvals and directions;
   - inserts s 66AA, Commonwealth liability, which is National Interest Account treatment;
   - disapplies PGPA Act s 105B procurement instruments.
   No separate Strategic Reserve bill or special account Act was found by FRL title search. Provisions are mapped to `au_crit_min_reserve_authority` (effect `establishes`) and to `au_efic_act_1991`. The `auth_*` batch should confirm that `au_crit_min_reserve_authority` points at EFIC Act Part 4/5 as amended (see Q2).
3. **The Anti-Dumping Commission is now the Australian Trade Remedies Commission.** The Customs Amendment (Safeguard Inquiries) Act 2026 renamed it from 2026-09-29 (s 269SMB). The same Act adds Division 6B safeguard inquiries, and Part XVB is retitled "Special provisions relating to trade remedies". `au_adc` is kept as the id, but the institutions batch should record the rename (see Q1).
4. **Anti-dumping amendments in 2021-2026 come through omnibus or general Acts, not named anti-dumping Acts.** The main one is the Regulatory Reform Omnibus Act 2026 (No. 87, 2026), which covers:
   - Sch 1 Part 5: duty assessment refunds;
   - Sch 3 Part 1: automatic Tariff Concession Order exemption from dumping and countervailing duty, in the Customs Tariff (Anti-Dumping) Act 1975;
   - Sch 4 Parts 2-4: WTO subsidy definition, slip rule and weighted average.

   I listed every Act that amended the Customs Act since 2020-07 from the FRL compilation history and grepped the likely ones for Part XVB sections. The Administrative Review Tribunal (Consequential and Transitional Provisions No. 2) Act 2024 also amends ss 269N, 269SD and 269SHA. That is consequential and not recorded.
5. **RDTI.** None of the 82 Treasury Laws Amendment Acts of 2020-2026 on the FRL amends ITAA 1997 Division 355, except the *TLA (A Tax Plan for the COVID-19 Economic Recovery) Act 2020*. I checked all 82 by text search. That Act was enacted on 2020-10-14 (category `enacted_pre2021`); Sch 4 applies to income years from 2021-07-01. Acts outside the TLA series were not searched for Div 355 changes (see Q6). The *IR&D Amendment (Industry Innovation and Science Australia) Act 2021* renames the RDTI co-administrator.
6. **Australian Jobs Act 2013.** No amending Act of 2021-2026 other than consequential amendments was found. The compilations are FCFCOA 2021 and ART 2024. The latest compilation is dated 2024-10-14, with no unincorporated amendments. No record was written.
7. **Cheaper Home Batteries rests on regulations, not an Act.** The *Renewable Energy (Electricity) Amendment (Cheaper Home Batteries Program) Regulations 2025* (F2025L00765; made 2025-06-26; in force from 2025-06-28) and the *Renewable Energy Legislation Amendment (2026 Measures No. 1) Regulations 2026* (F2026L00093) are recorded as `bill_type: legislative_instrument`. The 2026 Regulations add the tiered capacity rule, a declining factor from 6.8 to 2.1 through 2030, and a CER function to buy and surrender STCs. The REE Act 2000 itself had only consequential amendments in 2021-2026.
8. **EPBC reform.** The *Environment Protection Reform Act 2025* (No. 68, 2025; assent 2025-12-01) and six related Acts (Nos 63-69 of 2025) are enacted. Commencement was staged, with EPR Sch 1 items entering the EPBC Act on 2025-12-02, 2026-02-20, 2026-08-24 and 2026-12-01. EPR does **not** amend s 140A. New ss 33C and 46C bar accredited State frameworks from approving nuclear power plants. The four charges imposition Acts (Nos 64-67) are not recorded individually.
9. **Fuel security, 2026.** The Appropriation (Fuel Security Response) Acts (No. 1) and (No. 2) 2025-2026 (Nos 23-24, 2026) give Advances to the Finance Minister capped at $800 million and $1,200 million for fuel-security expenditure. They are recorded as `fiscal_measure: authorized`, as a ceiling on determinations. Whether either Schedule itself appropriates amounts could not be read: the bold and italic distinction is lost in the Word text extraction. Determinations made under the advances were not searched.
10. **NAIF.** The 2021 Act extended the decision deadline to 2026-06-30, and the 2026 Act extends it to 2036-06-30. The 2026 Act commenced 2026-07-01, the day after the old deadline. The s 41 special appropriation was raised from $5 billion to $7 billion by the 2023 Act and is recorded as `authorized`, as a cumulative ceiling.
11. **Treasury Laws Amendment (Foreign Investment) Act 2024.** Despite the title, it amends only the International Tax Agreements Act 1953, for State foreign-purchaser surcharges. It is recorded with no provision.

## Not recorded / could not fetch

- ParlInfo and APH bill homepages, Bills Digests, Selection of Bills reports and committee reports: all HTTP 403.
- The Leg_major batch already holds the *Future Made in Australia (Omnibus Amendments No. 1) Act 2024*, whose Sch 1 adds EFIC's national economy and net zero functions (s 23B). It is not duplicated here.
- The House select committee on nuclear energy and any 48th Parliament nuclear-repeal bills: none were found by search. I could not check the ParlInfo bill lists.

## Open questions for a human reviewer

- **Q1 (priority 1).** The Anti-Dumping Commission was renamed the Australian Trade Remedies Commission from 2026-09-29. Should `au_adc` keep its id with a renamed label (and `operational_status: active_restructured`)? Cross-check with the inst batch.
- **Q2 (priority 1).** `au_crit_min_reserve_authority`: confirm its legal basis as EFIC Act s 7(1)(dh), s 23BA and s 66AA as inserted by Act No. 21, 2026. The EFA release ties the Critical Minerals Strategic Reserve to the National Interest Account. Also check whether any Budget measure or special account for the Reserve exists separately (not found).
- **Q3 (priority 1).** Committee referrals for the 46th Parliament bills could not be sourced, so no rows were written. These are the SLACI Bill 2020 (PJCIS advisory report expected), the SLACIP Bill 2022, the FIRPANS Bill 2020 (Senate Economics expected), the Fuel Security Bill 2021, and the NAIF 2021 and 2023, NAIF 2026 and EFIC SR 2026 bills. Check ParlInfo. Committee ids `aus46_sen_fadt_leg` (used), `aus46_sen_econ_leg` and `aus46_jnt_pjcis` are not in the parliament batch.
- **Q4 (priority 2).** The two lapsed nuclear bills (s1354 from 2022; s1098 from 2017) rest only on search snippets. Confirm the sponsor, the lapse date and the committee report date. The snippet lapse dates (2025-07-21; 2022-07-25) look like the day before the next Parliament's opening, not the dissolution date. Also check whether any nuclear-prohibition repeal bill was introduced in the 48th Parliament.
- **Q5 (priority 2).** Commencement dates were not checked for:
  - the ANNPS Act 2024 (Proclamation, at the latest 2025-10-25);
  - DTC Amendment Sch 1, recorded as 2024-09-01 from the compilation history;
  - the SOCI ERP Schs 1-4 (2024-12-20) and Sch 5 (2025-04-04), also from the compilation history.

  Check the Proclamations.
- **Q6 (priority 2).** RDTI: non-TLA Acts of 2021-2026 that touch ITAA 1997 Div 355 were not searched. Check the ITAA 1997 compilation notes for Div 355.
- **Q7 (priority 3).** FSR appropriation Acts: read the PDF to see whether any bold Schedule amounts are appropriated beyond the advances. Find any Finance Minister determinations under s 10 and s 12 (FRL search for "Advance to the Finance Minister ... Fuel Security").
- **Q8 (priority 3).** The `au_frl_titles_api` source row is shared with leg_major. My note adds "versions" use. Merge the two rows.
- **Q9 (priority 3).** Institution ids not in the master list: the National Environmental Protection Agency (from 2026-07-01) and the Head of Environment Information Australia. NEPA provisions currently list `au_dcceew` only.

## Verification

Adversarial verification on 2026-12-20/21. I re-queried the FRL titles API for all 32 Acts and instruments. Title, Act number, Royal Assent or making date, in-force status and originating ParlInfo bill id all match (32/32). I also re-downloaded and read the as-made text of 21 Acts or instruments for the provisions with the most weight. Those covered the EFIC Strategic Reserve and Equity Acts; NAIF 2021, 2023 and 2026; the FSR appropriation Acts (Nos 1 and 2); the Fuel Security Act; the DTC Amendment Act; DLA NNP; ANNPS; EPR, NEPA and EIA; EPBC Reconsiderations; Customs Safeguard; the Regulatory Reform Omnibus Act 2026; the Tax Plan Act Sch 4; TLA 2022 M3; IR&D IISA; FIRPANS; SLACI; SLACIP; and the two battery regulations. Compilation histories were read for the EPBC, SOCI, DTC, ARPANS and Fuel Security Acts. I fetched the EFA media release of 2026-04-01, which confirms the Act gives effect to the Critical Minerals Strategic Reserve under the National Interest Account. I ran two WebSearches, on the s1098 bill and the EPR committee.

**Corrections made**
1. **Fuel Security Act 2021 s 58 (material).** The record said "no amount specified". In fact s 58 appropriates the CRF *to the extent of $2,047 million* for FSSP in relation to quarters ending on or before 2030-06-30, in the Act as made and the compilation of 2025-12-05. I added `amount_aud: 2047000000` and `fiscal_measure: authorized` (a statutory ceiling, not commitment or payment). The pt3 provision summary, the legislation summary and the provision_authority row are corrected to match.
2. **Appropriation (Fuel Security Response) Acts Nos 1 and 2 2025-26.** Section 6 of each Act states that the Schedule total is **nil**. Money is therefore available only through Finance Minister determinations under the advance (s 10 cap $800m; s 12 cap $1,200m). This resolves Q7 in part, and the status notes are corrected. I removed the instrument `strategic_stockpile` from both advance provisions: the Acts say "responding to circumstances relating to fuel security" and do not mention reserves or stockpiles.
3. **Environment Protection Reform Act 2025 provisions.** Five provisions had `effective_date` 2025-12-02, but only Sch 1 items 116A and 571 and Sch 1A commenced that day. I matched Schedule items to sections in the as-made text and then to the EPBC compilation history. The corrected dates are:
   - ss 136A-136C and 146FA-146FC (items 237, 283): 2026-12-01.
   - s 157A (item 291): 2026-12-01; ss 157H-157U (item 292): 2026-02-20.
   - s 33C (item 85) and s 46C (item 117): 2026-08-24; s 22 radiological exposure action (item 35): 2026-12-01.
   - s 84A (item 191): partly 2026-08-24 and partly 2026-12-01; s 146AA: 2026-12-01.
   - bioregional plans (item 323): partly 2026-08-24 and partly 2026-12-01.

   provision_authority rows were updated to match.
4. **ANNPS Act 2024 provisions.** `effective_date` was the assent date (2024-10-24). The Act commences by Proclamation, and FRL column 3 shows 25 October 2025, so I changed the date to 2025-10-25. The FRL annotation reads "(paragraph (b) applies)", which does not match the column 2 text as printed. The Proclamation was not read (Q5 still open, priority 3).
5. **TLA (2022 Measures No. 3) Act 2022.** Sch 1 commenced 2023-01-01 (s 2 item 2). Status note updated.
6. **Two amending regulations (F2025L00765, F2026L00093).** The limitations field had been copied from the Act records ("Royal Assent, second reading speech") and is rewritten. The FRL status is "Repealed": they are spent amending instruments, and the amendments remain in the principal Regulations. This is noted so the status is not read as policy repeal.
7. **Nuclear Fuel Cycle (Facilitation) Bill 2017 (s1098).** A search-result summary gives the sponsor as Senator Cory Bernardi; introduced 2017-11-14; lapsed 2019-07-01; restored 2019-07-04; lapsed 2022-07-25. Added as leads only; the record stays `ai_extracted`.
8. **legislation_committee, EPR Bill.** Referral date 2025-10-30 added from a search-result summary. The "REPORT - April 2026" date is plausible: the committee reported after the bills had passed (reporting date 2026-03-24). The row stays `ai_extracted`.

**Confirmed (no change):** the following were read in the primary text.
- EFIC SR Act: s 7(1)(dh), s 23BA, ss 27(4C)-(4D), s 66AA, s 90A (Sch 1 Part 2 item 49), the PGPA s 105B disapplication, and commencement 2026-04-01/02.
- NAIF Acts: deadline to 2026-06-30 (2021); s 41 raised from $5bn to $7bn (2023); deadline to 2036-06-30, s 9(3A)-(3E) and s 43 reviews (2026).
- DTC Amendment Act: ss 10A-10C (items 15-19); Sch 1 commenced by Proclamation and appears in the compilation from 2024-09-01.
- DLA NNP 2023: items 1-9.
- Customs Safeguard Act 2026: s 269SMB rename to the Australian Trade Remedies Commission from 2026-09-29; Division 6B.
- Omnibus 2026: commencement of Sch 1 Part 5, Sch 3 and Sch 4 Parts 2-5 on 2026-09-19.
- Tax Plan Act Sch 4: rates of 18.5 points, 8.5%/16.5% split at 2% intensity, $150m threshold, application from 2021-07-01.
- FIRPANS and SOCI section numbers.
- TLA 2022 M3 penalty changes.
- Battery regulations: commencement dates and content.
- NEPA and EIA: commencement 2026-07-01.

**Not verified / residual.** All 13 legislation_committee rows and both lapsed-bill records still rest on search snippets (APH/ParlInfo 403). `aus46_*` committee ids remain missing from the parliament batch. The FIRPANS Sch 3 register provision carries effective_date 2021-01-01, although the register itself started 2023-07-01. All enumerated values were checked against vocab.yml, instruments.csv and sectors.csv: no invalid values. Committee ids other than aus46_sen_fadt_leg exist in the parliament staging batch. No records were deleted. No invented records were found.
