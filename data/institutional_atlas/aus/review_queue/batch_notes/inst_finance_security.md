# Batch inst_finance_security: notes (2026-12-20)

Scope: 24 institution records (public finance, trade, defence, security, workforce, oversight, subnational) and
22 `institution_authority.csv` rows. Files: `institutions.yml`, `institution_authority.csv`, `sources.csv`, `notes.md`.
No other crosswalks were written: program roles, evidence links and arrangements for these institutions belong to the
program and arrangement batches.

## What was done

* Acts read in full for the cited sections from the latest Word compilations on the Federal Register of Legislation
  (downloaded through `api.prod.legislation.gov.au/v1/documents`; the `latest/text` HTML pages are a JavaScript app and
  return no text to curl): NRFC Act 2023, EFIC Act 1991 (incl. Strategic Reserve amendments, No. 21, 2026), NAIF Act
  2016 (incl. No. 60, 2026 extension to 30 June 2036), Infrastructure Australia Act 2008, Jobs and Skills Australia Act
  2022, Australian Border Force Act 2015, Austrade Act 1985, Auditor-General Act 1997, Parliamentary Service Act 1999
  (PBO, Part 7 Div 2), SOCI Act 2018, Defence Trade Controls Act 2012, Competition and Consumer Act 2010 (vol. 1).
* Administrative Arrangements Orders of 13 May 2025 (as amended 1 July 2025), 23 June 2022 and 18 March 2021 read for
  department names, matters and legislation administered.
* EFA Annual Report 2025-26 (PDF) and NAIF Annual Report 2025-26 (PDF) read for exposures, facility limits,
  commitments, drawdowns and EFA staffing. Budget 2026-27 Budget Paper No. 2 read for AIFFP, CMSR, NRFC Economic
  Resilience Program, Fuel and Fertiliser Security Facility and Defence industry measures.
* cisc.gov.au and homeaffairs.gov.au pages read with curl.

## Could not fetch

nrf.gov.au (403, incl. annual report and quarterly investment reports); finance.gov.au (403); aiffp.gov.au and
dfat.gov.au (403); defence.gov.au and minister.defence.gov.au (403); accc.gov.au (403); aph.gov.au (403);
austrade.gov.au, dewr.gov.au, jobsandskills.gov.au, infrastructure.gov.au, infrastructureaustralia.gov.au,
anao.gov.au, pbo.gov.au, directory.gov.au (timeouts from curl; WebFetch also failed where tried).

## Verification

source_checked: au_nrfc, au_efa, au_naif, au_dfat, au_austrade, au_defence, au_homeaffairs, au_abf, au_accc, au_dewr,
au_jsa, au_ditrdca, au_ia, au_anao, au_pbo (15 of 24). ai_extracted: au_dfat_aiffp, au_defence_odis, au_asca,
au_defence_dec, au_cisc, au_jscs and the three subnational categories (9 of 24). Limitations on each record say what
was not checked. Conflicts flagged on au_efa (CMF size vs IPS), au_naif (project count) and au_cisc (name).

## Open questions for a human reviewer

1. [P1] NRFC commitments: no primary figure for cumulative investments, amounts credited to the Special Account under
   s 52(2) determinations, or capital deployed. Read the NRFC 2025-26 annual report / quarterly investment report
   (nrf.gov.au blocked here) and add `historical_deployment` and `available_funding` entries.
2. [P1] Critical Minerals Facility size: EFA AR 2025-26 p. 13 gives $5 billion including $1 billion for the CMSR; IPS
   record AUS-CRITICAL-MINERALS-FINANCE says AUD 4bn. Confirm whether the $1bn CMSR allocation is the difference and
   correct the IPS wording if so.
3. [P1] au_crit_min_reserve_authority: the row `au_efa -> au_crit_min_reserve_authority (administrator)` assumes the
   master authority is the EFIC Act Strategic Reserve function (ss 7(1)(dh), 23BA, 66AA, inserted by No. 21, 2026).
   The authorities batch should confirm. BP2 2026-27 p. 121 adds $150.0m over four years for stockpiling and $20.4m
   for DFAT/DISR operating costs.
4. [P1] CISC name: cisc.gov.au body text says "Critical Infrastructure Security Centre"; footer links still say "Cyber
   and Infrastructure Security Centre". Confirm whether and when the centre was renamed (record kept as
   active_restructured with conflict_flagged).
5. [P2] AIFFP: establishment date, total grant + loan capacity, governance and the legal basis for AIFFP grants
   (FF(SP) Regulations Schedule 1AB item) not checked. Only the EFA NIA limit ($3bn, Pacific only) and the 2026-27
   Budget measure ($550.0m over ten years) are recorded.
6. [P2] ASCA, ODIS and Defence Export Controls are recorded from search-result leads and statute only; check against
   Defence PBS / annual report (ASCA $3.4bn over a decade announced 2023-04-28 is recorded as budget_request,
   ai_extracted). Check the reg 13E delegation for DEC.
7. [P2] Jobs and Skills Councils: number, legal form, funding and the councils covering energy, manufacturing and
   mining not checked. `institution_type: interagency_body` is a vocabulary compromise: vocab has no type for
   government-funded non-government bodies (consider adding one).
8. [P2] Authority records not in the master list that these institutions rest on (listed in ids_referenced_missing):
   au_austrade_act_1985, au_abf_act_2015, au_ag_act_1997, au_psa_1999_pbo (Parliamentary Service Act Part 7 Div 2),
   au_jsa_act_2022. No institution_authority rows were written for them.
9. [P2] Rows against au_disr and au_finance for the NRFC Act (both outside this batch's institution scope) record the
   "Ministers" of s 5; keep or move to the inst_core batch at merge.
10. [P3] Parliamentary Service Act: the latest Word compilation returned is from 2019-03-01; check for later
    compilations affecting PBO provisions.
11. [P3] DITRDCA acronym: name per 2025 AAO is Department of Infrastructure, Transport, Regional Development,
    Communications, Sport and the Arts; acronym 'DITRDCSA' is assumed. Master id au_ditrdca kept.
12. [P3] Budget and staffing figures were recorded only for EFA (staffing). Departmental PBS appropriations for DFAT,
    Defence, Home Affairs, DEWR and DITRDCSA were not extracted.
13. [P3] EFA Defence Industry Growth Facility limit is stated in USD (US$3 billion); recorded with `amount_usd`
    because no AUD figure is given.

## Verification (adversarial verifier, 2026-12-21)

Verdict: **pass with corrections**. No invented records or rows were found; nothing was deleted. Every enumerated
value matches `config/institutional_atlas/aus/vocab.yml`; every source_id used has a sources.csv row; YAML and CSVs
parse.

Re-fetched primary sources (about 45 claims checked): latest Word compilations of the NRFC, EFIC, NAIF, IA, JSA, ABF,
Austrade, Auditor-General, Parliamentary Service, SOCI, DTCA and CCA (vol. 1) Acts, the Customs (Prohibited
Exports) Regulations 1958, and the 2025, 2022 and 2021 AAOs (all from the register API, with `isCurrent` checked
through the versions endpoint); the EFA and NAIF 2025-26 annual reports; BP2 2026-27 and BP2 2023-24; cisc.gov.au
and homeaffairs.gov.au.

Confirmed as written: NRFC Act No. 12, 2023 (assent 11 Apr 2023, commencement 18 Sept 2023), s 52 $5bn + $10bn before
2 July 2029, s 63(3) exclusions, board of the Chair plus 6 to 8 members, ss 71-72. EFIC Act Strategic Reserve
amendment No. 21, 2026 (assent 1 Apr 2026, commencement 2 Apr 2026), ss 7(1)(dh), 23B(2)/23BA(2) referral
requirement, 27(4A)-(4D), 29(3A), 34, 81, 90A (first review before 31 Dec 2029); No. 120, 2024 (commencement 11 Dec
2024). EFA AR facility limits on p. 13 ($5bn CMF incl. $1bn CMSR; $3bn AIFFP; US$3bn DIGF; $2bn SEAIFF; $7.5bn FFSF),
exposures ($2.87bn CA; $4.19bn NIA), 228 staff, the 21 Nov 2018 AIFFP direction. NAIF Act s 8 (30 June 2036, No. 60,
2026), s 13, s 41 $7bn, s 43; NAIF AR figures ($4.5bn, 35 projects, $3.082bn drawn, $188.1m). BP2 2026-27 figures
(pp. 64-65, 91, 121). AAO 2025 Part numbering, the DITRDCSA name (Order signed and in effect 13 May 2025) and the
legislation lists. CCA ss 6A(1AA), 7(3)(c), 44AE, Part IVA. ABF Act No. 40, 2015, ss 9 and 11(3). JSA Act No. 51,
2022. PBO ss 64A-64F and 64X-64XA. Auditor-General Act ss 8, 17(2). IPS owner strings and IPS 'AUD 4bn' CMF wording.

Corrections made in place:
1. au_efa: the 2025-26 facilities-signed note said "NIA alone: $6 billion". The source gives NIA facilities signed
   as $3.9bn over 16 transactions; $6bn is the value of contracts and investments those facilities *supported*. The
   note is corrected, and the staffing entry now has a location and a verification_status.
2. au_asca: the $3.4bn figure was only a search snippet. It is now checked against BP2 2023-24 p. 91 ($3.4bn over 10
   years from 2023-24, met from within existing Defence resourcing; budget_request, source_checked) and source
   au_bp2_2023_24 is added. The record stays ai_extracted because the 1 July 2023 start and the programs it replaced
   are still unchecked.
3. au_nrfc, au_dfat, au_defence, au_ditrdca: Budget 2026-27 items are now labelled as announced measures or Budget
   estimates, not appropriations. The Defence page reference is corrected to p. 78.
4. au_cisc: SOCI Part 3A was described as "government assistance"; its title is "Responding to serious incidents".
   The limitations now record the rename leads (SEN News, undated, snippet only; iTnews 2023-01-20 reports a
   restructure with no rename). The conflict flag stays.
5. au_defence_dec: reg 13E and 13EJ were read. The Defence Minister grants permission, and 13EJ allows delegation to
   Defence officers. The row's source is now au_reg_cper_1958_comp (it previously cited the AAO, which does not list
   regulations). It stays ai_extracted because the branch's delegation is unconfirmed. A new row au_defence ->
   au_customs_pe_regs_13e (decision_maker, source_checked) was added, and the source au_reg_cper_1958_comp was added.
6. au_jsa: valid_from 2022-11-16 and history added (assent 9 Nov 2022; No. 54, 2023 amendment).
7. au_ia: history added (commencement 9 Apr 2008; No. 117, 2023 created the 3-Commissioner structure from 15 Apr
   2024). The open point about which amending Act did this is closed.
8. au_anao: s 38 read (establishment, listed entity) and added.
9. au_pbo / open question 10 **resolved**: C2019C00092 is the current compilation (versions API: isCurrent true,
   no unincorporated amendments).
10. au_homeaffairs: effective_date 2026-10-21 added (page last-updated date).

Residual items for reviewers (in addition to the open questions above):
* [P2] Still not verifiable here (403s): NRFC deployment figures, AIFFP establishment and grant legal basis, ODIS
  (whole record), the ASCA start date, Jobs and Skills Councils (whole record), and the CISC rename date.
* [P3] au_sub_energy_agencies cites AUS-KURRI-KURRI "(NSW Tallawarra B)" as a state-owned energy business example.
  The IPS title calls Tallawarra B "government-owned", which was not checked and may be wrong.
* [P3] `effective_date` is missing on 10 provenance blocks (the US records also omit it in places). This is
  acceptable, but fill it at merge if the schema requires it.
