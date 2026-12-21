# Batch h_registries: harmonisation of canonical AUS records (round 2)

Date of work: 2026-12-21. The as_of and date_accessed fields use 2026-12-20, as the brief requires. Text notes give the real fetch date, 2026-12-21.

The batch edited these canonical files in place: institutions.yml, programs.yml, committees.yml, international_arrangements.yml, crosswalks/program_sector_node.csv, crosswalks/ips_mapping_review.csv and crosswalks/institution_program_role.csv. crosswalks/arrangement_institution.csv needed no change. New sources are in `_staging/h_registries/sources.csv` (6 rows).

Every edited YAML and CSV file was re-parsed with `python -I` after editing. The '#' header lines were kept. CSV files keep CRLF line endings and minimal quoting, which a byte-identical round-trip test confirmed before editing. Every source_id referenced in the edited files exists in the canonical sources.csv or in the staging sources.csv.

## Sources fetched in this session (2026-12-21)
- budget.gov.au Budget 2026-27 'Security and investment' page (`au_budget_2026_27_security`). It states that the Reserve 'will draw on $1 billion from the previously expanded $5 billion Critical Minerals Facility for transactions', plus $150 million for stockpiling and $20.4 million for operation. The page does not give $1.2bn.
- Customs Amendment (Safeguard Inquiries) Act 2026, No. 92, 2026, as made (Word file; `au_act_customs_safeguard_2026`):
  - assent 28 Sep 2026;
  - Schedule 1 commences 29 Sep 2026 (s 2 table item 2);
  - Schedule 1 item 7 substitutes s 269SMB, so the body is 'now to be known as the Australian Trade Remedies Commission'.
- Capacity Investment Scheme Program Instrument 2023, F2023L01481, as made (Word file; existing source `au_frl_cis_instrument_asmade_2023`). It is 'Dated 7 November 2023' and commences 'the day after this instrument is registered'. The Register details page gives registration on 08 Nov 2023.
- Future Made in Australia (Production Tax Credits and Other Measures) Act 2025, No. 9, 2025, as made (Word file; `au_ptc_act_2025`), s 2 table:
  - Sch 1 Pt 1 commences on the later of two quarter-days: the first after assent, and the first after the Guarantee of Origin Act commences.
  - Sch 2 commences 1 April 2025.
- cisc.gov.au home and About us pages, fetched with curl (`au_cisc_home` new; `au_cisc_about`).
- asl.org.au home, About us, Corporate governance and CIS tenders pages, fetched with curl (all new sources). The earlier 403s did not recur.
- NSW Government ASL tenders page (`au_nsw_asl_tenders`), fetched with curl.
- AEMO notice of delegation of the CIS WEM functions, 12 Aug 2024 (`au_aemo_cis_wem_delegation_2024`), PDF text extracted.
- business.gov.au pages, fetched with curl:
  - Quad Clean Energy Supply Chain Diversification Program (`au_bga_quad_diversification`);
  - Industry Growth Program (`au_bga_igp`, new).
- MYEFO 2026-27 Appendix A (Word file; `au_myefo_2026_27`): the Industry Growth program saving.
- Not reachable or not usable:
  - directory.gov.au ERC page (HTTP 403);
  - pmc.gov.au Cabinet Handbook Annex A (no content returned);
  - minister.industry.gov.au GAPC release (HTTP 403);
  - homeaffairs.gov.au news item (HTTP 403).
- Web searches (3 in total): the CISC name, the ERC chair, and Green Aluminium Production Credit legislation.

## Changes by brief item

### (1) Critical Minerals Facility and Strategic Reserve
- `institutions.yml` au_efa:
  - Rewrote the note on the CMF financial_position row. The figures form a dated sequence, not a conflict: $2bn on 2021-09-28, $4bn after the PM release of 2023-10-24, and $5.0bn from MYEFO 2025-26. The IPS figure of AUD 4bn is the size before MYEFO 2025-26.
  - Reset provenance.conflict from `conflict_flagged` to `none`.
  - Rewrote limitations to describe the sequence and the Budget-page wording. The EFA page's $1.2bn is treated as a headline for the components, not a conflicting figure.
  - Added provenance sources: au_budget_2026_27_security, au_pm_release_2023_10_24 and au_myefo_2025_26.
- `programs.yml` AUS-CRITICAL-MINERALS-FINANCE: added a harmonisation sentence to limitations. Facility size is the dated sequence; the funding rows are successive limits and are never summed; $1bn is drawn for Reserve transactions. The record's values were already consistent, so nothing else changed.
- `programs.yml` AUS-CRITICAL-MINERALS-RESERVE: added a harmonisation sentence to limitations.
  - $1bn of the $5bn CMF for transactions, plus $150m stockpiling, $20.4m operation and $6.8m establishment.
  - The $1.2bn on the EFA page is a headline for these components.
  - The IPS label '$1bn offtake' describes the same $1bn allocation.
  - The $1bn is part of the $5bn, not additional to it.
- Not in this batch's files: appropriations_accounts.yml AU-DISR-1.3 still describes the Strategic Reserve as a '$1 billion Critical Minerals Facility'. The accounts batch should reword it, for example: '$1 billion drawn from the $5 billion Critical Minerals Facility'.

### (2) au_cisc name
- The official site uses 'Critical Infrastructure Security Centre' in the homepage title, h1 and meta description (last updated 7/12/2026), and the About us body text uses the same name. Only og:title and the social-media link labels still say 'Cyber and Infrastructure Security Centre'.
- `institutions.yml` au_cisc:
  - name kept as Critical Infrastructure Security Centre, with former_names kept;
  - status_note rewritten;
  - conflict reset from `conflict_flagged` to `none`;
  - limitations updated;
  - au_cisc_home added to provenance;
  - verification stays `ai_extracted` (establishment date and delegations not checked).
- `committees.yml` aus47_sen_lca_leg and aus48_sen_lca_leg: the relevant_policy_functions item now reads 'Critical Infrastructure Security Centre, formerly Cyber and Infrastructure Security Centre'.
- Not in this batch's files: `crosswalks/institution_authority.csv` row au_cisc/au_soci_act_2018 still says 'Cyber and Infrastructure Security Centre'. The authorities batch should update it.

### (3) au_adc to Australian Trade Remedies Commission
- `institutions.yml` au_adc:
  - name shortened to 'Australian Trade Remedies Commission';
  - `former_names` added: Anti-Dumping Commission, valid_to 2026-09-28, source au_act_customs_safeguard_2026;
  - status_note commencement corrected to whole-Schedule commencement on 2026-09-29 (s 2 table item 2), replacing 'Sch 1 items 1-23 and 25';
  - limitations record the change;
  - au_act_customs_safeguard_2026 added to provenance.
- `committees.yml`:
  - aus47_sen_econ_leg keeps the historical name and adds a note of the 2026 renaming;
  - aus48_sen_econ_leg now reads 'Australian Trade Remedies Commission, named Anti-Dumping Commission until 2026-09-28; Act No. 92, 2026 Sch 1 commenced 2026-09-29'.
- Not in this batch's files: the accounts_budget AU-DISR-1.1 note still says 'Anti-Dumping Commission'.

### (4) au_asl
- `institutions.yml` au_asl:
  - parent_id restored to `au_aemo`. ASL's governance page says 'ASL is a subsidiary of the Australian Energy Market Operator (AEMO). Our Members are AEMO and the NSW Government.'
  - operational_functions now cover:
    - the CIS tender delivery role (ASL conducts the tender; the Australian Government determines which projects are supported);
    - NSW Tender Round 2 with CIS funds;
    - SA FERM Scheme Administrator.
  - governance_independence and status_note rewritten.
  - verification raised from `ai_extracted` to `source_checked`; four asl.org.au sources added.
  - geography mapped (see item 7).
  - limitations note that the 2023 CIS explanatory statement names DCCEEW and AEMO, not ASL, as delivery partners.
- `institutions.yml` au_aemo: organizational_structure now cites ASL's statement that it is AEMO's subsidiary. AEMO's share is not stated.
- `crosswalks/institution_program_role.csv`:
  - au_asl / AUS-CIS:
    - role changed from `allocator` to `administrator`, because ASL runs the tender and the Commonwealth decides which projects are supported;
    - source changed from au_websearch_cis_2026 (search summaries) to au_asl_cis_tenders;
    - verification raised from `ai_extracted` to `source_checked`;
    - effective_date blanked, because the start of the NEM engagement is not stated.
  - au_asl / AUS-STATE-RENEWABLE-AUCTIONS:
    - source changed from au_state_schemes_unfetched to au_nsw_asl_tenders, which states the Consumer Trustee role;
    - verification raised to `source_checked`;
    - geography changed to 'Australia (state and territory)'.
- Not in this batch's files: `crosswalks/institution_authority.csv` rows 51 and 170 (au_asl / au_cis_authority) can now cite au_asl_cis_tenders and au_aemo_cis_wem_delegation_2024.

### (5) CIS dates
- `programs.yml` AUS-CIS states which date is which:
  - made 2023-11-07 (the instrument is 'Dated 7 November 2023');
  - registered 2023-11-08;
  - commenced 2023-11-09, the day after registration under s 2.
- effective_date, valid_from and the 2024-01-01 snapshot hold the commencement date. The history entry and limitations were updated, and au_frl_cis_instrument_asmade_2023 was added to provenance.
- The Register details page shows the as-made version in effect from 08 Nov 2023, its registration date. The commencement provision itself gives 9 Nov; this is noted.

### (6) FF(SP) Regulations '2018'
- No '2018' reference to the FF(SP) Regulations was found in any file this batch may edit. Every mention is to the 1997 Regulations (F1997B02816) or carries no year. No change.

### (7) Geography values
- `institutions.yml`:
  - au_aemc, au_aemo and au_ecmc: 'Australia (Commonwealth and states, intergovernmental)' -> 'Australia (Commonwealth)'. The intergovernmental detail moved to limitations.
  - au_asl: 'Australia (Commonwealth and New South Wales)' -> 'Australia (state and territory)'. ASL's appointments rest on NSW law, the WA WEM Rules and SA arrangements; its CIS role is a delivery-partner engagement. The detail is in limitations.
- `crosswalks/program_sector_node.csv` (14 rows): the following labels -> 'Australia (Commonwealth)', with the detail appended to limitations:
  - 'Australia (imports from China)' (AUS-ADCVD-SILICON-METAL, AUS-ADCVD-CABLES);
  - 'Australia (Northern Australia)' (9 AUS-NAIF-LOANS rows);
  - 'Australia (imports)' (AUS-TARIFF-CONCESSIONS).
- `crosswalks/ips_mapping_review.csv`: 3 blank geographies (AUS-ADCVD-SILICON-METAL, and AUS-ADCVD-CABLES x2) -> 'Australia (Commonwealth)'.
- After the edits, a scan of all eight files finds no geography outside the three allowed labels.

### (8) Arrangements shared with the US Atlas (`international_arrangements.yml`)
- USAU-M2:
  - signed_date 2025-10-20 kept.
  - limitations explain the time-zone difference. 20 Oct was the signing day at the White House (US Eastern time), which was 21 Oct 2025 in Australian Eastern Daylight Time. That is the date of the PM release and of the US Atlas value, 2025-10-21.
  - conflict reset from `conflict_flagged` to `none` (same event, time-zone difference only). The US file was not edited.
  - Reviewer note: the brief calls 2025-10-20 the 'Australian date'. Strictly, 20 Oct is the Washington-local date and 21 Oct the Australian-local date. The value already in the AU file was kept as instructed, with both dates explained.
- CCRM-M1: name aligned to the US record, 'Forum on Resource Geostrategic Engagement (FORGE), successor to the Minerals Security Partnership (MSP)'. The old name is in status_note.
- CCRM-M4:
  - name aligned to the US record, 'G7 Critical Minerals Action Plan (and Critical Minerals Production Alliance)';
  - status_note records the old name, that Australian participation in the Alliance is not established, and the partner-list difference (this record adds USA, IND and KOR as endorsing leaders);
  - partners not changed.
- CSOL-M1: name kept. The Australian official program page (business.gov.au, re-fetched) gives 'Quad Clean Energy Supply Chain Diversification Program'. Both names are noted in status_note, including the US name 'Quad Clean Energy Supply Chains Initiative and Diversification Program'.
- QUAD-M3: name aligned to the US order of agencies '(EXIM, EFA, ECGC, NEXI)'. The old name is in status_note.

### (9) Stage 'All' in program_sector_node
- None of the 11 rows with stage 'All' is for an explicitly whole-chain program. All are horizontal, sector-neutral eligibility rows: AUS-RDTI, AUS-FIRB-SCREENING, AUS-DEFENCE-EXPORT-CONTROLS, AUS-CPR-PROCUREMENT, AUS-AIP-PLANS, AUS-EFA-NATIONAL-INTEREST, AUS-AIFFP, AUS-SEA-IFF, AUS-NAIF-LOANS, AUS-TARIFF-CONCESSIONS and AUS-EMDG.
- Stage was blanked in all 11 rows. tech 'All' was kept, following the data-dictionary convention for horizontal rows, and the change was appended to each row's limitations.
- `ips_mapping_review.csv` had no 'All' stage rows.
- Engine note for review:
  - `R/institutional_atlas/ia_query.R` treats a blank (NA) stage like 'All'.
  - `R/institutional_atlas/ia_v02.R` matches only `stage %in% c(s, "All")`, so horizontal rows with a blank stage may no longer cover IPS cells in the v0.2 coverage comparison, unless blank is read as NA and handled there.
  - Check the AUS build output after rerunning.

### (10) PTI commencement
- AUS-HYDROGEN-PTI (2026-01-01, Sch 1 Pt 1) and AUS-CRITICAL-MINERALS-PTI (2025-04-01, Sch 2) were already consistent with the s 2 table of Act No. 9, 2025. No change.
- `institutions.yml` au_ato:
  - The PTI operational_functions item now states both commencement dates and the commencement rule from the s 2 table.
  - limitations record that Sch 2's 1 April 2025 is stated in column 3 of the s 2 table. Sch 1 Pt 1's 1 January 2026 depends on when the Guarantee of Origin Act commenced; that date is taken from the AUS-HYDROGEN-PTI verifier and was not re-read here.
  - Verification unchanged.

### (11) au_cabinet_erc chair
- Not resolved. The directory.gov.au ERC page returned 403 and pmc.gov.au Annex A returned no content.
- A new web-search summary again lists Senator Katy Gallagher as Chair, with Jason Clare (Deputy Chair), Don Farrell, Murray Watt and Patrick Gorman. The edition date is not shown.
- The attempt was added to limitations. conflict_flagged and ai_extracted were kept.

### (12) AUS-GAS-RESERVATION
- Already consistent; no field changes:
  - name follows the enacted Act;
  - status `funded_not_launched`, the vocab value for 'legislated to start on a future date': enacted 2026-12-02, ss 3-110 from 2027-01-01, licences from 2028-01-01;
  - snapshots not_yet_in_force / not_yet_in_force / funded_not_launched;
  - program_authority row links au_dgr_act_2026, which now exists in authorities.yml (legislation id au-domestic-gas-reservation-act-2026).
- Added a consistency note to limitations. It also explains why funding_type is `none` while a $4.947m departmental row exists: that money is administration, not payment to participants.
- Not in this batch's files:
  - The program_authority.csv row 107 limitation 'Authority id not in master list' is now stale.
  - Source id `au_dgr_act_2026` equals authority id `au_dgr_act_2026`, a source/authority id collision that the brief forbids for new ids. It predates this batch; the sources batch should rename it.

### (13) AUS-ALUMINIUM-SUPPORT
- No Act, bill or program instrument for the Green Aluminium Production Credit was found. A web search on 2026-12-21 returned design-consultation pages (HTTP 403 to WebFetch) and a PBO 2025 election costing.
- implementation_status changed from `active` to `funded_not_launched`, and the 2026-12-20 snapshot status likewise.
  - Portland ended in 2024-25.
  - GAPC is a Budget measure, recorded as proposed, not legislated.
  - Boyne, Bell Bay and Tomago are budget commitments with no executed agreement confirmed.
- status_note, the snapshot note and limitations were rewritten accordingly. The Register was not searched title by title, so a later instrument cannot be excluded. Missing evidence is not absence.

### (14) Industry Growth Program
- Status `closed_to_new_awards` kept; it is now supported by an official source rather than only inferred.
  - business.gov.au, fetched 2026-12-21, states 'This grant is currently closed to applications'.
  - MYEFO 2026-27 Appendix A, re-read, says '$89.1 million over four years from 2026-27 (and $69.0 million per year ongoing) by ceasing the Industry Growth program'.
- status_note and limitations updated; source au_bga_igp added.
- The phased saving (DISR -$4.9m in 2026-27 rising to -$38.0m in 2029-30) is noted as consistent with, but not proof of, continued payments on existing agreements. The closing date is not stated.

## Open items for other batches or human review
1. The accounts_budget batch should fix:
   - the AU-DISR-1.3 '$1 billion Critical Minerals Facility' wording;
   - the 'Anti-Dumping Commission' wording in the AU-DISR-1.1 note.
2. The authorities batch should fix two rows in `crosswalks/institution_authority.csv`:
   - the CISC name (au_cisc row);
   - the ASL source and verification (rows 51 and 170).
3. The programs/authorities batch should refresh the stale note in `crosswalks/program_authority.csv` row 107.
4. The sources batch should rename source id `au_dgr_act_2026`, which equals an authority id.
5. Check the ia_v02 coverage logic for blank stage on horizontal rows (item 9).
6. The ERC chair still needs an official-source read.
7. Confirm the Guarantee of Origin Act commencement date (drives the 1 Jan 2026 hydrogen PTI date).
8. Confirm whether the GAPC has a program instrument or legislation.

## Verification

Adversarial verifier, 2026-12-21 (as_of 2026-12-20). Verdict: **pass, with one reverted change and one item resolved**.

Primary sources re-fetched in this pass:
- **Act No. 92, 2026 (C2026A00092, epub text).** Confirmed:
  - assent 28 Sep 2026;
  - s 2 item 2: Schedule 1 commences the day after assent, 29 Sep 2026;
  - Sch 1 item 7 substitutes s 269SMB, under which the body "is now to be known as the Australian Trade Remedies Commission".
  - The au_adc rename, the former-name valid_to of 2026-09-28 and the commencement of the whole Schedule stand.
- **Act No. 9, 2025 (C2025A00009, epub text).** Confirmed:
  - assent 14 Feb 2025;
  - Sch 2 commences 1 Apr 2025 (column 3);
  - the Sch 1 Pt 1 rule is the later of the first quarter-day after assent and the first quarter-day after the Guarantee of Origin Act commences.
- **Guarantee of Origin Commencement Proclamation 2025 (F2025N00832, epub text).** It fixes 3 November 2025 for the whole Act and was signed 16 Oct 2025.
  - So Sch 1 Pt 1 commenced on 1 Jan 2026. This resolves open item 7.
  - au_ato limitations were rewritten to state the rule correctly. The batch text had said "the later of assent and commencement", which compressed the two quarter-day limbs. The proclamation, which was already in canonical sources, was added to au_ato provenance.
- **CIS Program Instrument 2023 (F2023L01481, epub text).** Confirmed: 'Dated 7 November 2023', commencing the day after registration.
- **Budget 2026-27 'Security and investment' page.** Confirmed:
  - "$1 billion from the previously expanded $5 billion Critical Minerals Facility";
  - $150 million for stockpiling and $20.4 million for operation;
  - no Green Aluminium Production Credit text (the page gives "up to $1 billion" for the Boyne Island smelter).
- **cisc.gov.au (curl).** The title, h1 and meta description read "Critical Infrastructure Security Centre", and og:title reads "Cyber and Infrastructure Security Centre". The au_cisc change stands.

Correction:
- **Item 9 (stage 'All' blanked) is reverted.** Stage 'All' is restored on the 11 horizontal rows in crosswalks/program_sector_node.csv, and their limitations now explain the reversal. Reasons:
  - tech stays 'All' on the same rows;
  - the US Atlas uses stage 'All' on 24 horizontal rows;
  - R/institutional_atlas/ia_v02.R (ia_ips_comparison, run by scripts/71 for `--country aus`) matches only `stage %in% c(s, "All")`, so a blank stage would silently drop these programs from the v0.2 IPS comparison.
  - If the AUS brief's 'leave stage blank' convention is wanted, ia_v02.R must first treat NA like 'All', as ia_query.R does. That is a code change and is not made here.
  - The one stage-blank horizontal row from before this batch (AUS-SUPPLY-CHAIN-RESILIENCE, with tech also blank) is unchanged.

Not re-fetched:
- **asl.org.au.** It returned a Cloudflare challenge and HTTP 403 in this pass. The au_asl source_checked status rests on the batch's own curl fetch on 2026-12-21; re-read it before researcher_verified.
- **Not re-read but accepted:** MYEFO 2026-27 Appendix A, business.gov.au and the AEMO delegation notice.

Checks:
- All canonical YAML and CSV files parse.
- Geography is one of the three allowed labels throughout.
- Every source_id resolves.
- No new source id clashes with an institution, authority or program id.

Still open, outside this batch:
- open items 1-4 (accounts and authority crosswalk wording, the stale row 107 note, and the au_dgr_act_2026 id collision);
- the ERC chair;
- whether the GAPC has an instrument.
