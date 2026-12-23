# Staging batch prog_clean_energy (Australia): notes

As of 2026-12-20. Scope: 16 program records (ARENA, CEFC, hydrogen, solar, batteries, household and community energy, Snowy 2.0).
The records are descriptive only. Amounts are AUD, and different fiscal measures are never added together.

## What was done

- **programs.yml.** One record each for AUS-ARENA-RDD, AUS-ARENA-STORAGE, AUS-SOLAR-SUNSHOT, AUS-BATTERY-BREAKTHROUGH, AUS-FMIA-INNOVATION-FUND,
  AUS-CEFC, AUS-REWIRING-THE-NATION, AUS-HYDROGEN-PTI, AUS-HYDROGEN-HEADSTART, AUS-H2-HUBS, AUS-STATE-H2, AUS-GUARANTEE-OF-ORIGIN,
  AUS-POWERING-THE-REGIONS, AUS-COMMUNITY-ENERGY, AUS-HOME-BATTERIES and AUS-SNOWY-2-EQUITY (Atlas-minted). Each record has snapshots at
  2021-01-01, 2024-01-01 and 2026-12-20, and funding rows only where a source gives the amount.
- **Crosswalks.** program_sector_node, program_instrument, program_authority, institution_program_role, program_budget_account,
  program_appropriations (amount_aud), program_evidence, institution_evidence and ips_mapping_review.
- **appropriations_accounts.yml.** Three accounts this batch needs, all taken from BP4 2026-27: AU-SPAPP-ARENA-ACT, AU-SA-CEFC and AU-SA-RTN.
  Another batch may also create these accounts; if so, keep one copy when merging.
- **Primary sources read in this session:**
  - Federal Register of Legislation full texts, through the epub HTML link on each title page: ARENA Act C7, CEFC Act C3, the PTC Act 2025,
    the GO Act 2024, the compiled FF(SP) Regulations 1997 (C280), the compiled REE Regulations 2001 (C91), and the ARENA, CEFC, IR&D,
    RTN-special-account and HPTI instruments.
  - FRL titles API (`api.prod.legislation.gov.au/v1/titles`) for instrument ids. It works well, but `$orderby` breaks it.
  - Budget Paper No. 2 for 2019-20, 2021-22, October 2022-23, 2023-24, 2024-25 and 2026-27; MYEFO 2026-27 (11 Dec 2026); BP4 2026-27 special
    appropriations and special accounts tables.
  - ARENA funding and news pages, and ARENA's WP search API.
  - CEFC pages.
- **Repository sources.** The NEIS subsidy ledger, cited by record_id for observed use (always ai_extracted), and the Evidence Base (Geddes 2018 findings, INST-043).

## Could not fetch

- dcceew.gov.au timed out with both curl and WebFetch. Missing as a result: program pages for Cheaper Home Batteries, Community Batteries and
  Solar Banks, Powering the Regions guidelines, Regional Hydrogen Hubs, Rewiring the Nation, and the DCCEEW PBS (outcome and program numbers).
- anao.gov.au and ministers.finance.gov.au returned 403 (Snowy 2.0 audits; the 2019 Snowy release).
- aph.gov.au was not tried. The parliament batch reports it returns 403. As a result, no authorizer (bill committee) rows were written.
- Not read: the ARENA program guidelines PDFs (Solar Sunshot, BBI Focus Areas, Hydrogen Headstart, FMIA Innovation Fund) and the text of the GO Rules and Methodology Determination.
- WA and NT hydrogen measures. For SA, only the legislation title page was read.

## Conflicts flagged (both values kept)

- **Solar Sunshot size.** ARENA's funding page (Oct 2026) says a total allocation of up to $850m. ARENA releases (2024-25) say $1 billion.
  BP2 2024-25 says $835.6m over ten years, plus $66.8m a year in 2034-37.
- **FMIA Innovation Fund.** BP2 2024-25 and ARENA (May 2024) say $1.7bn. The ARENA program page says up to $1.5bn.
- **Hydrogen Headstart Round 2.** The ARENA Round 2 page still says up to $2bn. BP2 2026-27 and ARENA's 13 May 2026 release say $1.0bn.
- **Battery Breakthrough Initiative.** The ARENA page says $500m at announcement; BP2 says $523.2m. Not flagged as a conflict because the
  difference is unexplained, not contradictory. Current funding is $142m.
- **Rewiring the Nation.** BP2 Oct 2022 says $20.0bn. Investment Mandate s 15 says CEFC up to $19bn. The remainder may sit in the RTN
  Special Account; this is not confirmed.

## Open questions for a human reviewer

1. **(Priority 1) Legal vehicle for ARENA budget-measure programs.** For Solar Sunshot, BBI, Headstart, FMIA Innovation Fund and the PRF
   Industrial Transformation Stream, do the funds reach ARENA through ARENA Act s 64(2) prescribed amounts (Regulations 2025 s 7) or through
   other appropriations? The program_authority and program_budget_account rows for these programs are ai_extracted until this is checked.
2. **(Priority 1) Cheaper Home Batteries, MYEFO 2026-27.** MYEFO 2026-27 (11 Dec 2026) announces new settings (saving $2.6bn over four
   years; revised cost $4.2bn over five years). Check whether amending regulations have been made after compilation C91 (1 Oct 2026). Also
   read the 2025 PEFO measure for the original cost.
3. **(Priority 1) Snowy 2.0.** Which appropriation (Appropriation Act No. 2 or other) carries the equity injections? How much of the 2019
   ($1.38bn) and 2024 ($2.6bn) equity has been paid? Fetch the ANAO audits. Only the loan has a confirmed authority: FF(SP) Sch 1AB Pt 1 item 6.
4. **(Priority 2) Regional Hydrogen Hubs.** Confirm the FF(SP) Schedule 1AB item (item 453, Hydrogen Export Hub Program, is a candidate), the
   total program size and the hub locations. Also confirm the recipient state of the $70m grant to the "Department of Jobs, Tourism, Science
   and Innovation" (WA agency name).
5. **(Priority 2) Community Solar Banks.** Find the legal basis and delivery arrangement. BP2 shows the payments under Treasury, which
   suggests payments to the states. Find any later changes.
6. **(Priority 2) PBS program numbers.** Record the PBS program numbers (AU-ARENA-x.x, AU-CEFC-x.x, AU-DCCEEW-x.x) for ARENA, CEFC and DCCEEW
   (DCCEEW site unreachable), and add program_budget_account rows.
7. **(Priority 2) Authorizer rows.** Which Senate committees examined the PTC Bill 2024 and the GO Bill 2024? Add authorizer rows when
   aph.gov.au can be reached (coordinate with the leg_major and parliament batches).
8. **(Priority 2) Powering the Regions administration.** Confirm which entity administers the Critical Inputs to Clean Energy Industries
   stream (DCCEEW or DISR). Several ledger coal rows attributed to AUS-POWERING-THE-REGIONS are not PRF awards: GA108084 (Supporting Reliable
   Energy Infrastructure) and GA254144-V1 (UQ research). The ledger attribution should be corrected.
9. **(Priority 3) Ledger stage for Clutch Industries.** The ledger tags ARENA-46584 (PowerPack manufacturing) as Batteries|Deployment. This
   batch maps it to Assembly. Review it, and review the ledger's treatment of thermal storage as Batteries|Deployment.
10. **(Priority 3) Pumped hydro under Batteries|Deployment.** Snowy 2.0 is filed under Batteries|Deployment, following the sectors.csv note
    on stationary storage. Confirm whether pumped hydro should instead have no technology cell.
11. **(Priority 3) Large Scale Battery Storage round.** Awards total $117.7m against an announced "up to $100 million". Find the explanation.
12. **(Priority 3) AUS-STATE-H2.** Needs a state batch, or primary sources for WA and NT. The SA Act text (objects and licence classes) was not read.
13. **(Priority 3) Task brief wording.** The brief refers to "FF(SP) Regulations 2018". The instrument in force is the Financial Framework
    (Supplementary Powers) Regulations 1997 (F1997B02816), whose Schedule 1AB has the items cited here. Check whether other batches cite a
    non-existent 2018 instrument.

## IPS mapping review summary

- **Confirmed:** most mapped cells.
- **Unsupported:** four cells.
  - Electric Grid|Refining for AUS-ARENA-RDD and AUS-FMIA-INNOVATION-FUND. Green metals are recorded at sector level (advanced_manufacturing).
  - Green Hydrogen|Assembly for AUS-HYDROGEN-PTI and AUS-HYDROGEN-HEADSTART. The sources give no electrolyser-manufacturing targeting.
  - Coal|Recovery for AUS-POWERING-THE-REGIONS.
- **Reclassified to potential_applicability:** two FMIA Innovation Fund cells.
- **Out of scope here:** IPS AUS-HOME-BATTERIES also covers SA and Victorian state battery schemes. This Commonwealth record does not.

## Verification

Adversarial verification on 2026-12-21. Primary sources were downloaded again and checked against the staged values:
- FRL titles, versions and documents API (Word text) for:
  - the PTC Act 2025 as made;
  - the GO Act 2024 as made;
  - the ARENA Act (compilation C7) and ARENA Regulations 2025;
  - the CEFC Act (C3) and CEFC Investment Mandate 2023;
  - the FF(SP) Regulations 1997 (C280);
  - the REE Regulations 2001 (C91);
  - the IR&D Cheaper Home Batteries instrument;
  - the IR&D Community Batteries instrument and its 2026 amendment;
  - the ARENA GFS 2026.
- BP2 for 2019-20, 2021-22, October 2022-23, 2023-24, 2024-25 and 2026-27; MYEFO 2026-27; and the BP4 2026-27 special appropriations and special accounts tables (PDFs, text extracted with pdftotext, tables re-read in raw mode).
- ARENA pages: Solar Sunshot, BBI, FMIA Innovation Fund, Headstart R1 and R2, and LSBS. ARENA releases of 14 May 2024, 20 Feb 2025, 20 Mar 2025, 21 May 2025, 4 Jul 2025, 6 Aug 2025 and 13 May 2026. CEFC Where we invest and RTN Fund pages.
- SA legislation title page (WebFetch).

### Confirmed (about 45 material claims)

**Legislation**
- PTC Act: title, No. 9, 2025, assent 14 Feb 2025. Hydrogen offset is ITAA 1997 Division 421. Rate $2/kg; 0.6 kg CO2-e threshold; production window 1 July 2027 to 30 June 2040; offset period of 10 years or less. Sch 1 Pt 1 commences on the later quarter-day after the GO Act, which gives 1 Jan 2026.
- GO Act: No. 121, 2024, assent 10 Dec 2024. Commences by Proclamation on 3 Nov 2025 (F2025N00832). Regulator = Clean Energy Regulator. Rules, Methodology Determination and Measurement Standard ids confirmed.
- ARENA Act: No. 151, 2011; assent 4 Dec 2011; in force 1 July 2012. s 64 table: 2025-26 $666.186m, 2026-27 $600.443m. s 64(3) cap of $3.98bn; carry-over under s 64(4); appropriation in s 66; application of money in s 67. Amended by No. 38, 2022 and No. 120, 2024 (Sch 2 from 11 Dec 2024).
- ARENA Regulations 2025: s 7(2) item 1 adds $100m to item 3. Commenced 8 Mar 2025.
- CEFC Act: ss 45-47, 46(1)(a)-(e) and (ea), and s 62. No. 29, 2023, Sch 8 from 24 June 2023.
- Investment Mandate 2023:
  - up to $19bn for RTN;
  - $300m concessionality cap;
  - 5% guarantee cap;
  - CEIF $200m, AHF $300m, PATF $500m, HEUF $1bn.
- FF(SP) Regulations: Sch 1AB Pt 1 item 6 (Snowy 2.0 loan); Pt 4 item 453 (Hydrogen Export Hub Program); items 627-629 (PRF streams).
- REE Regulations: tiered method, factor table (6.8 / 5.7 / 5.2 / 4.6 ...), and the 5-100 kWh limit. F2025L00765 commenced 28 June 2025; F2026L00093 Sch 1 commenced 1 May 2026.
- IR&D Cheaper Home Batteries instrument: STC purchase funding model in s 5(2).

**Budget papers**
- BP2 2024-25:
  - ARENA $1.5bn;
  - FMIA Innovation Fund $1.7bn;
  - HPTI $6.7bn;
  - Headstart $1.3bn;
  - Solar Sunshot $835.6m;
  - BBI $523.2m;
  - GO $11.4m;
  - ATO 2027-28 line $500.0m;
  - Snowy $4.5bn loan and $2.6bn equity (p. 101).
- BP2 2023-24: Headstart $2.0bn; PRF $1.3bn, STS $450.3m, Critical Inputs $400m.
- BP2 Oct 2022-23:
  - Community Batteries $224.3m;
  - PRF $1.9bn;
  - RTN $20.0bn;
  - Solar Banks $102.2m, with the payments under Treasury;
  - Townsville hub $71.9m.
- BP2 2021-22: co-investment facility of $1.2bn.
- BP2 2019-20: up to $1.38bn Snowy equity.
- BP2 2026-27 p. 47 savings: $1.3bn, Round 2 cut to $1.0bn, $164.4m, $93.8m, $78.6m. BP2 2026-27 p. 46: $14.6m for inspections.
- MYEFO 2026-27:
  - more than 630,000 batteries;
  - Cheaper Home Batteries +$2.1bn parameter variation, -$2.6bn saving, $4.2bn revised cost;
  - BBI -$7.1m;
  - $434.0m lower CEFC outflows;
  - Table 3.8 rows for SHL loan, SHL investment and CEFC;
  - Snowy $7.0bn ($4.0bn loan, $3.0bn equity) after the 22 Oct 2026 SHL announcement.
- BP4: ARENA special appropriation $212.177m; CEFC Special Account and RTN Special Account rows.

**ARENA and CEFC web pages**
- Solar Sunshot: up to $850m; round sizes and dates.
- BBI: reduced to $142m; not accepting new applications.
- FMIA Innovation Fund: $1.5bn, with priority allocations of $750m, $200m and $250m.
- Headstart: R2 page still says $2bn; release of 13 May 2026 says $1bn and lists the shortlist. Murchison $814m; Orica $432m.
- LSBS: six projects totalling $117.7m.
- CEFC: $27.1bn and 440+ transactions; $11.3b in grid commitments; HumeLink $1.92bn.

### Corrected

- **Fiscal measure for Budget and MYEFO savings decisions.** Five funding rows were recorded as `rescinded`, but these are Government decisions, not rescissions enacted by law. They are now `forward_estimate` with a negative amount_aud:
  - BBI -$7.1m;
  - H2 Hubs -$78.6m;
  - PRF -$164.4m and -$93.8m;
  - Cheaper Home Batteries -$2.6bn.
- **AUS-ARENA-STORAGE.** The funding row with `fiscal_measure: authorized` and a blank amount was removed. The "up to $100m" round is an ARENA allocation, not an authorization. The figure now sits in status_note.
- **ARENA GFS 2026 dates.** The GFS was approved and in force on 5 Sep 2026: the instrument is dated 5 Sep and commences on making. The staged date of 6 Sep, inferred, was wrong. Corrected in the AUS-ARENA-RDD history and in 5 sector-node rows and 12 role rows.
- **Community Batteries instrument dates.** The instrument commenced 9 Feb 2023 (registered 8 Feb), not 18 Jan 2023. The 2026 amendment commenced 17 Sep 2026, not 7 Sep. Corrected in the program effective_date, the provenance effective_date and the program_authority row.
- **HPTI grid-matching instrument.** F2026L01000 was registered 30 July 2026 and commenced 31 July, not 29 July. History corrected.
- **Cheaper Home Batteries IR&D instrument.** It commenced 1 July 2025 (registered 30 June). The history entry was dated 30 June and labelled "made"; corrected.
- **PTC Act disclosure provision.** The disclosure to ARENA for Hydrogen Headstart is in Sch 1 **Part 1** item 6 (TAA s 355-65(7)), not Part 3. Corrected in the Headstart provenance and the program_authority row.
- **Cheaper Home Batteries status_note.** MYEFO describes the $3.2bn saving two ways: Part 1 says "over five years from 2027-28", and the Part 2 summary says "six years to 2031-32". Both are now recorded, together with the $7.6bn total program value.
- **AUS-HYDROGEN-PTI 2024-01-01 snapshot note.** It implied the measure was known at that date. Reworded: the measure was announced May 2024 and enacted Feb 2025.
- **AUS-GUARANTEE-OF-ORIGIN 2024-01-01 snapshot note** reworded. The limitation saying assent came from the making date is replaced, because assent was confirmed in the Act text.
- **ips_mapping_review.csv.** All 37 rows had no geography. Filled: Australia (Commonwealth), or Australia (state and territory) for AUS-STATE-H2.

### Downgraded to ai_extracted

Seven ARENA allocator rows in institution_program_role cited GFS Sch 1 s 2 for "Board/CEO decisions; Headstart Round 2 by Minister on ARENA recommendation". The GFS does not say who makes funding decisions.
- Five of these rows are downgraded: AUS-ARENA-RDD, AUS-ARENA-STORAGE, AUS-SOLAR-SUNSHOT, AUS-BATTERY-BREAKTHROUGH and AUS-FMIA-INNOVATION-FUND.
- The ARENA allocator row for AUS-POWERING-THE-REGIONS is unchanged. Its GFS s 2.2 support is valid.
- The Headstart allocator row is re-sourced to the ARENA release of 13 May 2026, which states that a recommendation goes to the Minister for approval. It is now source_checked.

Also downgraded: the CER administrator row for AUS-HOME-BATTERIES. BP2 does not name the body that inspects batteries.

### Deleted

- The AUS-ARENA-STORAGE funding row described above (no amount; wrong fiscal measure).
- No invented records were found.

### Checks that passed

- Every enumerated field matches vocab.yml.
- Every institution, authority and instrument id is on the master lists, and every tech, stage and sector_id is valid.
- Crosswalk headers match the US files, with amount_aud in place of amount_usd.
- Snapshot dates are exact.
- Every source_id is in sources.csv, and no source is unused.
- Account ids resolve.
- Committee ids (aus48_sen_ec_leg, aus48_sen_fpa_leg) exist in the parliament batch.
- Legislation id au-treasury-laws-amendment-2022-measures-no-4-act-2023 exists in leg_major.

### Residual concerns for the reviewer

- **(Priority 2) BBI awards.** The IPS note says first awards were made in April 2026. The ARENA page says BBI is "no longer accepting new applications". Contracted awards are therefore unaffected. Status closed_to_new_awards stands.
- **(Priority 2) ATO 2027-28 line ($500.0m, BP2 2024-25).** It is attributed to the HPTI but may include the Critical Minerals PTI. The note says so.
- **(Priority 2) Headstart Round 1 amounts ($814m, $432m).** They are recorded as `obligated`. ARENA calls them commitments, but they are conditional: development conditions must be met and payments follow production. No funding agreements were seen.
- **(Priority 3) CEFC s 46 credits.** They are recorded as `authorized`. The vocab definition of `appropriated` covers amounts credited to a special account, so a reviewer may prefer `appropriated`.
- **(Priority 3) Not re-checked by the verifier:**
  - RTN Special Account determination ss 2 and 5-8;
  - GO Charges Regulations F2025L01267 (API error);
  - ARENA 2025-08-06 release on 5B;
  - Solquartz and Energus amounts (only the $11m total and Stellar's $4.7m were seen);
  - NEIS ledger rows (ai_extracted throughout).
- **Verification statuses after the edits:** 145 source_checked, 128 ai_extracted (records plus crosswalk rows).
