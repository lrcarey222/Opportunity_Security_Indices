# Batch accounts_budget: notes (2026-12-20)

## What was done

- Read the 2026-27 Budget papers (Budget night 12 May 2026). The 2026-27 Budget is published, so its PBS were used. Their "2025-26
  estimated actual" column gives the 2025-26 figures. Documents read:
  - Budget Paper No. 4 (budget.gov.au, DOCX): agency resourcing tables, special appropriations table, special accounts table.
  - PBS 2026-27 for Industry, Science and Resources (DISR, NRFC, Geoscience Australia chapters).
  - PBS 2026-27 for Climate Change, Energy, the Environment and Water (DCCEEW, ARENA, CEFC, CER chapters).
  - PBS 2026-27 for Treasury (Treasury and ATO chapters).
  - PBS 2026-27 for DFAT.
  - Defence PBS 2026-27 (program titles and performance measures only).
  - 2025-26 Infrastructure department PBS chapter.
  - BP3 2026-27, environment and energy National Partnership payments.
  - MYEFO 2026-27 Appendix A.
  - 2026-27 Tax Expenditures and Insights Statement (TEIS), published 15 December 2026.
- Department sites (industry, dcceew, dfat, defence, infrastructure, finance, dewr, efa, nrf) returned 403 or timed out to curl and
  WebFetch. Their PBS files were downloaded from Internet Archive captures of the official URLs. The capture timestamps are in
  sources.csv. Each capture is the file the agency published. Records citing a capture are marked `source_checked`, and the source note
  says the file came from the archive.
- The DCCEEW and DFAT component tables were checked against rendered page images, because PDF text extraction misaligned the columns.
- Files written:
  - `appropriations_accounts.yml`: 31 accounts. There are 15 PBS programs, 7 special appropriations and 6 special accounts.
    There are also 2 Defence programs and the EFA National Interest Account (AU-EFA-NIA). The NIA is not a PBS program or special
    account. It is included because MYEFO and DFAT report it as a funding channel.
  - `program_budget_account.csv`: 76 rows.
  - `program_appropriations.csv`: 81 rows.
  - `sources.csv`: 10 sources.
- Fiscal measures used:
  - `budget_estimate` for PBS "estimated actual" and "Budget" columns. These are accrual expense estimates, not appropriations.
  - `appropriated` only for two 2026-27 entity payments, NRFC $17.773m and CEFC $5.001m. BP4 shows these as the Appropriation Bill
    (No. 1) amounts, and they match leg_major provisions au-appropriation-act-no-1-2026-27:sch1-nrfc and :sch1-cefc.
  - `forward_estimate` for out-years.
  - `score_estimate` for measure costings.
  - `tax_expenditure_revenue_loss` for TEIS items.
- No sums were made across measures, years or components. Where a figure is "nfp" or "..", the amount is left blank and the note
  says why. A "-" in a table is recorded as 0 and the note says so.

## Conventions and choices a reviewer should know

- **Account ids follow the 2026-27 DCCEEW numbering.** In that numbering, 1.1 is "Support reliable, secure and affordable energy" and
  1.2 is "Reduce Australia's greenhouse gas emissions". The 2026-27 PBS swapped the earlier numbers. The 2026-27 Treasury PBS
  linked-programs text still uses the old numbers. Both DCCEEW accounts are marked `conflict_flagged`.
- **Entity-level ARENA amounts are recorded against AUS-ARENA-RDD as a placeholder** for ARENA funding as a whole. These are the ARENA
  Act special appropriation and the payment to ARENA. The rows are `ai_extracted` and the limitation says so. Other ARENA programs are
  linked by account only, with no amounts, to avoid duplicating one figure.
- **TEIS rows have a blank `account_id`.** Tax expenditures have no budget account. The US crosswalk has no tax-expenditure rows to
  copy. The TEIS 2026-27 item code and the 2025-26 TEIS code are in each note.
- **Some `legislation_id` values are blank:**
  - RDTI rows, because ITAA 1997 Div 355 has no legislation record.
  - Special accounts whose establishing instrument was not identified.
  - The MYEFO measure.
- Senate legislation committee assignments use the parliament batch's 48th-Parliament estimates allocation (committee_institution.csv).

## Financial-position figures for the institution batches (never add across measures)

| Institution | Measure | Value | Source |
| --- | --- | --- | --- |
| au_cefc | available_funding | CEFC Special Account cumulative funds $25.059 billion at 1 July 2025. The CEFC draws on it but does not hold it. | DCCEEW PBS, CEFC Table 1.1 note (b) |
| au_cefc | available_funding | CEFC Special Account closing balance $25,399,000k (30 June 2026, estimated) and $21,614,000k (30 June 2027, Budget estimate) | BP4 special accounts table |
| au_cefc | statutory_ceiling (ministerial direction, not statute) | Investment Mandate Direction 2023: up to $19.0bn Rewiring the Nation Fund, $200m Clean Energy Innovation Fund, $300m Advancing Hydrogen Fund, $500m Powering Australia Technology Fund, up to $1.0bn Household Energy Upgrades Fund | DCCEEW PBS, CEFC Section 1.1 |
| au_cefc | annual_appropriation | Payment from DCCEEW $20,020k (2025-26 estimated actual), $5,001k (2026-27) | DCCEEW PBS, CEFC Table 1.1 |
| au_arena | available_funding | Opening cash reserves $923,819k (1 July 2025), $541,104k (1 July 2026) | DCCEEW PBS, ARENA Table 1.1 |
| au_arena | annual_appropriation | $67,092k (2025-26), $18,462k (2026-27). ARENA Act special appropriation nil (2025-26), $212,177k (2026-27); forward estimates $644,806k, $800,672k, $890,134k | DCCEEW PBS, ARENA Tables 1.1 and 2.1.1 |
| au_arena | staffing | Average staffing level 74 (2025-26), 164 (2026-27), after ARENA Act amendments allowing it to employ staff | DCCEEW PBS, ARENA Table 1.1 note (c) |
| au_nrfc | available_funding | Opening cash reserves $1,415,937k (1 July 2025), $885,659k (1 July 2026) | DISR PBS, NRFC Table 1.1 |
| au_nrfc | available_funding | NRFC Special Account (held by DISR): opening $3,478,000k (1 July 2025), closing $1,978,000k (30 June 2026), closing $440,000k (30 June 2027) | BP4 special accounts table |
| au_nrfc | annual_appropriation | $14,200k (2025-26), $17,773k (2026-27) | DISR PBS, NRFC Table 1.1 |
| au_nrfc | staffing | Average staffing level 119 (2025-26), 134 (2026-27) | DISR PBS, NRFC Table 1.1 |
| au_efa (NIA) | historical_deployment / other | DFAT administered "EFA NIA expenses" $1,205,452k (2025-26 estimated actual), $100,307k (2026-27). This is an accrual expense line, not exposure. | DFAT PBS, schedule of administered expenses |
| au_efa (NIA) | budget_request (measure) | MYEFO 2026-27: -$239.5m in 2026-27 from pausing further Fuel and Fertiliser Security Facility transactions | MYEFO 2026-27 App A |
| au_naif | annual_appropriation (special) | NAIF Act special appropriation $610,380k (2025-26), $362,041k (2026-27) | BP4 special appropriations table |

The EFA NIA exposure and the NIA statutory ceiling were not found in the documents read. See open question 4.

## Not fetched or not read

- PBS from 2025-26 (March 2025) and the 2025-26 PAES/PSAES for DISR, DCCEEW, Treasury and DFAT. The 2026-27 PBS estimated actuals
  were used instead.
- Finance PBS: no archive capture of the 2026-27 or 2025-26 file was found. So there are no accounts for Snowy Hydro equity
  (AUS-SNOWY-2-EQUITY, AUS-KURRI-KURRI) or the Finance-held investment funds.
- Infrastructure 2026-27 department chapter (not archived), DEWR PBS (not tried after the site timed out), and Home Affairs PBS.
  As a result there are no accounts for:
  - AUS-CLEAN-ENERGY-WORKFORCE
  - AUS-TARIFF-CONCESSIONS
  - AUS-SOCI-REGIME
  - AUS-EMDG (Austrade PBS not read)
- Defence program cost summaries, which are images in the DOCX. No Defence amounts are recorded.
- The Appropriation Acts as made, which leg_major read. BP4 was used and cross-checked against leg_major provisions.
- aph.gov.au (Senate estimates allocation) was not tried. The committee ids come from the parliament batch.

## Open questions for a human reviewer

1. (Priority 1) **AUS-CRITICAL-MINERALS-RESERVE funding channel.** The DISR PBS says DISR implements the Reserve ($1bn Critical
   Minerals Facility, $150m stockpiling). The Budget papers read do not show the Reserve's appropriation or account. Confirm whether it
   is funded through the EFA National Interest Account, a special account or a special appropriation under the 2026 Reserve
   legislation (master authority au_crit_min_reserve_authority).
2. (Priority 1) **DCCEEW program numbering conflict** (1.1 and 1.2 swapped in 2026-27; the Treasury PBS still uses the old numbers).
   Confirm the Atlas should key accounts to the 2026-27 numbering. 2025-26 Appropriation Act outcome items use the old numbering.
3. (Priority 1) **Capacity Investment Scheme and Fuel Security Act amounts** are nfp everywhere. MYEFO 2026-27 returns uncommitted CIS
   funding (nfp). No amount can be recorded. Check whether CIS contract payments are reported elsewhere, for example in annual reports.
4. (Priority 2) **EFA National Interest Account.**
   - Confirm that the Critical Minerals Facility, the Fuel and Fertiliser Security Facility, AIFFP loans and the SEA-IFF are NIA
     transactions. Several links are `ai_extracted`.
   - Add NIA exposure from the EFA annual report for the institution batch.
5. (Priority 2) **ASCA and Defence Industry Development Grants.** The Defence PBS does not say which program carries them. Measure 7.1
   appears under Programs 2.3, 2.9 and 2.13. Mapping to 2.13 is provisional.
6. (Priority 2) **TEIS rows with a blank account_id.** Decide whether the merge schema should allow this or use a pseudo-account
   (for example AU-TEIS-<code>).
7. (Priority 2) **Legislation ids referenced but not in leg_major:**
   - au-australian-renewable-energy-agency-act-2011
   - au-clean-energy-finance-corporation-act-2012
   - au-federal-financial-relations-act-2009
   - au-fuel-security-act-2021
   - au-northern-australia-infrastructure-facility-act-2016
   - au-renewable-energy-electricity-act-2000

   Create them, or blank the field.
8. (Priority 2) **Special-account establishing instruments** were not identified for the Rewiring the Nation Special Account 2023,
   Offshore Infrastructure Registrar Special Account and Renewable Energy Special Account (PGPA Act s 78 determinations, F-numbers
   unknown). The appropriating sections of the CEFC, ARENA and NRFC Acts were not re-read.
9. (Priority 3) **Cheaper Home Batteries (AUS-HOME-BATTERIES).** MYEFO 2026-27 changes policy settings: savings of $2.6bn over four
   years from 2026-27 (plus $629.0m in 2030-31 to 2031-32), with revised support expected to cost $4.2bn over five years from
   2026-27. This is a multi-year aggregate, so it is not entered as a row. The 2026-27 PBS figure ($1,468,614k) predates the change.
10. (Priority 3) **NAIF portfolio placement.** BP4 2026-27 lists the NAIF Act special appropriation under the Infrastructure department.
    The 2025-26 Infrastructure PBS chapter read does not include NAIF. Check when NAIF moved portfolios.
11. (Priority 3) **Modern Manufacturing Initiative.** The whole component ($21,705k, 2025-26) is linked to
    AUS-CRITICAL-MINERALS-GRANTS. The minerals share is not stated.

## Verification

Adversarial verification on 2026-12-20/21. I re-fetched these sources and compared them with the staged values: BP4 2026-27 (agency resourcing, special appropriations and special accounts tables, from budget.gov.au); the Treasury PBS 2026-27 DOCX; the DISR PBS 2026-27 DOCX, the DCCEEW PBS 2026-27 PDF, the DFAT PBS 2026-27 PDF and the Defence PBS 2026-27 DOCX (all from the same Internet Archive captures the researcher used); BP3 2026-27 Table 2.9.1; MYEFO 2026-27 Appendix A; TEIS 2026-27. From the Federal Register of Legislation I fetched the compiled EFIC Act 1991, CEFC Act 2012, ARENA Act 2011, Fuel Security Act 2021 and NAIF Act 2016 (only the tables of contents rendered), plus the title pages of the EFIC Amendment (Strategic Reserve) Act 2026 and Appropriation Act (No. 1) 2026-2027.

Amounts confirmed against the source tables (about 60 values, including all of the most material): every BP4 special-account line (NRFC, OIR, CEFC, RTN, Renewable Energy); every BP4 special-appropriation line (ARENA Act, Fuel Security Act nfp, OEI Act, REE Act, NAIF Act, TAA 1953); NRFC $14,200k / $17,773k and CEFC $20,020k / $5,001k; the DCCEEW Programs 1.1 and 1.2 totals and every component amount used (Cheaper Home Batteries, Regional Hydrogen Hubs, Portland, Community Batteries, Headstart engagement fund, Powering the Regions, DRIVEN, EV charging, the ARENA payment series); the DISR Program 1.1 and 1.3 totals and components (Industry Growth Program, RDTI, Green Metals Standards, MMI, the three critical-minerals components, OIR special-account expenses); the gas reservation measure ($4,947k, Program 1.3); the GA departmental amounts; the ATO Programs 1.10, 1.20 and 1.21 series; the Treasury Program 1.4 FFR Act and Federation Reform Fund amounts; the FIRB 30-day measure (41% against a 50% target); TEIS items D33, B83, B84, B40 and B41, including their 2025-26 codes; BP3 Community Solar Banks, Marinus, Tarraleah, Boyne and CIS (nfp); MYEFO -$239.5m on the Fuel and Fertiliser Security Facility; DFAT NIA-other $243,603k / $1,126,067k, the NIA expenses schedule $1,205,452k / $100,307k, the $550.0m AIFFP statement and PGPA s 77; the Defence Program 2.1 / 2.3 / 2.9 / 2.13 titles and measures 7.1 and 8.1. No staged amount was found to be wrong.

DCCEEW numbering conflict confirmed. The DCCEEW and DISR PBS use 1.1 = energy and 1.2 = emissions. The Treasury PBS linked-programs text uses the old order, and also says the AER separated from the ACCC on 1 July 2026 and moved to the CCEEW portfolio (relevant to the parliament batch's AER estimates allocation, which this batch does not own).

Corrections made:
- TAA 1953 special appropriation: the ATO PBS and BP4 label it "section 16 (Non-refund items)". The staged "s 16 (refund)" label was wrong, so I changed it in AU-ATO-1.10, AU-ATO-1.20, AU-ATO-1.21 and the AU-SPAPP-TAA-1953 title and note.
- AU-ATO-1.20 / 1.21: the notes said the offsets were "announced as commencing". I added that both are enacted (ITAA 1997 Divs 421 and 419, inserted by the FMIA (Production Tax Credits and Other Measures) Act 2025, No. 9, 2025) and that TEIS gives commencement 1 July 2027 and expiry 30 June 2040. The Act number comes from leg_major and was not re-fetched.
- AU-EFA-NIA: I replaced the bare "EFIC Act Part 5" with Part 5 (national interest transactions) plus Part 8 ss 64-66AA. Section 66AA (SR arrangements in the national interest) was added by the Strategic Reserve Act 2026 (No. 21, 2026). I added the statute source.
- Appropriating sections added from Register headings: ARENA Act s 66, Fuel Security Act s 58 (in Part 3, fuel security services payment), NAIF Act s 41, CEFC Act Part 5 Div 1 ss 45-51. I added 5 statute sources (au_legis_*).
- 2026-27 rows with fiscal_measure "appropriated" (NRFC, CEFC): Appropriation Act (No. 1) 2026-2027 is confirmed as No. 54, 2026. I added a limitation that the Schedule amount comes from BP4.

Unsupported links deleted:
- program_budget_account AUS-REFINERY-PRODUCTION-PAYMENT -> AU-DCCEEW-1.1, and program_appropriations rows 2025-26 ($32.0m) and 2026-27 (0) for "Funding for Refinery Upgrades". The IPS record is the fuel security services payment and the MSO. Refinery upgrade grants are a different instrument.
- program_budget_account AUS-H2-HUBS -> AU-TREASURY-1.4, and the program_appropriations row for the Hydrogen Energy Supply Chain Project ($3.8m, 2025-26). Neither HESC nor the skills training centre is a Regional Hydrogen Hubs grant.
- program_appropriations rows for the Victorian Renewable Energy Zone Development Plan ($96.6m 2025-26, $4.4m 2026-27). The IPS record AUS-STATE-ENERGY-AGREEMENTS covers the NSW, SA and Tasmania agreements only. I removed VREZ from the matching program_budget_account note.

Upgraded: AUS-REFINERY-PRODUCTION-PAYMENT -> AU-SPAPP-FUEL-SECURITY-ACT (link and nfp row) to source_checked, on the basis of BP4 nfp and the position of s 58 in Part 3.

Added (ai_extracted): AUS-CRITICAL-MINERALS-RESERVE -> AU-EFA-NIA (credit_program), from s 66AA. This partly answers open question P1. The Reserve appears to run through EFIC national interest arrangements, but no Budget table read shows the $1bn / $150m.

Counts after verification: 31 accounts (all source_checked); program_budget_account 75 rows (46 source_checked); program_appropriations 76 rows (68 source_checked); 15 sources. YAML and CSVs re-parsed, and every enumerated value and id was checked against the AU vocab, the master lists and the committee ids in the parliament batch.

Still open for a human reviewer:
- P1: How the Strategic Reserve is funded (see above). Check the EFIC (Strategic Reserve) Act explanatory memorandum and the EFA annual report.
- P2: Five legislation ids are still missing from the legislation batches: au-australian-renewable-energy-agency-act-2011, au-clean-energy-finance-corporation-act-2012, au-federal-financial-relations-act-2009, au-northern-australia-infrastructure-facility-act-2016, au-renewable-energy-electricity-act-2000. au-fuel-security-act-2021 now exists in a leg batch.
- P2: The ai_extracted links that remain (ARENA programs to the ARENA accounts, MMI to critical-minerals grants, AIFFP / SEA-IFF / Critical Minerals Finance to the NIA, ASCA and DIDG to Defence 2.13, Marinus / Tarraleah to the state agreements) are judgements about attribution, not facts in the sources.
- P3: 2025-26 "estimated actual" amounts are stored as budget_estimate because the vocab has no estimated-actual value.
- P3: The NRFC Act sections and the instruments establishing the RTN, OIR and Renewable Energy special accounts were still not read; the NRFC Act Register page did not load.
