# Batch h_accounts: budget-account harmonisation (2026-12-20)

Files edited in place: `appropriations_accounts.yml`, `crosswalks/program_budget_account.csv`,
`crosswalks/program_appropriations.csv`. New source: `_staging/h_accounts/sources.csv` (`au_myefo_2021_22`).
Pre-edit copies: `<session scratchpad>/bak_h/`.
Script: `<session scratchpad>/h_accounts_apply.py`.
YAML round-trips byte-identically through `yaml.safe_dump(width=120, sort_keys=False)`; the two `#` header lines are kept.
CSVs keep CRLF line endings. All three files parse (`python -I`); every account id, source id and program id referenced
by the two crosswalks resolves (with `au_myefo_2021_22` from this batch's sources.csv).

Sources read this session: Explanatory Statements F2021L00244 (Portland) and F2021L01456 (SCRI), downloaded from the
Register; Appropriation Act (No. 1) 2026-2027 as made (C2026A00054, PDF); MYEFO 2021-22 full PDF and BP2 2024-25 PDF
(archive.budget.gov.au); and the text of the DISR, DCCEEW and BP4 2026-27 files that the accounts batch had downloaded
earlier in this session (official files from Internet Archive captures and budget.gov.au). Blocked or unavailable:
industry.gov.au (2020-21 and 2021-22 DISER PBS), web.archive.org (HTTP 429, then "temporarily offline"), finance.gov.au,
austrade.gov.au, homeaffairs.gov.au and aph.gov.au (403), structure.gov.au (DNS failure).

## (1) AU-DISR-1.2 and AU-DISR-3.1 (referenced, never defined)

Both came from prog_minerals_industry, which took the PBS program number printed in each Explanatory Statement.

- **AUS-SUPPLY-CHAIN-RESILIENCE, AU-DISR-1.2 -> AU-DISR-1.1** (program_budget_account; stays `ai_extracted`). The SCRI ES
  (re-read) says funding comes from "Program Portfolio Budget Statements (PBS) program, Outcome 1, as set out in the
  Portfolio Budget Statements 2020-21 ... at page 36". It gives no program number. In the 2026-27 DISR PBS, Program 1.1 is
  "Growing innovative and competitive businesses, industries and regions" and carries the Modern Manufacturing Initiative.
  Program 1.2 is now "Investing in science and technology", so defining AU-DISR-1.2 for SCRI would be wrong. The 2020-21
  numbering itself could not be read.
- **AUS-ALUMINIUM-SUPPORT, AU-DISR-3.1 -> AU-DCCEEW-1.1** (program_budget_account; `source_checked` -> `ai_extracted`). The
  Portland ES (re-read) says: "Funding authorised by this Legislative Instrument comes from Program 3.1, Outcome 3. Details
  will be set out in the Portfolio Budget Statements 2021-22, Budget Related Paper No. 1.9, Industry, Science, Energy and
  Resources Portfolio." That is a 2021-22 department and numbering, not current DISR. In 2026-27 the "Portland Aluminium
  Smelter Program" is a component of DCCEEW Program 1.1 (already linked by another row). The ES quotation is checked; the
  move to the current account is an inference. The title of 2021-22 Program 3.1 is not recorded, because the PBS could
  not be read. A Senate Estimates index found in search calls it "Supporting reliable, secure and affordable energy", but
  that was not fetched (aph.gov.au 403).
- No historical accounts were created. Both ids now have zero references.

## (2) Duplicate special-appropriation ids

- **AU-SPAPP-NAIF merged into AU-SPAPP-NAIF-ACT.** The record AU-SPAPP-NAIF was removed. Its content (the s 41 A$7bn
  ceiling, the FRL administering-department source, the s 41 location) moved into the note and sources of
  AU-SPAPP-NAIF-ACT. Its invalid `credit_account_type: direct_loan` was dropped (the kept record has `program`).
  Re-pointed: program_budget_account (AUS-NAIF-LOANS, `funds`, NAIF Act s 41) and program_appropriations (AUS-NAIF-LOANS,
  A$7bn `appropriated`). The contradictory limitations text on that row ("recorded as authorized ... verifier changed from
  appropriated") was rewritten to match the current measure.
- **AU-SPAPP-FUEL-SECURITY-ACT-S58 -> AU-SPAPP-FUEL-SECURITY-ACT.** The alias was never defined. Re-pointed in
  program_budget_account (AUS-REFINERY-PRODUCTION-PAYMENT) and program_appropriations ($2,047m s 58 ceiling). The note on
  the kept account now records the alias and the s 58 ceiling as read by prog_transport_fuel, with `au_fuel_security_act_2021`
  added as a source.
- **ARENA special appropriation.** At merge time only one record, `AU-SPAPP-ARENA-ACT`, exists; the round-1 merge had
  already deduplicated it. No change to the account. Duplicate *rows* of the same ARENA money were removed (see (5)).
  program_budget_account still has paired ARENA rows (rows sourced to the DCCEEW PBS and rows sourced to BP4 special
  appropriations) for the same program/account pairs. They were kept because they carry different sources and notes.

## (3) program_budget_account rows added and accounts created

New accounts (all `source_checked`):

| account_id | basis |
|---|---|
| AU-AUSTRADE-1.1 | Appropriation Act (No. 1) 2026-2027 Sch 1 (Austrade Outcome 1: departmental $278,404k, administered $118,950k; 2025-26 italic $278,159k / $121,400k); BP4; program title from the DISR PBS linked programs |
| AU-DCCEEW-2.1 | DCCEEW PBS 2026-27 Program 2.1 administered expenses and 2025-26 EPBC performance measures (which move to the National EPA from 2026-27) |
| AU-NEPA-1.1 | Appropriation Act (No. 1) 2026-2027 Sch 1 (National EPA Outcome 1 departmental $206,416k, 2026-27); DCCEEW PBS National EPA chapter; `institution_id` null because there is no National EPA institution record (critic P1) |

New program_budget_account rows:

| program | account | relation | status | note |
|---|---|---|---|---|
| AUS-CIS | (no change) | | | Already linked to AU-DCCEEW-1.1 and AU-TREASURY-1.4 (BP3 NP payments, nfp) |
| AUS-EMDG | AU-AUSTRADE-1.1 | funds | ai_extracted | MYEFO 2026-27 FAT savings measure ($80.0m EMDG milestone redesign; Austrade payments row). Austrade PBS not retrieved |
| AUS-EPBC-APPROVALS | AU-NEPA-1.1 | admin | source_checked | EPBC performance measures under National EPA Program 1.1 from 2026-27 |
| AUS-EPBC-APPROVALS | AU-DCCEEW-2.1 | admin | source_checked | EPBC performance measures under DCCEEW Program 2.1 in 2025-26 |
| AUS-SNOWY-2-EQUITY | (blank) | funds | source_checked | BP2 2024-25 p. 101: DCCEEW administers the $2.6bn equity investment; Finance administers the $4.5bn loan. The DCCEEW PBS shows Administered Assets and Liabilities (Bill 2) of $1,528,971k in 2025-26 (incl. "Other items" $975,000k) and $891,092k in 2026-27, but does not itemise SHL. No account asserted |
| AUS-KURRI-KURRI | (blank) | funds | source_checked | MYEFO 2021-22 p. 268: up to $600.0m equity over three years from 2021-22 to SHL; payments under DISER, nfp. No PBS program or Act line identified |
| AUS-EV-FBT-EXEMPTION | (blank) | funds (placeholder) | ai_extracted | Tax expenditure, TEIS item D33; account not applicable. Item code copied from the existing checked program_appropriations rows |
| AUS-SOCI-REGIME | none added | | | Home Affairs PBS blocked (403); the program carrying the Cyber and Infrastructure Security Centre is not identifiable from sources read. Not evidence of absence |

Blank `account_id` rows trigger the validator *warning* "no account symbol identified". That is intended here.

## (4) Kurri Kurri cost conflict (for the program batch; both values kept, neither preferred)

| Date | Figure | Kind | Source |
|---|---|---|---|
| 2021-12 (MYEFO 2021-22) | up to $600.0 million equity over three years from 2021-22 | Commonwealth equity decision (measure) | au_myefo_2021_22, Appendix A p. 268 (also a Part 6 fiscal risk, p. 105) |
| 2023-08-31 | $950m total target cost, "funded by Snowy Hydro" | company project cost | au_snowy_hpp_news, item 31/08/2023 (as recorded on AUS-KURRI-KURRI) |
| 2024-12-16 and 2025-07-07 | about $1.3bn expected cost | company project cost | au_snowy_hpp_news, items 16/12/2024 and 07/07/2025 (as recorded on AUS-KURRI-KURRI) |

The $600m is a Commonwealth equity ceiling, and the $950m and $1.3bn figures are project cost statements by Snowy Hydro.
They measure different things and must not be added or netted. The AUS-KURRI-KURRI record says the $600m was "not found in
BP2 2021-22" and is "not recorded". It is in MYEFO 2021-22 Appendix A. For the program batch: add it as a `score_estimate`
funding entry citing au_myefo_2021_22, and set the 2021 snapshot from it. No program_appropriations row was written:
nothing found appropriates a Kurri-specific amount.

## (5) program_appropriations review (all rows)

- `fiscal_year`: every row is `YYYY-YY` except AUS-NAIF-LOANS (A$7bn s 41 ceiling), left blank on purpose because the
  ceiling is cumulative. The validator accepts blank. If a year is required, the program batch must choose the year the
  appropriation commenced; NAIF Act s 2 was not read, so no year is asserted. The Fuel Security s 58 ceiling keeps
  2021-22, with the limitations text saying it is the start year, not a single-year amount.
- `appropriated` retained only where an Act appropriates the amount:
  - ARENA Act s 64 yearly maxima and the prescribed s 64(2) amount;
  - the CEFC Special Account $11.5bn credit;
  - the NRFC Special Account $5bn credit;
  - the NAIF s 41 ceiling;
  - the Fuel Security s 58 ceiling;
  - two Appropriation Act lines, re-sourced from BP4 to the Act itself after reading Schedule 1: NRFC $17,773k and CEFC
    $5,001k for 2026-27 (`au_app_act_1_2026_27`, printed pp. 102 and 31/35).
- Added: AUS-ARENA-RDD / AU-DCCEEW-1.1, 2026-27, `appropriated` $18,462k. This is the Act Schedule 1 payment to ARENA, an
  entity-level placeholder like the existing 2025-26 $67,092k row.
- PBS current-year and estimated-actual figures stay `budget_estimate`; PBS/BP3 out-years stay `forward_estimate`. No
  changes were needed.
- Removed as double entries of the same money:
  - ARENA Act 2026-27 $212,177k (the BP4 general row duplicated the BP4 special-appropriations row; merged into the
    `au_bp4_2026_27_spapp` row);
  - CEFC Special Account $410,000k (2025-26) and $4,335,000k (2026-27) (the BP4 general rows duplicated the
    `au_bp4_2026_27_sa` rows; availability and limitations carried over).

  The validator's double-counting key missed these pairs because `legislation_id` differed.
- Removed as a costing, not an appropriation: AUS-CRITICAL-MINERALS-GRANTS 2022-23 `forward_estimate` $50,000,000 (CMDP "up
  to $50m" envelope from the Explanatory Statement, au_irda_cmdp_2022_es). For the program batch: keep it as a program
  funding entry (envelope; annual split not stated).
- No `score_estimate`, `authorized`, `obligated` or `outlaid` rows remain.
- Costings for the program batch (not stored here):
  - Snowy 2.0: $1.38bn equity (BP2 2019-20); $2.6bn equity and $4.5bn loan (BP2 2024-25); $3.0bn equity and $4.0bn loan
    (MYEFO 2026-27). These are already on AUS-SNOWY-2-EQUITY.
  - EMDG: -$80.0m in 2027-28 and $13.7m over four years from 2026-27 (MYEFO 2026-27).

## Open items (not in this batch's files)

1. Legislation ids cited in program_appropriations but absent from legislation.yml (validator warnings):
   - au-australian-renewable-energy-agency-act-2011
   - au-clean-energy-finance-corporation-act-2012 (now unreferenced after the dedupe)
   - au-renewable-energy-electricity-act-2000
   - au-federal-financial-relations-act-2009
   - au-northern-australia-infrastructure-facility-act-2016

   Create stubs (legislation batch) or blank them.
2. A National EPA institution record is needed; AU-NEPA-1.1 then gets its `institution_id`.
3. AUS-KURRI-KURRI and AUS-SNOWY-2-EQUITY `funding_type` is `unknown`, and AUS-EMDG's funding is unrecorded. Program batch
   items:
   - add the MYEFO 2021-22 $600m equity to AUS-KURRI-KURRI (see (4));
   - consider `annual_appropriation` for the equity paths once the Appropriation Act (No. 2) line is read.
4. Still to read:
   - Finance and Home Affairs PBS 2026-27: SHL equity and loan lines, and the SOCI/CISC program;
   - Austrade PBS: EMDG component;
   - 2020-21 and 2021-22 DISER PBS: historical program titles.
5. The AU-DISR-1.1 note quotes the PBS's "Anti-Dumping Commission". The body is now the Australian Trade Remedies
   Commission (inst_core). Left as printed in the PBS.

## Verification

Adversarial verifier, 2026-12-21.

- **Appropriation Act (No. 1) 2026-2027 (C2026A00054), Schedule 1, re-read from the FRL Word document.** All figures confirmed:
  - ARENA $18,462k (italic 2025-26: $67,092k).
  - CEFC $5,001k (italic $20,020k).
  - NRFC $17,773k (italic $14,200k).
  - National Environmental Protection Agency departmental $206,416k.
  - Austrade Outcome 1: departmental $278,404k and administered $118,950k, with italic $278,159k and $121,400k. The Austrade entity total of $289,815k includes Outcome 2.
- **MYEFO 2021-22 re-fetched.** Printed p. 268, "Snowy Hydro Limited - Hunter Power Project": "up to $600.0 million in equity over three years from 2021-22", payments nfp, listed under the Department of Industry, Science, Energy and Resources. Confirmed.
- **Removed duplicate rows.** Checked against the pre-edit backup. Each one removed has a surviving row with the same program, fiscal year, measure and amount, so no money was lost or double-entered. The CMDP $50m row was removed as a costing, and its details are kept in these notes.
- **Corrections in canonical files.**
  - program_appropriations.csv: the new ARENA 2026-27 $18,462k Act row is re-pointed from AU-DCCEEW-1.1 to AU-ARENA-1.1. This makes it consistent with the CEFC and NRFC rows for the same Schedule 1 payments-to-corporate-entities lines, which use AU-CEFC-1.1 and AU-NRFC-1.1. AU-ARENA-1.1 already records this amount. The 2025-26 ARENA row on AU-DCCEEW-1.1 is pre-existing and is sourced to the DCCEEW PBS, so it was left unchanged. A merge reviewer may want to align it.
  - program_budget_account.csv: the AUS-EV-FBT-EXEMPTION row was deleted. It had a blank account and relation 'funds', which the row itself described as a placeholder ("no account is involved"), so it asserted a funding relation that does not exist. The tax expenditure stays recorded in program_appropriations.csv. The Snowy 2.0 and Kurri Kurri blank-account rows were kept: the validator treats a blank account as a warning ("no account symbol identified"), and both rows cite a source for the funding.
- **References and format.** Every account_id and source_id resolves. Legislation ids resolve once _staging/r2_legislation is merged. CRLF line endings and minimal quoting are kept. The verifier's backups are in <session scratchpad>/v3/bak/.
- **Verdict:** pass with two corrections.
