# Notes: power sector programs

Coverage: 16 programs, two accounts, sector coverage, review of all mappings in the policy records, instruments, authorities, roles and enacted budget lines.

## Not fetched or not read
- Decree annexes with the yearly supply obligation and public building shares.
- Power market rules on storage, full auction notices, results of solar auctions, and the full 11th Basic Plan.
- Budget documents by item. Amounts come from ministry releases (rounded to KRW 100 million, except the 2026 supplementary table).
- An official source for the Korea Development Bank finance to Taihan Cable & Solution.
- The final volume of the 2026 storage round, due on 4 December 2026.

## Ids needed from other batches
- Institution kr_hlw_committee and authority kr_smr_act_2026: still missing in the institution and authority batches.
- Budget ids used in the appropriations file: kr-budget-2024, kr-budget-2025, kr-budget-2026, kr-supplementary-budget-1-2026, kr-budget-2027. All five exist in the legislation file.
- Accounts KR-FUND-ELECTRIC-POWER-INDUSTRY and KR-FUND-RADWASTE are defined here. Merge if the accounts batch uses other ids.

## Open questions
- P1: RPS. The amended Act keeps the obligation article after 1 January 2027 while the policy record says the RPS is abolished. The ministry describes a phased end. The record is flagged as a conflict.
- P1: Cable finance. Confirm amount, terms and signing in an official source, or keep as reported only.
- P1: Nuclear supplier loans. Were loans offered in 2026, and is there a 2027 amount? Which account pays?
- P2: Future Energy Fund. The policy record (December 2023, USD 313.7 million) and the official release (April 2024, KRW 9 trillion target) differ. How much has been paid in?
- P2: Which program and which accounts carry the 2027 grid items? They were removed from the Power Grid Act program (see Verification).
- P2: Has the basic plan under the Power Grid Act been adopted, and has a first offshore wind preliminary zone been designated?
- P2: 12th Basic Plan and third high-level waste basic plan: not adopted on 22 December 2026 as far as found. Recheck in early 2027.
- P3: Start dates of net metering, the public building duty and equipment certification rest on the earliest notice listed or are blank.

## Verification
Checked on 22 December 2026 against law texts, National Assembly bill records and ministry releases.

Confirmed: bill, Act and promulgation data; RPS obligation, end of certificates and new contract market; offshore wind, grid, distributed energy, high-level waste and SMR Act articles; storage and auction volumes and prices; 99 grid projects; spent fuel charge; Future Energy Fund amounts; nuclear loan terms; every budget amount.

Corrected
- Nuclear sites: candidate sites named on 17 June 2026 (Yeongdeok, Gijang) added from a press report.
- RPS: transitional rule stated (licence by end of 2026, inspection by end of 2027); 15% obligation for 2026 added.
- SMR definition now includes the 1,000 MW thermal limit. Car park duty start (28 November 2025) added. Three-zone release dated 25 December 2025. Direct supply in zones now follows art. 43.
- Rows citing the Electric Utility Act and the Nuclear Safety Act now say that the text cited includes, or is, a version that starts later.
- Budget rows for offshore connection, distributed energy and nuclear upgrading downgraded to ai_extracted: the amounts are official, the link to the program is inferred.

Removed
- Five 2027 budget rows under the Power Grid Act (KEPCO equity KRW 500.0 billion, transmission-side storage 572.4, substations 65.8, power quality 36.0, undergrounding 2.7) and the matching budget committee role. They are enacted lines, but the release does not tie them to the Act. The amounts are kept in the program text.

Still open
- Final storage volume of 4 December 2026, first offshore wind preliminary zone, and an official source for the nuclear sites.
- The fund paying renewable loans and subsidies is taken from the support notice, not from budget documents.
