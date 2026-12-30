# Canadian Industrial Policy Institutional Atlas: implementation report (2026-12-28)

## What was built

* **Country layer.** Scripts 71-74 take `--country can`.
* **Research.** Seven topic batches (one for the provinces), followed by two separate checking passes. These compared about 620 claims with the cited sources, most of them by script,
  and corrected or removed what did not hold. Two provincial tax laws were added after those checks. Batch notes: `data/institutional_atlas/can/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, profiles, exports, NEIS-style exhibits with data, the
  companion chapters and an offline `explorer.html`.

Build: 0 validation errors, 1 warning (no law is linked to the federal guarantees of the Lower Churchill projects). Review queue: 123 items (46 priority 1), of which 15 were written by hand.

## Changes to shared code

* The engine and the script that merges the research batches read amounts in Canadian dollars.

All eight other Atlases were rebuilt with the code before and after this change, without money data from the ledgers: tables, profiles, queries,
exports, figures and explorer pages. All 1,823 files were identical.

## Highest-priority review

1. The Building Canada Strong Act (Bill C-39) passed on 16 December 2026. Its changes to impact assessment, major projects and the energy regulator start by order. No such order was found, and Orders in Council were not searched. Which parts are in force?
2. The Strengthening Canada's Defence Sector Act creates a defence investment corporation. The Act gives 16 December 2026 as its date of assent; the agency's site gives 18 December. What is the legal form of the agency today, and has the transfer started?
3. The Act sets a limit of C$5 billion. Official pages speak of C$10 billion. The order that raised the limit was not found. Which order sets the higher limit?
4. Bill C-43 was in the House finance committee. It would merge the loan guarantee corporation into the Canada Infrastructure Bank, bring the export bank and the development bank together and change industrial carbon pricing. Has the bill passed, and in what form?
5. The 2026 sales target was waived by announcement in September 2025 and the repeal was proposed in August 2026. No final legal text of either was found. What is in force today?
6. The final Quebec vehicle sales targets of August 2026 were not read. The Quebec law site refuses automated access, so Quebec laws were read from reports and government pages. Check the Quebec laws and targets by hand.
7. The maximum amounts for the Volkswagen and NextStar plants cover federal and Ontario money together. Only small amounts have been paid. What are the federal and Ontario shares and the present schedule?
8. Site and grid payments for the St. Thomas battery plant are left out, because they may be part of the C$500 million of Ontario support that is counted. Are they separate money?
9. Trade talks with the United States were suspended on 21 August 2026. No official text on a restart was found. Have the talks restarted?
10. The record rests on the NEIS ledger only. The agreements were not opened. Confirm the agreements, the companies and the amounts in Alberta public accounts.
