# UK Industrial Policy Institutional Atlas: implementation report (2026-12-27)

## What was built

* **Country layer.** Scripts 71-74 take `--country gbr`.
* **Research.** Six topic batches, followed by two separate checking passes. These compared 415 claims with the cited sources and
  corrected or removed what did not hold. The Sustainable Aviation Fuel Act 2026 and the Renewable Heat Incentive were added after those checks. Batch notes:
  `data/institutional_atlas/gbr/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, profiles, exports, NEIS-style exhibits with data, the
  companion chapters and an offline `explorer.html`.

Build: 0 validation errors, 2 warnings (no delivery body is recorded for the coal phase-out, and no law for Clean Energy Investment and Scale). Review queue: 143 items (41 priority 1), of which 13 were written by hand.

## Changes to shared code

* The engine reads amounts in pounds, in the registries and in the ledger.
* Labels for the House of Commons (HC) and the House of Lords (HL) in committee charts.
* Optional setting `committee_chart_labels` for shorter committee names in charts.

* The script that merges the research batches no longer writes an empty EU link table for a country outside the EU.

All seven other Atlases were rebuilt with the code before and after these changes, without money data from the ledgers: tables, profiles, queries,
exports, figures and explorer pages. All 1,609 files were identical.

## Highest-priority review

1. No official text was found for Clean Energy Investment and Scale. Every value rests on the NEIS policy record. Does the scheme exist, and what is the official source?
2. The Budget of October 2026 announced total capital of £43.2 billion. The framework document of May 2026 still gives £27.8 billion. How much of the higher amount is in force?
3. Ledger equity adds up to about £6.5 billion. The National Audit Office gives £5 billion invested before the investment decision. Which amount is right, and what explains the difference?
4. The carbon border charge applies to imports from 1 January 2027, a few days after the date of this Atlas. Change the status to in force.
5. The end of new exploration licences is in the Energy Independence Bill, which was before the House of Commons on 27 December 2026. Has the Bill passed, and in what form?
6. The Standing Orders of the House of Commons could not be read, because the site refuses automated access. Remits come from the committee records of Parliament. Check Standing Orders 148, 152 and 152A by hand.
7. Official pages describe the agreement to link the UK and EU emissions trading systems both as concluded and as signed. Which is right, and when does it start?
8. No Act that gives the spending power was found for the Electric Car Grant, the charging grants, the Industrial Energy Transformation Fund, or the wind and critical minerals grants. Only the yearly Supply Acts are linked. Which Acts give the power?
