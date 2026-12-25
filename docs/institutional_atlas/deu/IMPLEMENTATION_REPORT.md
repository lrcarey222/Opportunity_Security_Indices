# German Industrial Policy Institutional Atlas: implementation report (2026-12-24)

## What was built

* **Country layer.** Scripts 71-74 take `--country deu`.
* **Research.** Six topic batches, followed by two separate checking passes that compared claims with the official sources and
  corrected or removed what did not hold. Two programs (industrial decarbonisation grants and the SEFE rescue) were added after those checks. They had only spot checks. Batch notes: `data/institutional_atlas/deu/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, profiles, exports, NEIS-style exhibits with data, the
  companion chapters and an offline `explorer.html`.

Build: 0 validation errors, 0 warnings. Review queue: 195 items (48 priority 1), of which 11 were written by hand.

## Changes to shared code

* The engine reads a national IPS set without its EU-level records.
* Optional crosswalk `eu_program_link` with checks, a table and a section in the explorer. It exists only where the file exists.
* Labels for the Bundesrat in committee charts.

The tables, profiles, queries and exports of the US, Australian, Japanese, Korean and EU Atlases were rebuilt before and after
these changes, without money data from the ledgers. All files were identical. Their explorer pages were not rebuilt.

## Highest-priority review

1. The 2027 reform needs State aid approval. None was found by 24 December 2026. Has the Commission approved the 2027 support rules?
2. 2025 and 2027 budget lines rest on the draft plus Budget Committee changes. Compare the lines marked as extracted with the printed final budgets.
3. Three acts passed on 18 December 2026 (gas and hydrogen market, heat planning, energy efficiency) were not in the Federal Law Gazette by 24 December. Have they been published, and from what date do they apply?
4. The decree of May 2025 lists investment screening among tasks moved to the digital ministry. The Foreign Trade and Payments Act names the economics ministry. Which ministry screens investments now? The digital ministry has no record.
5. The budget line for hydrogen in industry pays projects of common European interest and most likely the steel grants. The budget gives no split. What share of the line goes to the steel projects, and what has been paid?
6. ArcelorMittal gave up its project in 2025 and the grant decision was withdrawn. Was any money paid before the withdrawal?
7. Sales of the federal stakes in Uniper and SEFE have started. No completed sale was found. What is the state of both sales?
8. Closing of the purchase of 25.1 percent of TenneT Germany is not confirmed. On what date did the purchase close, and at what price?
