# French Industrial Policy Institutional Atlas: implementation report (2026-12-24)

## What was built

* **Country layer.** Scripts 71-74 take `--country fra`.
* **Research.** Six topic batches, followed by two separate checking passes that compared claims with the official sources and
  corrected or removed what did not hold. Batch notes: `data/institutional_atlas/fra/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, profiles, exports, NEIS-style exhibits with data, the
  companion chapters and an offline `explorer.html`.

Build: 0 validation errors, 2 warnings (two programs with no delivery body recorded). Review queue: 180 items (46 priority 1), of which 10 were written by hand.

## Changes to shared code

* The engine reads a national IPS set without its EU-level records.
* Optional crosswalk `eu_program_link` with checks, a table and a section in the explorer. It exists only where the file exists.
* Labels for the Bundesrat in committee charts.

The tables, profiles, queries and exports of the US, Australian, Japanese, Korean and EU Atlases were rebuilt before and after
these changes, without money data from the ledgers. All files were identical. Their explorer pages were not rebuilt.

## Highest-priority review

1. The finance law for 2027 was adopted on 18 December 2026 and is before the Constitutional Council. All 2027 amounts are recorded as estimates. Was it promulgated, and which articles were struck down?
2. No consolidated code or promulgated law was read on the official law portal, which refuses automated access. Laws were read as adopted by the National Assembly. Check the code citations and the founding decrees by hand on the portal.
3. Commission approval, loan signature and State guarantee for the six reactors are not final. What is the state of each?
4. Aid for the Crolles plant is recorded as committed. What has been paid is not known. Which share has been paid, and does GlobalFoundries still take part?
5. Several ledger rows name the State and Bpifrance together. The body that signed each award is not known. Which operator signed these awards?
6. The 2026 line (EUR 500 million) is a commitment authorisation. All other French budget rows are payment appropriations. Find the payment appropriation for 2026.
