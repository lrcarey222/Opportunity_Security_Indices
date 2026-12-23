# EU Industrial Policy Institutional Atlas: implementation report (2026-12-23)

## What was built

The US Institutional Atlas brief was applied to the European Union as a level of government, with the same engine.

* **Country layer.** Scripts 71-74 take `--country eu`. Config is in `config/institutional_atlas/eu/`, data in
  `data/institutional_atlas/eu/`, outputs in `outputs/institutional_atlas/eu/`.
* **Research.** Eleven topic batches, each followed by a separate checking pass, then a final review of the chapters,
  profiles, completeness and a sample of sources, then a last round for the records the review found missing. Batch notes
  are in `data/institutional_atlas/eu/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, institution, sector and committee profiles, PAM and Sector
  Roadmap exports, NEIS-style exhibits (PNG + SVG with data), the companion chapters (`HANDBOOK_PART_III_DRAFT.md`, chapters
  1-4 and appendices A-F) and an offline `explorer.html`.

Build: 0 validation errors, 1 warning (the proposed European Competitiveness Fund has no delivery body yet). Review queue:
282 generated items (65 priority 1), plus 21 manual items.

## Changes to shared code

Every change is switched on by the EU `vocab.yml`. The tables, profiles, exhibits and chapters of the other four Atlases are
unchanged; their explorer pages carry a few new template lines.

* **IPS records.** The engine can merge EU-level records held in several national sets into one record per id.
* **Proposals.** Programs that are not law are kept apart: they are left out of matrices, coverage and Exhibits 2 and 5 to 8,
  with a note, and the exports mark them as proposed only.
* **Money.** Amounts in euro, ledger adjustments netted within a program, readable amounts and money notes in profiles.
* **Committees.** Parliament committees and Council bodies have their own names and labels in charts and the explorer.
* **Evidence.** Findings of official audit reports can be cited without an Evidence Base id.
* **Roles.** Responsibilities under international arrangements appear in institution profiles.

One defect was seen and left alone: budget resources appear as raw data in some institution profiles of the other four Atlases
(US 39, Japan 17, Australia 12, Korea 12 files). The EU profiles use the corrected layout.

## Final review

The final review raised 64 findings on data, wording, presentation and missing records. They were corrected or, where the
answer needs a person, added to the manual review items, and the outputs were rebuilt. All budget rows for 2021-2026 were
matched to the budget texts. The five Atlas test files pass. The explorer was tested with a simulated browser (all seven tabs
and every listed record open without script errors), not viewed on screen.

## Highest-priority review (`review_queue/review_queue.csv` and `manual_items.csv`)

1. The 2027 budget lines, against the published budget.
2. Files about to change: the energy network guidelines, the grid permit directive, the carbon border levy extension, the State aid
   block exemption that applies from 1 January 2027 and the market stability reserve decision of 24 December 2026.
3. Final payments of the Recovery and Resilience Facility.
4. Links between Commission departments, Council configurations and acts that are inferred from the subject.
5. The ten benchmark authorities and programs.
