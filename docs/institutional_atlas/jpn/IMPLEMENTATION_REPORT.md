# Japanese Institutional Atlas: implementation report (2026-12-22)

## What was built

The US Institutional Atlas brief was applied to Japan (national government) with the same engine.

* **Country layer.** Scripts 71-74 take `--country jpn`. Config is in `config/institutional_atlas/jpn/`, data in
  `data/institutional_atlas/jpn/`, outputs in `outputs/institutional_atlas/jpn/`.
* **Research.** Topic batches with a separate checking agent each, a completeness critic, a second round for the gaps it
  found, and a final review of the chapters, profiles, explorer and a sample of sources. Batch notes, the critic report
  and the merge fixes are in `data/institutional_atlas/jpn/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, institution, sector and Diet committee profiles, PAM and
  Sector Roadmap exports, NEIS-style exhibits (PNG + SVG with data), the companion chapters
  (`HANDBOOK_PART_III_DRAFT.md`, chapters 1-4 and appendices A-F) and an offline `explorer.html`.

Build: 0 validation errors, 21 warnings; review queue 179 items (55 priority 1, including the manual items).

## Changes to shared code

* **Double counting fixed.** `view_institution_x_sector_x_observed` counted a program's money once for each delivery role
  an institution held (financier, administrator, allocator). The US and Australian versions had the same error: for
  example, amounts shown for DOE offices were doubled and most ARENA amounts tripled. All three Atlases were rebuilt.
* `ledger_overrides.csv` lets a country re-file ledger records without changing the ledger.
* A country can take formal committee jurisdiction only from authority-committee links
  (`country.formal_jurisdiction_source`). Japan does; the US and Australia are unchanged.
* `authorized_not_funded` no longer lists a program paid from a multi-year fund whose appropriation is recorded under
  another program.
* Outside the US: sector profiles include ledger technologies with no taxonomy cell, Appendix F says what each budget
  line covers, section 4.1 shows equity and guarantees, and cross-country findings are labelled.

## Final review

A sample of 27 source-checked claims, weighted to large amounts and legal claims rather than random, was traced again to
its sources and all 27 held. The review also raised 33 presentation and data findings. The main ones were the double
counting, committees shown with jurisdiction they do not formally hold, every Diet committee labelled "Joint" in the
explorer, a guarantee frame shown as unused authority, and agency-wide budget lines shown without a warning. These were
corrected and the outputs rebuilt. The explorer was tested with a simulated browser (all seven tabs load without script
errors), not viewed on screen.

## Highest-priority review (`review_queue/review_queue.csv` and `manual_items.csv`)

1. Facts that rest on METI pages, from a network that can open them.
2. Overlapping whole-item, fund and agency budget lines: whether they need a parent-item flag.
3. Legal readings: the Green Innovation Fund, the capacity market and decarbonisation auction, and the strategic
   production tax credit.
4. Two semiconductor supply lines read but not placed (¥437.6bn, FY2023 supplementary; ¥152.3bn, FY2022 second
   supplementary).
5. The JBIC and NEXI strategic investment facility: its share of the FY2026 lines and the designation of the Japan-US
   arrangement.
6. The ten benchmark authorities and programs.
