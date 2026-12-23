# Korean Institutional Atlas: implementation report (2026-12-23)

## What was built

The US Institutional Atlas brief was applied to Korea (national government) with the same engine.

* **Country layer.** Scripts 71-74 take `--country kor`. Config is in `config/institutional_atlas/kor/`, data in
  `data/institutional_atlas/kor/`, outputs in `outputs/institutional_atlas/kor/`.
* **Research.** Topic batches with a separate checking pass, a second round for the gaps found, and a final review of the
  chapters, profiles, explorer and a sample of sources. Batch notes are in
  `data/institutional_atlas/kor/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, institution, sector and National Assembly committee
  profiles, PAM and Sector Roadmap exports, NEIS-style exhibits (PNG + SVG with data), the companion chapters
  (`HANDBOOK_PART_III_DRAFT.md`, chapters 1-4 and appendices A-F) and an offline `explorer.html`.

Build: 0 validation errors, 8 warnings (observed-use rows whose source is a press release or agency page rather than award
data; each was read and cites a real loan, selection or delivery). Review queue: 152 generated items (60 priority 1), plus
17 manual items.

## Changes to shared code

These also change the US, Australian or Japanese outputs, which were rebuilt:

* **Committee matrices (Japan, Korea).** Committees that only examined or reported a bill are no longer counted as having
  jurisdiction. Counts in Japanese Exhibits 7 and 8 fall accordingly.
* **Profiles.** A finding linked to several programs is listed once, pooled findings are labelled as cross-country, and the
  solar and wind profile lists each committee once.
* **Explorer.** The programs-by-sector table now counts explicit targeting as sourced coverage; it was left out before.
  Program ids in text appear as names, and headings name the right country.
* **Charts.** Exhibits 5 and 6 say how many programs have no stage and are not shown. Exhibit 4 includes guarantees
  (Australia A$25m, Japan ¥30bn were missing) and uses two rows when there are more than three panels.
* **Limited-deployment query (outside the US).** Budget lines now stop at the current year and are net of recorded cuts;
  loans, equity and guarantees are shown beside them.
* **Section 4.1 (outside the US).** Tax expenditure lines are counted in their own column.
* **Quoted names.** "Congressional Research Service" and similar source names are no longer translated.

New options used by Korea only: amounts in won, the status "enacted, not in force", money attributed to the body a ledger
names (`ledger_agencies`), and per-country query roles and policy function labels.

## Final review

A sample of 36 records was traced again to its sources; no amount, Act number or promulgation date failed. The review
raised 52 findings on data, wording and presentation. They were corrected or, where the answer needs a person, added to the
manual review items, and the outputs were rebuilt. The four Atlas test files pass. The explorer was tested with a simulated
browser (all seven tabs and every listed record open without script errors), not viewed on screen.

## Highest-priority review (`review_queue/review_queue.csv` and `manual_items.csv`)

1. Capital paid into the Korea-U.S. Strategic Investment Corporation and the recipient of the 2027 line.
2. Changes on 1 January 2027: the renewable supply obligation, the energy special account, the production tax credit decree
   and the electric vehicle acquisition tax relief.
3. Facts that rest on press reports: the Taihan Cable finance, the April 2026 credit to the Korea National Oil Corporation
   and the special committee on mega-regions.
4. The 2026 carbon capture project, where two official amounts differ.
5. The ten benchmark authorities and programs.
