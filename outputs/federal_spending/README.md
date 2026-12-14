# Federal spending tracker outputs (versioned)

These files are gzipped copies of what `scripts/48_build_federal_spending.R` writes to
`data/processed/federal_spending/`. Rebuilding those from raw takes the USAspending and Treasury pulls
(`scripts/47`, `scripts/49`), which are slow and throttled. Other modules can read this snapshot instead.
For example, the USA country strategy brief (`scripts/92_export_country_briefs.R`) reads it for its spending facts.

- **Built:** 2026-12-07, from branch `feat/federal-spending-tracker` at commit `96a00f15`.
- **Inputs:** USAspending.gov account data (File A/B), award data (File C, prime awards, DEFC), Treasury OTA tax
  expenditure editions FY2020–FY2027, and the statute tables in `config/federal_spending/`.
- **Method:** `docs/federal-spending-tracker-methodology.md`. The file list and columns are in the header of `scripts/48`.
- **Format:** every file is the build's CSV, compressed with gzip (`readr::read_csv` and `data.table::fread` read
  `.csv.gz` directly). File B lines are 117 MB uncompressed, which is above GitHub's per-file limit; that is why the
  files are compressed.

| file | uncompressed bytes | sha256 (first 16, uncompressed) |
|---|---:|---|
| awards_classified.csv | 39,401,470 | ed0ad5b940f0ab23 |
| budget_authority.csv | 1,104,180 | f78a33dac0c4fa7d |
| file_b_lines.csv | 116,833,114 | cfceedec9d3e6764 |
| iija_budget_authority.csv | 12,140 | c029e4d82baa35e8 |
| iija_reconciliation.csv | 2,318 | ecdf9f6e535cbf5b |
| ips_record_links.csv | 10,757 | 2b23d3bb9f84cfea |
| ledger_cells.csv | 595,722 | d420046339e42ff1 |
| statutory_cells.csv | 89,730 | d7876b07ffbade45 |
| tax_expenditures.csv | 1,562,330 | 324f0b237a99dfef |
| unmapped_awards.csv | 4 | 91a4e2f100227487 |
| unmapped_lines.csv | 1,567 | fa5383e0669de015 |

**To refresh:** run `scripts/47` → `scripts/49` → `scripts/48`, gzip each file in
`data/processed/federal_spending/` into this folder, and update the commit, date and table above.
