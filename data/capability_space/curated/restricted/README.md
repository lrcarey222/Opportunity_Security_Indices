# Restricted curated rows (not in git)

Everything in this folder except this README is git-ignored. Rows here come from licensed series: anyone may cite them but must not redistribute them.

| File | Rows | Source | Why it is restricted |
|---|---|---|---|
| `auto_history_wards_atsumi2017.csv` | 82 | Atsumi, T. (2017), *A review of Japanese voluntary export restraint (VER) on automobiles*, Meiji Gakuin University research publication no. 154, Tables 1-2 (pp. 86-88) | Figures are compiled from Ward's Automotive Yearbook (licensed) and JAMA. Its terms are "cite, do not redistribute the underlying Ward's series". |

The file has the same columns as `../auto_history_observations.csv`. Every row carries its citation, URL and table/page location. It covers six `auto_hist.*` indicators:
- `us_new_car_sales_total`, `us_imported_car_sales` and `us_import_share_new_cars` (1974-1984);
- `jpn_car_exports_to_us` (1974-1995);
- `jpn_us_ver_limit` (JFY1981-1993);
- `jpn_transplant_us_production` (1982-1995).

## How it is used

`scripts/66_build_capability_space.R` reads this file together with `../auto_history_observations.csv` into the `curated_auto_history` source. If the file is missing, the build prints a message and goes on without it.

`scripts/capability_space/diag_industry.R` builds diagnostic G4 (`G4_curated_auto_history.csv/.png`) only from these rows. G4 is therefore also git-ignored, and it is skipped on a clone without the file.

## Recreating it

Download the PDF from <https://econ.meijigakuin.ac.jp/research/publication/154-5.pdf> and re-key Table 1 (panels a and b) and Table 2, following the source locations and row notes in a colleague's copy of the file. The text extraction garbles the column layout. Check each row against the implied import shares (row notes give the check years) before use.

The event narratives in `data/capability_space/events/` (EVT-USA-JPN-IMP-1974, -VER-1981, -FDI-1982) describe these series qualitatively and point here. They quote only the MITI VER ceilings (1.68m, 1.85m, 2.3m, 1.65m), which are policy parameters, not Ward's data. Keep it that way: do not paste values from this file into YAML, docs or committed outputs.

Committed QA outputs from a local build (`qa/coverage.csv`, `qa/coverage_by_source.csv`, `SOURCE_INVENTORY.md`) count all 111 rows. They hold counts and year ranges only, no values. A build on a clone without this file gives 29.
