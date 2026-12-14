# Source register

`docs/source_register.csv` lists every external dataset the repository uses, one row per source.
`docs/sources.md` still documents what the pipeline itself reads. The register widens that view to
chart and memo work, and to sources that so far exist only on a branch.

Rebuild it after any change to the inputs below:

```
Rscript scripts/03_build_source_register.R
```

The test `tests/testthat/test-source-register.R` fails when the committed CSV is stale.

## Where a source is recorded

| The source is... | Record it in |
| --- | --- |
| a file the pipeline reads (`file.path(raw_data_path, ...)`) | `config/raw_inputs_manifest.yml` (scripts/01 discovers it; you add the provenance) |
| a folder a main script reads, or a file only a chart module reads | `config/source_register.yml` |
| staged only on an unmerged branch | `config/source_register.yml` with `status: branch_only` and `branch:` |
| kept on disk but read by no live code (a previous vintage, a `Legacy Scripts/` input) | `config/source_register.yml` with `status: archived` |
| part of a chart or memo project with its own register | `<project>/data/sources.csv` (Year in Review format), merged automatically |

Every source gets one `source_id` across all three. The build stops on duplicates.

## Fields

| Field | Meaning |
| --- | --- |
| `licence` | The licence or terms, as the publisher states them. |
| `redistribution` | `open` (may be republished, e.g. in the Explorer bundle), `cite_only` (quote or chart with a citation, but don't redistribute the data) or `internal` (analysis only). |
| `retrieved`, `published` | When we pulled it, and the publisher's release date. |
| `coverage`, `units`, `frequency`, `limitations` | What the data cover and the caveats a reader needs. |
| `consumers` | `script:<file>`, `chart:<file>` or `project:<name>`: who reads it. |
| `location` | Repo-relative paths. `data/raw/...` paths are what the unregistered-data check matches. |
| `status` | `integrated` (pipeline on main), `chart_only` (read on main by chart or memo code only), `branch_only` or `archived` (kept, but no live code reads it). |

Leave a field out rather than guess. The build reports missing licence, redistribution and URL as
curation gaps, not errors.

## Unregistered raw data

The build lists every top-level file or folder in the raw-data folder (`OPSI_RAW_DIR`, else
`data/raw`) that no row accounts for. Register each one, or move it to `data/raw/_archive/<label>/`
with a README saying what superseded it (the check skips `_archive`). `--strict` turns errors and
unregistered entries into a non-zero exit. CI has no raw data, so this check runs only locally.
