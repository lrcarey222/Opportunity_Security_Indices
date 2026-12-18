# Handbook research pack: production conventions (for every producer)

The brief is `docs/handbook_research_pack/BRIEF_2026-12-14.txt`. Read sections 2 and 4-9 of it before starting.
The output is a **research pack** for a separate author. It is not the Handbook. It contains facts, empirical findings,
exhibits and sources. It never contains prescriptions.

## Snapshot (publication baseline)

- **Snapshot date: 2026-12-14.** Code and module data: `origin/main` at `a8074fc2`. This includes the Evidence Base
  (#413), Institutional Atlas v0.2 (#421), the federal spending tracker (`outputs/federal_spending`, built 2026-12-07
  from `96a00f15`), IPS 0.9.0 with the reviewed country sets (#384/#404) and the policy register (#401).
- **AIB/sector indicator tables** come from the supply-chain-stages checkout at `$OPSI_STAGES_DIR/data/processed`
  (default: the sibling folder `../stages`, commit `3c40c9d6`). The AIB Explorer bundles were exported from these
  tables. Core tables are dated 2026-10-30, and the strategic-position table is dated 2026-11-17. Record the file
  date of every table you use in the source note.
- IPS 0.10.0 (draft PR #420) and deployment priority (draft PR #422) are **not** in the baseline. Mention them only
  as pending changes.

## Where to write (all under `outputs/handbook_research_pack/`)

| What | Where |
|---|---|
| Chapter brief | `chapters/NN_<name>.md` (filenames from brief section 7) |
| Profiles | `profiles/sectors/<tech_slug>.md`, `profiles/instruments/<instrument_id>.md`, `profiles/institutions/<inst_id>.md` |
| Figures | Write them with `R$save(spec, part)`, which produces `figures/<part>/FIG-XNN.png/.svg`, `figure_data/FIG-XNN.csv` and `figures/_meta/FIG-XNN.json` |
| Analytical tables | `tables/<chapter>_<name>.csv`. Every table needs an entry in your chapter brief giving its columns and source. |
| Registry fragments | `hb_write_fragment(df, "facts" / "evidence" / "sources", owner, P)` writes `registries/fragments/<owner>_*.csv` |
| Generation code | One script per producer in `scripts/` (numbers below). Keep pure helpers in `R/handbook/hb_<owner>.R`. |

Use `scripts/utils/handbook_io.R` for paths, rendering and fragments, and `R/handbook/hb_style.R` for palette,
ordering, `hb_figure()`, `hb_rows()` and the column sets. Do not edit those two files. If you need something extra,
put it in your own `R/handbook/hb_<owner>.R`. Repo rules: functions in `R/` are pure (no IO), IO happens only in
`scripts/`, there are no hard-coded absolute paths (locate external checkouts through environment variables), and
there are no secrets.

Rscript is at `C:/Users/LCarey/AppData/Local/Programs/R/R-4.4.1/bin/Rscript.exe`. It is not on PATH. When reading a
YAML integer above 2^31, use `yaml::read_yaml(..., handlers = list(int = as.numeric))`. On records, use
`x[["field"]]`, never `x$field`, because `$` matches partial names. Do not run `git stash`, commit or push. Edit only
files you own.

## Identifier blocks (each producer uses only its own block)

| Owner (`owner`) | Chapters | FACT | EVID | SRC | Script |
|---|---|---|---|---|---|
| `sectors` | 1, 4 | FACT-1000-1999 | EVID-1000-1099 | SRC-1000-1999 | `scripts/75_handbook_sector_exhibits.R` |
| `profiles` | 3 | FACT-2000-2999 | EVID-1100-1199 | SRC-2000-2999 | `scripts/81_handbook_sector_profiles.R` |
| `tools` | 5, 7, 8 | FACT-3000-3999 | EVID-3000-3099 | SRC-3000-3999 | `scripts/76_handbook_tool_exhibits.R` |
| `institutions` | 10, 11, 12, 13 | FACT-4000-4999 | EVID-4000-4999 | SRC-4000-4999 | `scripts/77_handbook_institution_exhibits.R` |
| `evidence` | 2, 6, 9 | FACT-5000-5999 | EVID-5000-6999 | SRC-5000-6999 | `scripts/78_handbook_evidence_exhibits.R` |
| `synthesis` | overview, 14, 15 | FACT-7000-7999 | (none) | SRC-7000-7999 | (none) |

IDs are four digits, for example `FACT-1004`. Exhibit IDs are fixed by the brief (`FIG-S01` to `FIG-S12`, `FIG-T01`
to `FIG-T14`, `FIG-I01` to `FIG-I12`). Use a letter suffix such as `FIG-S05a` for multi-panel sets, and the next free
number for additional exhibits (`FIG-S13`, `FIG-T15`, `FIG-I13`, and so on). Sources that come from the Evidence Base
or the Atlas also carry their native ids in `notes` (study id, Atlas `source_id`). Assembly (scripts/79) dedupes
sources by URL or title across owners, so register the sources you cite and do not try to coordinate across owners.

## Exhibit ownership

- `sectors`: S01-S07, S09, S10, S12 (S12 is built from Evidence Base findings on learning, spillovers and resilience
  that `evidence` also covers; take them from `data/evidence_base`).
- `profiles`: S08, S11 (fact sheets, one per technology, as `FIG-S11a`, `FIG-S11b`, and so on), plus the 11
  technology profiles and a critical-minerals profile.
- `tools`: T01-T08, T13, I10.
- `institutions`: I01-I09, I11, I12.
- `evidence`: T09-T12, T14.

## Rules that matter most (from the brief)

1. **Facts only.** Do not use Secure/Preserve/Catch Up/Partner/Compete/Deploy postures, Yards & Fences,
   opportunity/security/strategic-need composite scores, competitive-position scores, IPS strength or intensity
   scores, deployment priorities, portfolio results or recommendations. Use the **underlying indicators** (shares,
   values, volumes, counts, dollars).
2. **Fiscal measures are never added together.** Authorization, budget authority/appropriation, obligation, outlay,
   tax expenditure, loan face value and loan subsidy cost are each reported separately, with the measure named in the
   title or axis.
3. **Missing is not zero.** Draw missing values as `HB_MISSING_FILL` with the label "n/a", and say so in the note.
4. **Keep coverage bases separate** (Atlas v0.2): formal eligibility, explicit targeting, observed use, indirect
   enabling and potential applicability.
5. **Separate evidence types:** causal, descriptive, structural model, historical case, audit finding. Do not pool
   effects and do not count positive versus negative findings.
6. **Verification status is honest.** Repository computations are `repository_computed`, and the status of their
   input still applies. Evidence Base findings keep their own status (`ai_source_checked` at best). Nothing is
   `researcher_verified` unless a record says so.
7. **A primary source is required where one exists.** Cite the underlying source (URL plus page, table or section)
   and also name the NEIS dataset or method. "AIB Explorer" alone is not a citation.
8. **Every exhibit answers one factual question** (`question` field). If the data cannot answer it, save the spec
   with `status = "unavailable"` and `plot = NULL`, and explain why in `caveats`. Use `"partial"` when coverage is
   incomplete. Do not build a proxy without stating the justification.
9. **Vocabulary follows the AIB Explorer:** 11 technologies (`HB_TECH_ORDER`) and six stages (`HB_STAGE_ORDER`,
   labels `HB_STAGE_LABEL`). Critical minerals are the Extraction and Refining stages, plus the dedicated
   critical-minerals tables.
10. **Do not silently resolve discrepancies** between modules. Record them in your brief's caveats and in your
    returned `discrepancies` list.

## Chapter brief template (brief section 5)

```
# Chapter N. Title
_Snapshot 2026-12-14 · producer <owner> · status: ready for drafting | partial | not ready_
## Chapter scope            (factual questions, definitions)
## Key facts                (table: Fact ID | Statement | Value | Unit | Geography | Period | Source (SRC id) | Location | Dataset / record | Status | Caveats)
## Empirical research       (per finding: EVID id, study + full reference, question, intervention, country/sector/period,
                             method + evidence type, finding, estimate, outcome, limitations, contradictory, page/table)
## Exhibits                 (FIG id, file, question answered, status)
## Relevant patterns        (descriptive only)
## Caveats and outstanding questions
```

Keep each brief self-contained for an author who has never seen the repository. Keep it compact: the detail belongs
in tables and profiles, which the brief links to.
