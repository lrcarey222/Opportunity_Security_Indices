# Industrial Capability Space: patent fields for the auto spillover tests. Pure helpers (no IO).
# Implements the "Definitions" table of docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md (frozen): every US
# utility patent belongs to at most one field, by its primary CPC code (the lowest-sequence INVENTIONAL code of
# PatentsView g_cpc_current). One rule table drives both the R matcher and the DuckDB SQL builders, so the two
# cannot drift apart. A rule is a set of CPC prefixes to include and a set to exclude; symbols are written as in
# PatentsView ("H02J3/28", no spaces), and a main group ends in "/" so that "B60K1/" never matches "B60K11/".
#
# Conventions that the plan leaves open, fixed here before any result was computed:
#   - Ranges such as "H02J 3/28 to 3/32" follow CPC order, where the digits after the slash are read as decimals:
#     3/28 to 3/32 therefore includes the subdivisions of 3/32 (3/322) but not 3/34 or 3/33.
#   - A symbol that two rows of the table would claim goes to the target (only H02J 15/, which is both a storage
#     code and, read literally, part of "H02 (not H02J 3/ or 7/)").
#   - A patent with no inventional code has no primary code and no field (CS_PF_NO_PRIMARY). Its additional codes
#     are never promoted. It is kept apart from "other" (a primary code outside every field).

CS_PF_OTHER <- "other"
CS_PF_NO_PRIMARY <- "no_primary_cpc"

# Auto (conventional) prefixes; B60K 1/ (electric propulsion units) and 6/ (hybrids) are cut out by `exclude`.
.cs_pf_autos <- c("B60G", "B60J", "B60K", "B60N", "B60R", "B60T", "B60W", "B62D", "F01L", "F01N",
                  "F02B", "F02D", "F02F", "F02M", "F02N", "F02P", "F16H")

# The plan's field table, one row per field. Row order is the order of assignment (targets first).
cs_pf_fields <- function() {
  rows <- list(
    list("batteries", "target", "Batteries", "H01M", "H01M8/"),
    list("grid_storage", "target", "Stationary and grid storage",
         c("H02J3/28", "H02J3/29", "H02J3/30", "H02J3/31", "H02J3/32", "H02J7/34", "H02J7/35", "H02J15/"), character()),
    list("robotics", "target", "Robotics", "B25J", character()),
    list("defense", "target", "Defense", c("F41", "F42", "B63G"), character()),
    list("autos", "tested_origin", "Autos (conventional)", .cs_pf_autos, c("B60K1/", "B60K6/")),
    list("aerospace", "comparison_origin", "Aerospace", "B64", character()),
    list("metalworking_machinery", "comparison_origin", "Metalworking and industrial machinery",
         c("B21", "B22", "B23", "B24", "B29", "B30", "B65G"), character()),
    list("electrical_equipment", "comparison_origin", "Electrical equipment",
         c("H01B", "H01F", "H01H", "H01R", "H02"), c("H02J3/", "H02J7/")),
    list("semiconductors", "comparison_origin", "Semiconductors", c("H01L", "H10"), character()),
    list("computing", "comparison_origin", "Computing", "G06", character()),
    list("chemicals_polymers", "comparison_origin", "Chemicals and polymers", c("C07", "C08", "C09"), character()),
    list("medical_devices", "comparison_origin", "Medical devices", c("A61B", "A61F", "A61M"), character()),
    list("pharmaceuticals", "unrelated_check", "Pharmaceuticals", c("A61K", "A61P"), character()),
    list("food", "unrelated_check", "Food", "A23", character()))
  out <- data.frame(field = vapply(rows, `[[`, "", 1), role = vapply(rows, `[[`, "", 2),
                    label = vapply(rows, `[[`, "", 3), stringsAsFactors = FALSE)
  out$include <- lapply(rows, `[[`, 4)
  out$exclude <- lapply(rows, `[[`, 5)
  out
}

# The plan's "Outside autos" vehicle codes, matched in ANY CPC position, inventional or additional:
# the auto codes above plus B60L, B60K 1/, B60K 6/, Y02T 10/ and Y02T 90/ (so all of B60K).
cs_pf_vehicle_prefixes <- function() c(.cs_pf_autos, "B60L", "Y02T10/", "Y02T90/")

# Every symbol of the plan's definitions (as a prefix), with the place it is used, for checking against the CPC titles.
cs_pf_symbols <- function() {
  f <- cs_pf_fields()
  one <- function(use, field, x) if (length(x)) data.frame(use = use, field = field, prefix = x, stringsAsFactors = FALSE)
  out <- do.call(rbind, c(
    lapply(seq_len(nrow(f)), function(i) one("field_include", f$field[i], f$include[[i]])),
    lapply(seq_len(nrow(f)), function(i) one("field_exclude", f$field[i], f$exclude[[i]])),
    list(one("any_vehicle", "any_vehicle", setdiff(cs_pf_vehicle_prefixes(), .cs_pf_autos)))))
  rownames(out) <- NULL
  out
}

.cs_pf_starts <- function(x, prefixes) {
  hit <- rep(FALSE, length(x))
  for (p in prefixes) hit <- hit | (!is.na(x) & startsWith(x, p))
  hit
}

# Field of a primary CPC symbol; NA (no primary code) -> CS_PF_NO_PRIMARY.
cs_pf_assign <- function(primary_cpc) {
  x <- as.character(primary_cpc)
  f <- cs_pf_fields()
  out <- ifelse(is.na(x), CS_PF_NO_PRIMARY, CS_PF_OTHER)
  for (i in rev(seq_len(nrow(f)))) out[.cs_pf_starts(x, f$include[[i]]) & !.cs_pf_starts(x, f$exclude[[i]])] <- f$field[i]
  out
}

# TRUE where a CPC symbol is one of the plan's vehicle codes.
cs_pf_is_vehicle <- function(cpc) .cs_pf_starts(as.character(cpc), cs_pf_vehicle_prefixes())

# --- DuckDB SQL builders ----------------------------------------------------------------------------------

.cs_pf_sql_str <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
.cs_pf_sql_starts <- function(col, prefixes) paste0("(", paste(sprintf("starts_with(%s, %s)", col, .cs_pf_sql_str(prefixes)), collapse = " OR "), ")")

# CASE expression giving the field of the primary code in column `col`.
cs_pf_sql_field <- function(col = "primary_cpc") {
  f <- cs_pf_fields()
  w <- vapply(seq_len(nrow(f)), function(i) {
    ex <- if (length(f$exclude[[i]])) paste0(" AND NOT ", .cs_pf_sql_starts(col, f$exclude[[i]])) else ""
    sprintf("WHEN %s%s THEN %s", .cs_pf_sql_starts(col, f$include[[i]]), ex, .cs_pf_sql_str(f$field[i]))
  }, "")
  paste0("CASE WHEN ", col, " IS NULL THEN ", .cs_pf_sql_str(CS_PF_NO_PRIMARY), "\n  ",
         paste(w, collapse = "\n  "), "\n  ELSE ", .cs_pf_sql_str(CS_PF_OTHER), " END")
}

cs_pf_sql_vehicle <- function(col = "cpc_group") .cs_pf_sql_starts(col, cs_pf_vehicle_prefixes())

# Year of a 'YYYY-MM-DD' string; years outside [min_year, max_expr] become NULL (PatentsView carries typos such
# as '1074-08-14'). Never repaired.
cs_pf_sql_year <- function(col, min_year = 1900L, max_expr = "2100") {
  y <- sprintf("TRY_CAST(substr(%s, 1, 4) AS INTEGER)", col)
  sprintf("CASE WHEN %s BETWEEN %d AND %s THEN CAST(%s AS SMALLINT) END", y, as.integer(min_year), max_expr, y)
}

# One row per patent from the CPC rows: primary (lowest-sequence inventional) code, number of codes, vehicle flag.
# Ties on the sequence are broken by the symbol so the result does not depend on row order.
# `cpc` needs patent_id, cpc_sequence (integer), cpc_group, cpc_type.
cs_pf_sql_cpc_by_patent <- function(cpc) {
  paste0("SELECT patent_id,\n",
         "  min({'s': cpc_sequence, 'g': cpc_group}) FILTER (WHERE cpc_type = 'inventional').g AS primary_cpc,\n",
         "  CAST(count(*) AS INTEGER) AS n_cpc,\n",
         "  CAST(count(*) FILTER (WHERE cpc_type = 'inventional') AS INTEGER) AS n_cpc_inventional,\n",
         "  bool_or(", cs_pf_sql_vehicle("cpc_group"), ") AS any_vehicle\n",
         "FROM ", cpc, " GROUP BY patent_id")
}

# The patents table. `pat`: patent_id, grant_date (string), n_claims; `app`: patent_id, filing_date (string);
# `cpc1`: output of cs_pf_sql_cpc_by_patent(). A patent without any CPC row has any_vehicle NULL (unknown), not
# FALSE; cpc_status says why a primary code is missing.
cs_pf_sql_patents <- function(pat, app, cpc1) {
  paste0("WITH j AS (SELECT p.patent_id, p.grant_date, p.n_claims, a.filing_date, c.primary_cpc, c.n_cpc,\n",
         "    c.n_cpc_inventional, c.any_vehicle, ", cs_pf_sql_year("p.grant_date"), " AS grant_year\n",
         "  FROM ", pat, " p LEFT JOIN ", app, " a USING (patent_id) LEFT JOIN ", cpc1, " c USING (patent_id))\n",
         "SELECT patent_id, TRY_CAST(grant_date AS DATE) AS grant_date, grant_year,\n  ",
         cs_pf_sql_year("filing_date", 1900L, "grant_year"), " AS filing_year,\n",
         "  n_claims, primary_cpc, substr(primary_cpc, 1, 4) AS primary_subclass,\n  ",
         cs_pf_sql_field("primary_cpc"), " AS field,\n",
         "  CASE WHEN n_cpc IS NULL THEN 'no_cpc' WHEN n_cpc_inventional = 0 THEN 'additional_only' ELSE 'primary' END AS cpc_status,\n",
         "  any_vehicle\n",
         "FROM j WHERE grant_year >= 1976")
}

# Organization assignees with a weight: 1 / number of distinct organization assignees on the patent (individual
# co-assignees are not counted). `asg`: patent_id, assignee_id, organization, assignee_type.
cs_pf_sql_firms <- function(asg) {
  paste0("WITH d AS (SELECT patent_id, assignee_id, min(organization) AS organization, min(assignee_type) AS assignee_type\n",
         "  FROM ", asg, " WHERE organization IS NOT NULL AND assignee_id IS NOT NULL GROUP BY patent_id, assignee_id)\n",
         "SELECT patent_id, assignee_id, organization, assignee_type,\n",
         "  CAST(count(*) OVER (PARTITION BY patent_id) AS SMALLINT) AS n_org_assignees,\n",
         "  1.0::DOUBLE / count(*) OVER (PARTITION BY patent_id) AS weight\nFROM d")
}

# Examiner flag from the citation category: NULL where the source gives no category (nearly all citations made by
# patents granted before 2002, and part of 2002).
cs_pf_sql_examiner <- function(col = "citation_category") {
  sprintf("CASE WHEN %s IS NULL THEN NULL ELSE %s = 'cited by examiner' END", col, col)
}

# One row per (citing, cited) pair. The source repeats a small share of pairs; a repeated pair is one citation,
# marked as the examiner's if any of its rows is. `cit`: citing_id, cited_id, citation_category.
cs_pf_sql_citations <- function(cit) {
  ex <- cs_pf_sql_examiner("citation_category")
  paste0("SELECT citing_id, cited_id, CASE WHEN bool_or(", ex, ") THEN 'cited by examiner' ELSE min(citation_category) END AS citation_category,\n",
         "  bool_or(", ex, ") AS by_examiner\nFROM ", cit, " GROUP BY citing_id, cited_id")
}
