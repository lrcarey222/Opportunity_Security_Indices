# Industrial Policy Strength: write the evidence-layer snapshot from a built NEIS Industrial Policy Evidence Base.
#
# The Evidence Base lives on its own branch (feat/industrial-policy-evidence-base). Build it at a known commit (scripts/50
# there), then point this script at that checkout. It writes:
#   data/reference/industrial_policy/evidence/evidence_support.csv  instrument x constraint evidence (ips_evidence_snapshot)
#   data/reference/industrial_policy/evidence/evidence_meta.yml     the Evidence Base commit, corpus counts, caveats
# The snapshot is reported beside policy strength, never multiplied into it (methodology 0.10.0, section 10).
#
# usage:
#   OPSI_EB_ROOT=<evidence base checkout, built> OPSI_EB_COMMIT=<sha> Rscript scripts/utils/ips_evidence_snapshot.R

local({
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else "scripts/utils"
  repo_root <<- normalizePath(file.path(here, "..", ".."), winslash = "/")
})
eb <- Sys.getenv("OPSI_EB_ROOT")
if (!nzchar(eb) || !dir.exists(eb)) stop("Set OPSI_EB_ROOT to a built Evidence Base checkout.", call. = FALSE)
commit <- Sys.getenv("OPSI_EB_COMMIT", "unknown")
source(file.path(repo_root, "R", "industrial_policy", "ips_evidence.R"))

rd <- function(p) utils::read.csv(p, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE, encoding = "UTF-8")
tdir <- file.path(eb, "outputs", "evidence_base", "tables")
need <- c("findings", "policy_case_instruments", "policy_case_barriers", "policy_cases")
miss <- need[!file.exists(file.path(tdir, paste0(need, ".csv")))]
if (length(miss)) stop("Evidence Base tables missing (run its scripts/50 first): ", paste(miss, collapse = ", "), call. = FALSE)
tables <- setNames(lapply(need, function(n) rd(file.path(tdir, paste0(n, ".csv")))), need)
cw <- file.path(eb, "config", "evidence_base")
xw <- list(instruments = rd(file.path(cw, "instrument_crosswalk.csv")), barriers = rd(file.path(cw, "barrier_crosswalk.csv")),
           maturity = rd(file.path(cw, "maturity_phases.csv")))

ev <- ips_evidence_snapshot(tables, xw)
out <- file.path(repo_root, "data", "reference", "industrial_policy", "evidence")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
utils::write.csv(ev, file.path(out, "evidence_support.csv"), row.names = FALSE, na = "")

f <- tables$findings
vs <- table(f$verification_status)
meta <- list(
  source = "NEIS Industrial Policy Evidence Base (branch feat/industrial-policy-evidence-base)",
  evidence_base_commit = commit,
  built = format(Sys.Date()),
  findings_total = nrow(f),
  findings_by_verification = as.list(setNames(as.integer(vs), names(vs))),
  policy_cases = nrow(tables$policy_cases),
  multi_instrument_policy_cases = sum(table(tables$policy_case_instruments$policy_case_id) > 1),
  rows = nrow(ev),
  pooled_mappings = c("exact", "narrower"),
  never_pooled = c("trade_liberalization"),
  caveats = c(
    "AI-provisional: no finding is researcher-verified.",
    "Counted findings are draft_extraction or above (the Evidence Base synthesis threshold); abstract-only findings are excluded.",
    "category_all files every finding of a multi-instrument policy case under every instrument on it (package-level evidence).",
    "category_attributable keeps single-instrument policy cases only.",
    "A barrier cell records the barrier the case was tagged as addressing, not a test that the barrier existed or was removed.",
    "A category describes the corpus, not the instrument. Absence of evidence is absence from a purposive corpus.",
    "No value here enters a strength score."))
yaml::write_yaml(meta, file.path(out, "evidence_meta.yml"))
cat(sprintf("Wrote %d rows to %s (Evidence Base %s)\n", nrow(ev), out, substr(commit, 1, 8)))
