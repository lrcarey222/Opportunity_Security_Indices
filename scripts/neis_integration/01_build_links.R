# NEIS integration, step 1: read the AIB Explorer, Capability Space, Institutional Atlas and PAM inputs, check that shared
# identifiers resolve, and write the links the portfolio model consumes.
# Reads   the files listed in config/neis_integration/module.yml (never a PAM result, never a feedback file)
# Writes  outputs/neis_integration/usa_batteries/links/: capability_links, requirement_links, us_base, project_links, instrument_links, money,
#         supply_ladder (all .csv) and manifest.json (hash and vintage of every input)
# Usage   Rscript scripts/neis_integration/01_build_links.R
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()

module <- ni_yaml(ni_cfg("module.yml")); src <- ni_source_files(module); P <- function(k) ni_path(src[[k]])
lk <- ni_build_links(module); for (k in names(lk)) ni_write(lk[[k]], ni_out("links", paste0(k, ".csv")))
cl <- lk$capability_links; ub <- lk$us_base; il <- lk$instrument_links; sl <- lk$supply_ladder

vint <- function(k) { s <- module$sources[[k]]; if (is.null(s)) return(ni_git("log", "-1", "--format=%cI", "--", shQuote(src[[k]]))); j <- s$vintage$json
  if (!is.null(j)) { x <- ni_json(P(k)); for (q in strsplit(j, ".", fixed = TRUE)[[1]]) x <- x[[q]]; x } else ni_or(ni_git("log", "-1", "--format=%cI", "--", shQuote(src[[k]])), "uncommitted") }
h <- lapply(names(src), function(k) ni_md5(P(k))); names(h) <- names(src)
run_id <- { tf <- tempfile(); writeLines(paste(names(h), unlist(h)), tf); paste0("ni-", substr(ni_md5(tf), 1, 12)) }
man <- list(schema = module$link_schema, contract_version = module$contract_version, status = module$status, inputs_id = run_id,
            inputs = lapply(names(src), function(k) list(id = k, module = ni_or(module$sources[[k]]$module, "integration"), path = src[[k]], vintage = vint(k), md5 = ni_tag(h[[k]]))),
            tables = ni_table_hashes(ni_out("links"), paste0(names(lk), ".csv")))
writeLines(jsonlite::toJSON(man, auto_unbox = TRUE, pretty = TRUE), ni_out("links", "manifest.json"), useBytes = TRUE)

print(cl[, c("pam_capability", "aib_stage", "aib_choice", "need", "allied_supply_status", "allied_capacity_world_share", "allied_supply_reading")], row.names = FALSE)
print(ub[, 1:11], row.names = FALSE); print(il[, c("pam_kind", "pam_status", "legal_finding", "power_end", "money_end", "last_signing_year", "contract_years_max", "loan_share_max")], row.names = FALSE)
print(sl[sl$pam_capability == "US_GRAPHITE", c("rung", "value_2035", "status")], row.names = FALSE); cat("inputs", run_id, "\n")
