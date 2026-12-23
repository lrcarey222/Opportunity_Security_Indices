# NEIS integration, step 1: read the AIB Explorer, Capability Space, Institutional Atlas and PAM inputs, check that shared
# identifiers resolve, and write the links the portfolio model consumes.
# Reads   the files listed in config/neis_integration/module.yml (never a PAM result, never a feedback file)
# Writes  outputs/neis_integration/usa_batteries/links/: capability_links, requirement_links, us_base, project_links, instrument_links, money,
#         supply_ladder (all .csv) and manifest.json (hash and vintage of every input)
# Usage   Rscript scripts/neis_integration/01_build_links.R
fa <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]); source(file.path(dirname(fa), "_common.R")); ni_source_all()

module <- ni_yaml(ni_cfg("module.yml")); auth <- ni_csv(ni_cfg("authoritative_sources.csv")); src <- ni_source_files(module); P <- function(k) ni_path(src[[k]])
chain <- ni_yaml(P("chain")); ins <- ni_yaml(P("instruments"))
brief <- ni_json(P("aib_brief")); posture <- ni_json(P("aib_posture")); atlas <- ni_json(P("atlas_export")); acts <- ni_activities(module)
bc <- ni_yaml(P("pam_config")); gp <- ni_yaml(P("pam_graphite"))
partners <- ni_csv(P("aib_partners")); partners$iso3 <- ifelse(partners$Country == "United States", "USA", NA)
nodes <- names(ni_yaml(ni_path("config/aib_node_functions.yml"))$nodes)
pam_ids <- c("US_LI_CHEM", "US_PCAM", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_CELLS_NMC", "US_CELLS_LFP")

probs <- ni_bind(ni_check_edges(module), ni_check_sources(auth, module), ni_check_release(brief, posture),
                 ni_check_chain(chain, pam_ids, brief, names(acts), nodes, c(names(bc$plants), names(gp$plants))))
if (nrow(probs)) { print(probs, row.names = FALSE); stop("the integration contract does not hold") }

cl <- ni_capability_links(chain, brief, partners); ni_write(cl, ni_out("links", "capability_links.csv"))
rq <- ni_requirement_links(chain, acts); ni_write(rq, ni_out("links", "requirement_links.csv"))
ub <- ni_us_base(chain, ni_csv(P("pam_pipeline")), ni_csv(P("cap_cells"))); ni_write(ub, ni_out("links", "us_base.csv"))
pt <- ni_csv(P("cap_patents")); if (!all(pt$pam_capability %in% pam_ids)) stop("unknown step in the patent file")
pl <- ni_project_links(chain, ni_csv(P("pam_pipeline")), ni_csv(P("cap_cells"))); ni_write(pl, ni_out("links", "project_links.csv"))
il <- ni_instrument_links(ins, atlas); ni_write(il, ni_out("links", "instrument_links.csv"))
mo <- ni_money(ni_csv(P("atlas_money")), ins); ni_write(mo, ni_out("links", "money.csv"))
gt <- ni_csv(P("graphite_trade")); gt <- data.frame(iso3 = gt$partner_iso, cmd_code = gt$cmd_code, tonnes = gt$tonnes, usd = gt$usd, partner = gt$partner_class == "partner"); gt <- gt[gt$cmd_code != "all", ]
sl <- ni_supply_ladder(ni_csv(P("supply_ladder")), gt, ni_csv(P("graphite_world"))); ni_write(sl, ni_out("links", "supply_ladder.csv"))

vint <- function(k) { s <- module$sources[[k]]; if (is.null(s)) return(ni_git("log", "-1", "--format=%cI", "--", shQuote(src[[k]]))); j <- s$vintage$json
  if (!is.null(j)) { x <- ni_json(P(k)); for (q in strsplit(j, ".", fixed = TRUE)[[1]]) x <- x[[q]]; x } else ni_or(ni_git("log", "-1", "--format=%cI", "--", shQuote(src[[k]])), "uncommitted") }
h <- lapply(names(src), function(k) ni_md5(P(k))); names(h) <- names(src)
run_id <- { tf <- tempfile(); writeLines(paste(names(h), unlist(h)), tf); paste0("ni-", substr(ni_md5(tf), 1, 12)) }
man <- list(schema = module$link_schema, contract_version = module$contract_version, status = module$status, inputs_id = run_id,
            inputs = lapply(names(src), function(k) list(id = k, module = ni_or(module$sources[[k]]$module, "integration"), path = src[[k]], vintage = vint(k), md5 = h[[k]])))
writeLines(jsonlite::toJSON(man, auto_unbox = TRUE, pretty = TRUE), ni_out("links", "manifest.json"), useBytes = TRUE)

print(cl[, c("pam_capability", "aib_stage", "aib_choice", "need", "allied_supply_status", "allied_capacity_world_share", "allied_supply_reading")], row.names = FALSE)
print(ub[, 1:11], row.names = FALSE); print(il[, c("pam_kind", "pam_status", "legal_finding", "last_signing_year", "contract_years_max", "loan_share_max")], row.names = FALSE)
print(sl[sl$pam_capability == "US_GRAPHITE", c("rung", "value_2035", "status")], row.names = FALSE); cat("inputs", run_id, "\n")
