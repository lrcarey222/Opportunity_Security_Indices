# US pilot: list the in-force US IEA Policies and Measures (PAMS) records that could bear on the Deployment cells of
# Batteries, Solar and Electric Grid, for the screen in ips_us_pilot_pams_screen.py. A record is a candidate when the PAMS
# keyword tagger (R/categories/policy/iea_policy_index.R) put it on one of those Deployment cells with both technology and
# stage named, or when its text matches a deployment-gateway keyword (the tagger misses some of these).
#
# Inputs (environment): OPSI_PAMS_POLICY_OUTPUTS  policy_outputs.rds (scripts/10 output; component policy_clean)
#                       OPSI_PAMS_CANDIDATES_OUT  output CSV
#                       OPSI_IPS_TECHS            optional; semicolon-separated technologies (default "Batteries;Solar;Electric Grid")
#                       OPSI_IPS_PAMS_COUNTRY     optional; PAMS country name (default "United States"; e.g. "Japan", "Korea")
# Usage: Rscript scripts/utils/ips_us_pilot_pams_extract.R

suppressMessages(library(dplyr))
need <- function(v) { x <- Sys.getenv(v); if (!nzchar(x)) stop(v, " is not set"); x }
po <- readRDS(need("OPSI_PAMS_POLICY_OUTPUTS")); out <- need("OPSI_PAMS_CANDIDATES_OUT")
us <- po$policy_clean %>% filter(country == Sys.getenv("OPSI_IPS_PAMS_COUNTRY", "United States"), status_norm == "In force")
techs <- strsplit(Sys.getenv("OPSI_IPS_TECHS", "Batteries;Solar;Electric Grid"), ";", fixed = TRUE)[[1]]
tagged <- us %>% filter(tech %in% techs, supply_chain == "Deployment", !tech_crosscut, !sc_crosscut) %>%
  group_by(policy_id) %>% summarise(tagged_cells = paste(sort(unique(paste(tech, "Deployment", sep = "|"))), collapse = "; "), .groups = "drop")
gate <- c(interconnection = "interconnect", portfolio_standard = "portfolio standard|renewable energy standard|clean energy standard",
          net_metering = "net metering|net-metering", transmission = "transmission (line|planning|siting|expansion|permit)",
          market_rules = "capacity market|resource adequacy|ancillary service|wholesale market", permitting = "permitting|siting",
          community_solar = "community solar", storage = "energy storage|battery storage")
p <- us %>% distinct(policy_id, .keep_all = TRUE)
txt <- tolower(paste(p$title_text, p$description_text))
p$gateway_keywords <- vapply(seq_len(nrow(p)), function(i) paste(names(gate)[vapply(gate, function(g) grepl(g, txt[i]), logical(1))], collapse = ";"), character(1))
cand <- p %>% left_join(tagged, by = "policy_id") %>% filter(!is.na(tagged_cells) | nzchar(gateway_keywords))
types <- vapply(cand$policyType_list, function(x) paste(names(x), collapse = " "), character(1))
cand$policy_type <- substr(gsub('[][{}"]', "", ifelse(nzchar(types), types, "")), 1, 300)
o <- cand %>% transmute(policy_id, title = title_text, year, jurisdiction = jurisdiction_norm, tagged_cells = ifelse(is.na(tagged_cells), "", tagged_cells),
                        gateway_keywords, policy_type, description = substr(gsub("\\s+", " ", description_text), 1, 600), learn_more = learnMore) %>%
  arrange(desc(year))
utils::write.csv(o, out, row.names = FALSE)
message(nrow(o), " candidates -> ", out)
