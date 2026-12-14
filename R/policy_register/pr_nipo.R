# Policy register: turning GTA NIPO entries into policies. Pure (no IO); the build is scripts/59_build_policy_register.R
# and the method note docs/policy_register.md.
#
# NIPO lists one row per intervention, so one announced policy can appear many times (per-country tariff rates, each
# Tariff Concession Order, each EIB on-lending deal). Each entry gets a grouping, then a Policy Name:
#   1. the first matching rule in data/reference/policy_register/nipo_policy_families.csv;
#   2. trade-defence cases: provisional, definitive and initiation entries on the same product are one case, and
#      Section 232 investigations are one policy per product;
#   3. otherwise the NIPO state act (one announcement), named by its title without the country prefix or dates.
# nipo_policy_names.csv maps each grouping to a short Policy Name (two groupings given the same name and scope merge);
# nipo_policy_novelty.csv marks policies that change or continue an existing one (everything else is new).
#
#   pr_prep_nipo(d, start, as_of)          -> advanced-economy entries announced from `start`, one row per Entry ID,
#                                             with implementer, bucket, energy flag and status
#   pr_group_nipo(u, families)             -> adds group_scope, group_raw, group_basis
#   pr_name_nipo(u, names)                 -> adds policy_name, policy_scope, name_reviewed, policy_key
#   pr_statement_scope(u)                  -> TRUE for the statement's policy set (energy/clean-tech/minerals flag,
#                                             not sanctions, not liberalising, not firm-specific)
#   pr_novelty(scope, name, novelty)       -> data frame of novelty and note

PR_EU27 <- c("Germany", "Italy", "France", "Spain", "Poland", "Netherlands", "Sweden", "Finland", "Denmark", "Austria",
             "Portugal", "Belgium", "Greece", "Czechia", "Romania", "Hungary", "Slovakia", "Lithuania", "Ireland",
             "Estonia", "Latvia", "Slovenia", "Bulgaria", "Luxembourg", "Cyprus", "Malta", "Croatia")
PR_OTHERS <- c("United States of America" = "United States", "Canada" = "Canada", "United Kingdom" = "United Kingdom",
               "Japan" = "Japan", "Republic of Korea" = "Korea", "Australia" = "Australia")
PR_PREFIX_MAP <- c("United States of America" = "United States", "United State of America" = "United States",
                   "Republic of Korea" = "Korea", "European Union" = "EU", "EIB" = "EU", "EIF" = "EU")
PR_SECTORS <- c("Sector: Low Carbon Technology", "Sector: Minerals", "Sector: Energy")
PR_MON <- "January|February|March|April|May|June|July|August|September|October|November|December"
PR_DATE <- paste0("(?:\\d{1,2}\\s+)?(?:", PR_MON, ")(?:\\s+\\d{1,2},?)?\\s+\\d{4}|\\d{4}")
PR_REMOVED <- "Removed / expired"

pr_is_true <- function(x) !is.na(x) & toupper(as.character(x)) == "TRUE"

# Dates arrive as Date, POSIXct, Excel serials or text depending on how the workbook was read.
pr_as_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))
  x <- as.character(x)
  out <- as.Date(substr(x, 1, 10), format = "%Y-%m-%d")
  serial <- is.na(out) & grepl("^[0-9]+(\\.0+)?$", x)
  out[serial] <- as.Date(as.numeric(x[serial]), origin = "1899-12-30")
  out
}

# The implementer named in a NIPO title prefix ("Canada (Ontario): ..." -> "Canada"). NIPO repeats an entry once per
# implementing jurisdiction (EIB deals, joint schemes), so the row kept after de-duplication can carry an arbitrary
# member state; the title names the real implementer.
pr_title_implementer <- function(title, fallback) {
  m <- regmatches(title, regexec("^([^:]{1,120}):", title, perl = TRUE))
  vapply(seq_along(title), function(i) {
    if (length(m[[i]]) < 2) return(fallback[i])
    p <- trimws(gsub("\\s*\\([^)]*\\)", "", m[[i]][2], perl = TRUE))
    if (p %in% names(PR_PREFIX_MAP)) unname(PR_PREFIX_MAP[p]) else p
  }, character(1))
}

pr_title_body <- function(title) sub("^[^:]{1,80}:\\s*", "", as.character(title), perl = TRUE)

# A NIPO title without the country prefix and trailing date stamps.
pr_strip_title <- function(title) {
  t <- trimws(pr_title_body(title))
  t <- sub(paste0("\\s*\\((?:", PR_DATE, ")(?:,? [^)]*)?\\)\\s*$"), "", t, perl = TRUE)
  t <- sub(paste0("\\s+(?:published on|effective|from)\\s+(?:", PR_DATE, ")\\s*$"), "", t, perl = TRUE)
  trimws(t)
}

pr_bucket <- function(u) {
  ty <- as.character(u[["GTA Intervention Type"]])
  lib <- u[["Initial Assessment (Change Relative to 1 Jan 2009)"]] %in% "Liberalising"
  fin <- c("State loan", "Trade finance", "Equity stake", "Financial assistance in foreign market", "Lending support",
           "Loan guarantee", "Financial investment support", "Debt purchase", "Controls on credit operations",
           "Interest payment subsidy")
  grant <- c("Financial grant", "State aid, unspecified", "Tax or social insurance relief", "Production subsidy",
             "Price stabilisation", "In-kind grant", "State aid, nes", "Other export incentive", "Import incentive")
  td <- c("Anti-dumping", "Anti-subsidy", "Safeguard")
  firm <- u[["Levels of Policy Intervention"]] %in% "Firm-specific"
  b <- rep("Other", nrow(u))
  b[ty %in% grant & !firm] <- "Subsidy programmes (grants, tax credits, schemes)"
  b[ty %in% grant & firm] <- "Subsidy awards to individual firms"
  b[ty %in% fin] <- "Public finance (loans, guarantees, equity, export credit)"
  b[pr_is_true(u[["Is Localisation Policy"]]) | pr_is_true(u[["Is Procurement Policy"]]) |
      startsWith(ty, "Local") | startsWith(ty, "Public procurement")] <- "Local-content and procurement rules"
  b[pr_is_true(u[["Is FDI Policy"]]) | pr_is_true(u[["Is FDI Screening Mechanism"]]) | startsWith(ty, "FDI")] <-
    "Investment screening and FDI rules"
  b[startsWith(ty, "Export") | ty == "Local supply requirement for exports"] <- "Export controls and restrictions"
  b[ty %in% td] <- "Trade defence (anti-dumping, countervailing)"
  b[(pr_is_true(u[["Is Import Policy"]]) | startsWith(ty, "Import")) & !(ty %in% td)] <- "Tariffs and import restrictions"
  b[pr_is_true(u[["Is Sanction"]])] <- "Sanctions (mostly Russia, Iran)"
  b[lib] <- "Liberalising (tariff cuts, mostly AUS concession orders)"
  b
}

pr_status <- function(u, as_of) {
  imp <- pr_as_date(u[["Implementation Date"]]); rem <- pr_as_date(u[["Removal Date"]])
  s <- rep("Announced, not yet implemented", nrow(u))
  s[!is.na(imp) & imp <= as_of] <- "In force"
  s[!is.na(imp) & imp > as_of] <- "Implementation scheduled"
  s[s == "In force" & !is.na(rem) & rem > as_of] <- "In force (end date set)"
  s[!is.na(rem) & rem <= as_of] <- PR_REMOVED
  s
}

pr_prep_nipo <- function(d, start = as.Date("2025-01-01"), as_of = Sys.Date()) {
  ann <- pr_as_date(d[["Announcement Date"]])
  keep <- d[["Implementing Jurisdiction"]] %in% c(PR_EU27, names(PR_OTHERS)) & !is.na(ann) & ann >= start
  w <- d[keep, , drop = FALSE]
  impl <- as.character(w[["Implementing Jurisdiction"]])
  impl[impl %in% names(PR_OTHERS)] <- unname(PR_OTHERS[impl[impl %in% names(PR_OTHERS)]])
  impl[w[["Level of Government Implementation"]] %in% "Supra-national"] <- "EU"
  w$impl <- impl
  u <- w[!duplicated(w[["Entry ID"]]), , drop = FALSE]
  u$impl <- pr_title_implementer(as.character(u[["Title"]]), u$impl)
  u$bucket <- pr_bucket(u)
  u$en <- Reduce(`|`, lapply(PR_SECTORS, function(s) pr_is_true(u[[s]])))
  u$status <- pr_status(u, as_of)
  rownames(u) <- NULL
  u
}

pr_statement_scope <- function(u) {
  u$en & !startsWith(u$bucket, "Sanctions") & !startsWith(u$bucket, "Liberalising") &
    !(u[["Levels of Policy Intervention"]] %in% "Firm-specific")
}

PR_TD <- paste0("^(?:(?:Provisional|Definitive|Initiation(?: and subsequent termination)? of)\\s+)",
                "(?:anti-?dumping|anti-?subsidy|antidumping|countervailing|safeguard)\\s+",
                "(?:duty|investigation|measure)?\\s*(?:on imports of|on|of)?\\s*(?:certain\\s+)?(.+?)",
                "(?:,? as well as .*)?(?:\\s+from\\s+.*)?$")
PR_S232 <- paste0("Section 232 investigation (?:into the national security implications of importing|on imports of)",
                  "\\s+(.+?)(?: and (?:their|its) (?:parts|components|derivative products).*)?$")

pr_group_nipo <- function(u, families) {
  fam <- families
  fam$shared <- toupper(trimws(fam$shared)) == "Y"
  n <- nrow(u)
  scope <- character(n); raw <- character(n); basis <- character(n)
  body <- pr_title_body(u[["Title"]])
  for (i in seq_len(n)) {
    impl <- u$impl[i]; b <- body[i]; hit <- FALSE
    for (k in seq_len(nrow(fam))) {
      ir <- fam$implementer_regex[k]
      if ((is.na(ir) || ir == "" || grepl(ir, impl, perl = TRUE)) && grepl(fam$title_regex[k], b, perl = TRUE, ignore.case = TRUE)) {
        scope[i] <- if (fam$shared[k]) "(shared)" else impl; raw[i] <- fam$policy_name[k]; basis[i] <- "family rule"
        hit <- TRUE; break
      }
    }
    if (hit) next
    m <- regmatches(b, regexec(PR_TD, b, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(m) == 2) {
      prod <- sub("\\.$", "", trimws(gsub("\\s+", " ", m[2])))
      prod <- sub("\\s+and (?:parts|subassemblies) thereof$", "", prod, perl = TRUE)
      scope[i] <- impl; raw[i] <- paste("Trade defence case -", prod); basis[i] <- "trade-defence case"; next
    }
    m <- regmatches(b, regexec(PR_S232, b, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(m) == 2) {
      scope[i] <- impl; raw[i] <- paste("Section 232 -", gsub("^[ ,.]+|[ ,.]+$", "", trimws(m[2])))
      basis[i] <- "Section 232 investigation"; next
    }
    scope[i] <- impl; raw[i] <- pr_strip_title(u[["Title"]][i]); basis[i] <- "state act title"
  }
  u$group_scope <- scope; u$group_raw <- raw; u$group_basis <- basis
  u
}

PR_MONEY <- "(?:AUD|CAD|DKK|EUR|GBP|JPY|KRW|USD|KWR)\\s*[\\d.,']+\\s*(?:billion|million|trillion|bn|m)?\\s*"

# Short name for a grouping not yet in nipo_policy_names.csv: amounts and announcement verbs dropped.
pr_fallback_name <- function(raw) {
  n <- gsub(PR_MONEY, "", raw, perl = TRUE)
  n <- sub(paste0("^(?:The )?(?:new )?(?:U\\.S\\. |US )?(?:Government|Administration|Commission|Ministry \\w+|Department of \\w+)",
                  "\\s+(?:announces|launches|proposes|unveils|presents|publishes|introduces|adopts|establishes|provides|",
                  "allocates|enacts|issues|opens)\\s+(?:its |the |a |an )?"), "", n, perl = TRUE, ignore.case = TRUE)
  n <- sub("^(?:Launch|Establishment|Introduction|Allocation) of (?:the |a |an )?(?:new )?", "", n, perl = TRUE, ignore.case = TRUE)
  n <- sub("\\s+to (?:support|boost|strengthen|accelerate|promote|expand|enhance) .*$", "", n, perl = TRUE)
  n <- gsub("^[ ,.]+|[ ,.]+$", "", gsub("\\s{2,}", " ", n))
  paste0(toupper(substr(n, 1, 1)), substr(n, 2, nchar(n)))
}

pr_name_nipo <- function(u, names) {
  key <- paste(names$implementer, names$grouping_name, sep = "\r")
  hit <- match(paste(u$group_scope, u$group_raw, sep = "\r"), key)
  reviewed <- !is.na(hit)
  u$policy_name <- ifelse(reviewed, trimws(names$policy_name[hit]), pr_fallback_name(u$group_raw))
  sc <- ifelse(reviewed, trimws(names$scope[hit]), "")
  u$policy_scope <- ifelse(reviewed & !is.na(sc) & sc != "", sc, u$group_scope)
  u$name_reviewed <- ifelse(reviewed, "Yes", "No (automatic)")
  u$policy_key <- paste(u$policy_scope, u$policy_name, sep = " | ")
  u
}

pr_novelty <- function(scope, name, novelty) {
  hit <- match(paste(scope, name, sep = "\r"), paste(novelty$implementer, novelty$policy_name, sep = "\r"))
  data.frame(novelty = ifelse(is.na(hit), "New policy", novelty$novelty[hit]),
             novelty_note = ifelse(is.na(hit), "", novelty$note[hit]), stringsAsFactors = FALSE)
}
