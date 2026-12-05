# Global distortive policy interventions in electro-industrial sectors (chart 00e of the trade-fence explainer), from
# the Global Trade Alert New Industrial Policy Observatory (NIPO) export. Pure functions: a raw NIPO table in, entry and
# count tables out (scripts/trade_fence_explainer/05_build_nipo_timeseries.R does the IO).
#
# Unit: one GTA intervention (`Entry ID`). The export repeats an intervention once per implementing jurisdiction (an
# EU-level measure appears under all 27 member states, a European Investment Bank loan under each shareholder), so rows
# are collapsed to entries first. One state act (`State Act ID`) can hold several interventions.
#
# Scope rules were tightened after an independent audit (2026-11-11): matching on a single HS6 code let in whole
# families of unrelated measures (Buy America steel conditions on water and transit grants, Chinese listed-company
# firm-year subsidy rows, aircraft engines, chip programmes, general car support). Those signatures are configurable
# rules (`tfe_nipo_signature()`); a reviewed include-list adds sector-targeted measures the product match misses.

# Instrument families from GTA's own policy flags. GTA sets exactly one of these per intervention, plus an `Is Sanction`
# overlay; a sanction is shown as its own family whatever its instrument (most are 2022+ measures against Russia).
TFE_NIPO_FLAG_FAMILY <- c(
  `Is Subsidy` = "Domestic subsidies",
  `Is Export Incentive` = "Export incentives",
  `Is Import Policy` = "Import tariffs and barriers",
  `Is Trade Defence` = "Trade defence",
  `Is Export Policy` = "Export restrictions",
  `Is Localisation Policy` = "Localisation, procurement and FDI rules",
  `Is Procurement Policy` = "Localisation, procurement and FDI rules",
  `Is FDI Policy` = "Localisation, procurement and FDI rules",
  `Is Other Policy` = "Sanctions and other"
)
TFE_NIPO_FAMILIES <- c("Domestic subsidies", "Export incentives", "Import tariffs and barriers", "Trade defence",
                       "Export restrictions", "Localisation, procurement and FDI rules", "Sanctions and other")

tfe_nipo_bool <- function(v) toupper(trimws(as.character(v))) %in% c("TRUE", "T", "1", "YES")

tfe_nipo_codes <- function(v) {
  v <- ifelse(is.na(v), "", as.character(v))
  lapply(strsplit(v, ",", fixed = TRUE), function(h) { h <- trimws(h); h[nzchar(h)] })
}

# TRUE where every jurisdiction is an EU member; before 2020 GTA lists EU-level measures under 28 members, so the
# United Kingdom counts as a member inside a multi-country set.
tfe_nipo_all_eu <- function(jl, eu_members) {
  vapply(jl, function(j) all(j %in% eu_members) || (length(j) > 1 && all(j %in% c(eu_members, "United Kingdom"))), logical(1))
}

# Collapse the export to one row per intervention. `eu_members`: the 27 member-state names as GTA spells them; an
# intervention whose jurisdictions are all EU members and that GTA records at supra-national level is the EU's.
tfe_nipo_entries <- function(raw, eu_members) {
  need <- c("Entry ID", "State Act ID", "Title", "Implementing Jurisdiction", "Level of Government Implementation",
            "Initial Assessment (Change Relative to 1 Jan 2009)", "Announcement Date", "Implementation Date",
            "Removal Date", "GTA Intervention Type", "Product: HS 6-digit (2022)", "Is Sanction", "Is Horizontal",
            "Sector: Low Carbon Technology", names(TFE_NIPO_FLAG_FAMILY))
  miss <- setdiff(need, names(raw))
  if (length(miss)) stop("tfe_nipo_entries(): missing columns: ", paste(miss, collapse = ", "))
  id <- as.character(raw[["Entry ID"]])
  jur <- tapply(as.character(raw[["Implementing Jurisdiction"]]), id, function(v) paste(sort(unique(v)), collapse = "; "))
  n_jur <- tapply(as.character(raw[["Implementing Jurisdiction"]]), id, function(v) length(unique(v)))
  r <- raw[!duplicated(id), , drop = FALSE]
  rid <- as.character(r[["Entry ID"]])
  flags <- vapply(names(TFE_NIPO_FLAG_FAMILY), function(k) tfe_nipo_bool(r[[k]]), logical(nrow(r)))
  if (is.null(dim(flags))) flags <- matrix(flags, nrow = nrow(r), dimnames = list(NULL, names(TFE_NIPO_FLAG_FAMILY)))
  first_flag <- apply(flags, 1, function(z) if (any(z)) names(TFE_NIPO_FLAG_FAMILY)[which(z)[1]] else NA_character_)
  sanction <- tfe_nipo_bool(r[["Is Sanction"]])
  family <- ifelse(sanction | is.na(first_flag), "Sanctions and other", unname(TFE_NIPO_FLAG_FAMILY[first_flag]))
  level <- as.character(r[["Level of Government Implementation"]])
  jl <- strsplit(unname(jur[rid]), "; ", fixed = TRUE)
  all_eu <- tfe_nipo_all_eu(jl, eu_members)
  ad <- as.Date(r[["Announcement Date"]])
  data.frame(
    entry_id = rid, state_act_id = as.character(r[["State Act ID"]]), title = as.character(r[["Title"]]),
    jurisdictions = unname(jur[rid]), n_jurisdictions = as.integer(n_jur[rid]), level = level,
    eu_level = level == "Supra-national" & all_eu,
    assessment = as.character(r[["Initial Assessment (Change Relative to 1 Jan 2009)"]]),
    announced = ad, year = as.integer(format(ad, "%Y")), implemented = as.Date(r[["Implementation Date"]]),
    removed = as.Date(r[["Removal Date"]]), gta_type = as.character(r[["GTA Intervention Type"]]),
    family = family, sanction = sanction, horizontal = tfe_nipo_bool(r[["Is Horizontal"]]),
    gta_low_carbon = tfe_nipo_bool(r[["Sector: Low Carbon Technology"]]),
    hs6 = ifelse(is.na(r[["Product: HS 6-digit (2022)"]]), "", as.character(r[["Product: HS 6-digit (2022)"]])),
    policy_level = if ("Levels of Policy Intervention" %in% names(r)) as.character(r[["Levels of Policy Intervention"]]) else NA_character_,
    stringsAsFactors = FALSE)
}

# Implementing jurisdiction group: China, the United States, the European Union (EU-level measures and member states'
# own), India, and all other economies. International financial institutions (multilateral development banks) are
# their own group.
tfe_nipo_jurisdiction_group <- function(e, eu_members) {
  jl <- strsplit(e$jurisdictions, "; ", fixed = TRUE)
  one <- vapply(jl, function(j) if (length(j) == 1) j else NA_character_, character(1))
  all_eu <- tfe_nipo_all_eu(jl, eu_members)
  ifelse(e$is_ifi %in% TRUE | e$level == "IFI", "International financial institutions",
    ifelse(one %in% "China", "China",
      ifelse(one %in% "United States of America", "United States",
        ifelse(all_eu, "European Union",
          ifelse(one %in% "India", "India", "Other economies")))))
}

# The NIPO match basket: the explainer basket plus the HS 2022 successors of any HS 2017 code in it (NIPO lists HS 2022
# codes). `successors`: named list, old code -> new codes.
tfe_nipo_basket <- function(basket, successors = list()) {
  add <- do.call(rbind, lapply(names(successors), function(old) {
    b <- basket[basket$hs6 == old, , drop = FALSE]
    if (!nrow(b)) return(NULL)
    do.call(rbind, lapply(unlist(successors[[old]]), function(n) transform(b, hs6 = as.character(n))))
  }))
  unique(rbind(basket, add))
}

# Electro-industrial scope: the intervention names at least one HS6 code of the basket (`basket`: tech, hs6). Returns
# the number of named codes, basket codes (and which), their share, the technologies touched, and whether any
# clean-energy or grid technology is touched (`clean_techs`).
tfe_nipo_scope <- function(e, basket, clean_techs) {
  codes <- tfe_nipo_codes(e$hs6)
  bk <- unique(basket$hs6)
  hit <- lapply(codes, function(h) sort(intersect(h, bk)))
  tech_of <- split(basket$tech, basket$hs6)
  techs <- lapply(hit, function(h) sort(unique(unlist(tech_of[h], use.names = FALSE))))
  e$n_hs6 <- lengths(codes)
  e$n_basket_hs6 <- lengths(hit)
  e$basket_share <- ifelse(e$n_hs6 > 0, e$n_basket_hs6 / e$n_hs6, NA_real_)
  e$basket_hits <- vapply(hit, paste, character(1), collapse = " ")
  e$techs <- vapply(techs, paste, character(1), collapse = "; ")
  e$touches_clean <- vapply(techs, function(t) any(t %in% clean_techs), logical(1))
  e
}

# Which documented misfit signature (if any) each entry matches. `rules`: a list of rules, each with an `id` and any
# of: `title` (regex the title must match), `family` (families the entry must be in), `exempt_families`, `min_codes`
# (named HS6 codes at least), `hits_within` (every basket hit must be in this set of codes), `hits_chapters` (every
# basket hit must start with one of these 2-digit chapters), `hits_prefix` (codes in `hits_within` may also be given
# as prefixes here), `keep_title` (regex: a title that matches it is kept). Returns the first matching rule id, or "".
tfe_nipo_signature <- function(e, rules) {
  out <- rep("", nrow(e))
  hits <- strsplit(e$basket_hits, " ", fixed = TRUE)
  for (r in rules) {
    m <- rep(TRUE, nrow(e))
    if (!is.null(r$title)) m <- m & grepl(r$title, e$title, ignore.case = TRUE, perl = TRUE)
    if (!is.null(r$family)) m <- m & e$family %in% unlist(r$family)
    if (!is.null(r$exempt_families)) m <- m & !(e$family %in% unlist(r$exempt_families))
    if (!is.null(r$min_codes)) m <- m & e$n_hs6 >= as.numeric(r$min_codes)
    if (!is.null(r$hits_within) || !is.null(r$hits_prefix)) {
      within <- as.character(unlist(r$hits_within)); pre <- as.character(unlist(r$hits_prefix))
      m <- m & vapply(hits, function(h) length(h) > 0 && all(h %in% within | (length(pre) > 0 & substr(h, 1, 4) %in% pre)), logical(1))
    }
    if (!is.null(r$hits_chapters)) m <- m & vapply(hits, function(h) length(h) > 0 && all(substr(h, 1, 2) %in% unlist(r$hits_chapters)), logical(1))
    if (!is.null(r$keep_title)) m <- m & !grepl(r$keep_title, e$title, ignore.case = TRUE, perl = TRUE)
    out[m & out == ""] <- r$id
  }
  out
}

# The rule set used for the chart. Order: assessment; international financial institution (GTA level IFI, or a title
# whose actor is a multilateral bank, `ifi_title`); product scope; economy-wide (> max_codes named codes); documented
# misfit signatures; announcement year. `include_ids`: reviewed sector-targeted entries the product match misses; they
# are in scope when distortive, not IFI and in the window. Returns e with `is_ifi`, `signature`, `out_reason`, `in_scope`.
tfe_nipo_classify <- function(e, assessment = "Distortive", max_codes = 500, exclude_levels = "IFI", first_year = 2010,
                              last_year = Inf, ifi_title = NULL, rules = list(), include_ids = character()) {
  e$is_ifi <- e$level %in% exclude_levels | (!is.null(ifi_title) & grepl(if (is.null(ifi_title)) "^$" else ifi_title, e$title, perl = TRUE))
  e$signature <- tfe_nipo_signature(e, rules)
  win <- !is.na(e$year) & e$year >= first_year & e$year <= last_year
  why <- ifelse(e$assessment != assessment, "not distortive",
         ifelse(e$is_ifi, "international financial institution",
         ifelse(e$entry_id %in% include_ids, "",
         ifelse(e$n_basket_hs6 == 0 & e$n_hs6 == 0, "no product codes",
         ifelse(e$n_basket_hs6 == 0, "no electro-industrial product",
         ifelse(e$n_hs6 > max_codes, sprintf("economy-wide (over %d HS6 codes)", max_codes),
         ifelse(nzchar(e$signature), paste0("excluded: ", e$signature), "")))))))
  why[why == "" & !win] <- "outside the year window"
  e$included_by_review <- e$entry_id %in% include_ids & why == ""
  e$out_reason <- why
  e$in_scope <- why == ""
  e
}

# Counts per announcement year and group, zero-filled over `years` and `levels`.
tfe_nipo_counts <- function(e, by, years, levels = NULL) {
  g <- if (is.null(by)) rep("All", nrow(e)) else e[[by]]
  lv <- if (is.null(levels)) sort(unique(g)) else levels
  grid <- expand.grid(year = years, group = lv, stringsAsFactors = FALSE)
  key <- paste(e$year, g)
  grid$n <- vapply(paste(grid$year, grid$group), function(k) sum(key == k), integer(1))
  if (!is.null(by)) names(grid)[2] <- by
  grid
}

# Entries announced from 1 January to the month and day of `as_of`, in each year (a like-for-like window for the
# partial latest year).
tfe_nipo_same_window <- function(e, years, as_of) {
  md <- format(as.Date(as_of), "%m-%d")
  vapply(years, function(y) sum(e$year == y & format(e$announced, "%m-%d") <= md, na.rm = TRUE), integer(1))
}
