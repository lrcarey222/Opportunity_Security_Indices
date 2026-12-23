# Industrial Capability Space, Output J1 (anchor role): the motor-vehicle industries as a "lead customer" of US
# supplier commodities, read from the BEA detail Use table (2017 benchmark). Descriptive only: shares of
# published intermediate transactions, no scores, no imputation. Pure functions (no IO); the IO script is
# scripts/capability_space/diag_anchor_customers.R.
#
# Scope of the Use table: industry columns record INTERMEDIATE purchases only. Capital equipment (machine
# tools, robots, dies and molds bought as fixed investment) sits in the final-demand equipment-investment
# columns (F02E00 private, F06E00 / F07E00 / F10E00 government), which BEA does not split by buying industry.
# The functions below therefore report the equipment-investment share of a commodity's use as a separate,
# unallocated quantity and never attribute it to motor vehicles or any other buyer.

# Comparator buyer groups (BEA detail industries). Motor vehicles = BEA summary 3361MV (3361xx assembly, 3362xx
# bodies and trailers, 3363xx parts). BEA summary 3364OT is split into aerospace (3364xx) and the rest.
CS_ANCHOR_GROUPS <- c(
  motor_vehicles       = "Motor vehicles, bodies, trailers and parts (3361-3363)",
  aerospace            = "Aerospace products and parts (3364)",
  other_transportation = "Other transportation equipment (3365, 3366, 3369)",
  machinery            = "Machinery (333)"
)

# Final-demand columns that record purchases of equipment as fixed investment (private, federal defense,
# federal nondefense, state and local). Not allocated to buying industries in the Use table.
CS_ANCHOR_EQUIPMENT_FD <- c("F02E00", "F06E00", "F07E00", "F10E00")
CS_ANCHOR_EXPORTS_FD <- "F04000"
CS_ANCHOR_IMPORTS_FD <- "F05000"

# Column role in a BEA Use table: 'total' (T001, T004, T007 ...), 'final_demand' (F01000 ... F10S00) or
# 'industry' (every other column, including government industries S00xxx / GSLGx).
cs_anchor_customers_column_type <- function(codes) {
  codes <- as.character(codes)
  ifelse(grepl("^T[0-9]{3}$|^TOTAL:", codes), "total",
         ifelse(grepl("^F[0-9]{2}[0-9A-Z]{3}$", codes), "final_demand", "industry"))
}

# Row role in a BEA Use table: 'total' (T005, T006, T008), 'value_added' (V001xx) or 'commodity'.
cs_anchor_customers_row_type <- function(codes) {
  codes <- as.character(codes)
  ifelse(grepl("^T[0-9]{3}$|^TOTAL:", codes), "total",
         ifelse(grepl("^V[0-9]{3,5}$", codes), "value_added", "commodity"))
}

# Buyer group of each BEA detail industry code. `conc` is the BEA-IO concordance (bea_code, label, level,
# summary_code). Groups are BEA summary industries, except the four comparator groups of CS_ANCHOR_GROUPS.
# Codes absent from the concordance get their own group 'unmapped:<code>' (never merged with another group).
cs_anchor_customers_buyer_groups <- function(codes, conc) {
  codes <- unique(as.character(codes))
  conc <- as.data.frame(conc, stringsAsFactors = FALSE)
  det <- conc[conc$level == "detail", c("bea_code", "summary_code")]
  det <- det[!duplicated(det$bea_code), ]
  sl <- conc[conc$level == "summary", c("bea_code", "label")]
  sl <- sl[!duplicated(sl$bea_code), ]
  summ <- det$summary_code[match(codes, det$bea_code)]
  gid <- ifelse(is.na(summ), paste0("unmapped:", codes), summ)
  glab <- ifelse(is.na(summ), paste0("Unmapped BEA code ", codes), sl$label[match(summ, sl$bea_code)])
  glab <- ifelse(is.na(glab), gid, glab)
  is_aero <- grepl("^3364", codes)
  gid[summ %in% "3361MV"] <- "motor_vehicles"
  gid[summ %in% "3364OT" & is_aero] <- "aerospace"
  gid[summ %in% "3364OT" & !is_aero] <- "other_transportation"
  gid[summ %in% "333"] <- "machinery"
  hit <- gid %in% names(CS_ANCHOR_GROUPS)
  glab[hit] <- CS_ANCHOR_GROUPS[gid[hit]]
  data.frame(code = codes, group_id = gid, group_label = unname(glab), stringsAsFactors = FALSE)
}

# Why a row's shares can or cannot be computed: 'ok'; 'missing' (commodity row not published in the table);
# 'not_available' (a flagged / non-numeric intermediate cell, never filled); 'not_applicable' (no positive
# intermediate sales, e.g. structures or government output that goes only to final demand).
cs_anchor_customers_basis_status <- function(in_table, n_flagged, total_intermediate) {
  ifelse(!in_table, "missing", ifelse(n_flagged > 0, "not_available",
         ifelse(is.na(total_intermediate) | total_intermediate <= 0, "not_applicable", "ok")))
}

# Status of a share: the basis status when the share cannot be computed; otherwise 'zero' when the buyer
# group's purchases are 0 (explicit 0 or blank cell: BEA publishes millions of dollars, so blank includes
# amounts that round to 0) and 'reported' when positive (or negative, as published).
cs_anchor_customers_share_status <- function(value, basis_status) {
  ifelse(basis_status != "ok", basis_status, ifelse(!is.na(value) & value == 0, "zero", "reported"))
}

# Lead-customer table: one row per commodity in `rows` (code, label). `use` is one Use table for one year in
# long form (row_code, col_code, value; blank cells may be absent and count as 0; NA = flagged cell).
# `groups` maps industry columns to buyer groups (cs_anchor_customers_buyer_groups). Shares are of the
# commodity's total intermediate sales (sum of all industry columns, the published T001 basis). Nothing is
# imputed: a row with a flagged intermediate cell or non-positive intermediate total gets NA shares and
# status 'missing'.
cs_anchor_customers_shares <- function(use, groups, rows) {
  use <- as.data.frame(use, stringsAsFactors = FALSE)[, c("row_code", "col_code", "value")]
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  ctype <- cs_anchor_customers_column_type(use$col_code)
  codes <- as.character(rows$code)
  in_table <- codes %in% use$row_code

  ind <- use[ctype == "industry" & use$row_code %in% codes, ]
  g <- groups$group_id[match(ind$col_code, groups$code)]
  ind$group_id <- ifelse(is.na(g), paste0("unmapped:", ind$col_code), g)
  glab_all <- c(setNames(groups$group_label, groups$group_id),
                setNames(paste0("Unmapped BEA code ", sub("^unmapped:", "", ind$group_id)), ind$group_id))
  glab_all <- glab_all[!duplicated(names(glab_all))]

  rsum <- function(v, by) { s <- tapply(v, by, sum); out <- setNames(rep(0, length(codes)), codes); out[names(s)] <- s; out }
  n_flagged <- rsum(as.numeric(is.na(ind$value)), ind$row_code)
  n_neg <- rsum(as.numeric(!is.na(ind$value) & ind$value < 0), ind$row_code)
  ind$value[is.na(ind$value)] <- 0
  tot_int <- rsum(ind$value, ind$row_code)
  basis <- cs_anchor_customers_basis_status(in_table, n_flagged, tot_int)
  computable <- basis == "ok"

  # Purchases by row x buyer group
  key <- paste(ind$row_code, ind$group_id, sep = "\r")
  gs <- tapply(ind$value, key, sum)
  gs <- data.frame(row_code = sub("\r.*$", "", names(gs)), group_id = sub("^.*\r", "", names(gs)),
                   value = as.numeric(gs), stringsAsFactors = FALSE)
  grp_val <- function(gid) { x <- gs[gs$group_id == gid, ]; out <- setNames(rep(0, length(codes)), codes)
    out[x$row_code] <- x$value; out }

  own <- groups$group_id[match(codes, groups$code)]
  own <- ifelse(is.na(own), paste0("unmapped:", codes), own)

  rank_info <- lapply(seq_along(codes), function(i) {
    na <- list(n_buying_groups = NA_integer_, largest_group_id = NA_character_, largest_group_value = NA_real_,
               mv_rank = NA_integer_, largest_other_group_id = NA_character_, largest_other_group_value = NA_real_,
               mv_rank_excl_own = NA_integer_, top_detail_buyer = NA_character_, top_detail_buyer_value = NA_real_)
    if (!computable[i]) return(na)
    x <- gs[gs$row_code == codes[i] & gs$value > 0, ]
    x <- x[order(-x$value, x$group_id), ]
    d <- ind[ind$row_code == codes[i] & ind$value > 0, ]
    d <- d[order(-d$value, d$col_code), ]
    xo <- x[x$group_id != own[i], ]
    mvr <- if ("motor_vehicles" %in% x$group_id) rank(-x$value, ties.method = "min")[x$group_id == "motor_vehicles"] else NA_integer_
    mvo <- if ("motor_vehicles" %in% xo$group_id) rank(-xo$value, ties.method = "min")[xo$group_id == "motor_vehicles"] else NA_integer_
    list(n_buying_groups = nrow(x),
         largest_group_id = if (nrow(x)) x$group_id[1] else NA_character_,
         largest_group_value = if (nrow(x)) x$value[1] else NA_real_,
         mv_rank = as.integer(mvr),
         largest_other_group_id = if (nrow(xo)) xo$group_id[1] else NA_character_,
         largest_other_group_value = if (nrow(xo)) xo$value[1] else NA_real_,
         mv_rank_excl_own = as.integer(mvo),
         top_detail_buyer = if (nrow(d)) d$col_code[1] else NA_character_,
         top_detail_buyer_value = if (nrow(d)) d$value[1] else NA_real_)
  })
  ri <- do.call(rbind.data.frame, c(rank_info, stringsAsFactors = FALSE))
  # Ties at the top: the largest group is 'motor vehicles' only if no other group buys as much.
  top_tie <- vapply(seq_along(codes), function(i) {
    if (!computable[i]) return(NA)
    x <- gs[gs$row_code == codes[i], ]
    sum(x$value == max(x$value)) > 1
  }, logical(1))

  fd <- use[ctype == "final_demand" & use$row_code %in% codes, ]
  fd_val <- function(cols) rsum(ifelse(is.na(fd$value[fd$col_code %in% cols]), 0, fd$value[fd$col_code %in% cols]),
                                fd$row_code[fd$col_code %in% cols])
  fd_flagged <- rsum(as.numeric(is.na(fd$value)), fd$row_code)
  fd_excl_imports <- fd_val(setdiff(unique(fd$col_code), CS_ANCHOR_IMPORTS_FD))
  equip <- fd_val(CS_ANCHOR_EQUIPMENT_FD)
  expo <- fd_val(CS_ANCHOR_EXPORTS_FD)
  tot <- use[ctype == "total" & use$row_code %in% codes, ]
  pub <- function(col) { x <- tot[tot$col_code == col, ]; out <- setNames(rep(NA_real_, length(codes)), codes)
    out[x$row_code] <- x$value; out }
  total_use <- tot_int + fd_excl_imports
  use_ok <- in_table & fd_flagged == 0 & n_flagged == 0 & total_use > 0

  sh <- function(num, den, ok) ifelse(ok, num / den, NA_real_)
  mv <- grp_val("motor_vehicles"); ae <- grp_val("aerospace"); ot <- grp_val("other_transportation"); ma <- grp_val("machinery")
  lab <- function(gid) ifelse(is.na(gid), NA_character_, unname(glab_all[gid]))

  out <- data.frame(
    code = codes, label = rows$label, in_use_table = in_table, own_buyer_group = own,
    total_intermediate_sales = ifelse(in_table, tot_int, NA_real_),
    published_total_intermediate_t001 = pub("T001"),
    n_negative_intermediate_cells = as.integer(n_neg), n_flagged_intermediate_cells = as.integer(n_flagged),
    mv_purchases = ifelse(in_table, mv, NA_real_),
    mv_share_of_intermediate = sh(mv, tot_int, computable),
    mv_share_status = cs_anchor_customers_share_status(mv, basis),
    aerospace_share_of_intermediate = sh(ae, tot_int, computable),
    aerospace_share_status = cs_anchor_customers_share_status(ae, basis),
    other_transportation_share_of_intermediate = sh(ot, tot_int, computable),
    other_transportation_share_status = cs_anchor_customers_share_status(ot, basis),
    machinery_share_of_intermediate = sh(ma, tot_int, computable),
    machinery_share_status = cs_anchor_customers_share_status(ma, basis),
    n_buying_groups = ri$n_buying_groups,
    largest_buyer_group = ri$largest_group_id, largest_buyer_group_label = lab(ri$largest_group_id),
    largest_buyer_group_share = sh(ri$largest_group_value, tot_int, computable),
    largest_buyer_group_tied = top_tie,
    mv_is_largest_buyer_group = ifelse(computable, !is.na(ri$mv_rank) & ri$mv_rank == 1L & !top_tie, NA),
    mv_rank_among_buyer_groups = ri$mv_rank,
    largest_other_buyer_group = ri$largest_other_group_id, largest_other_buyer_group_label = lab(ri$largest_other_group_id),
    largest_other_buyer_group_share = sh(ri$largest_other_group_value, tot_int, computable),
    mv_rank_excl_own_group = ri$mv_rank_excl_own,
    top_detail_buyer = ri$top_detail_buyer,
    top_detail_buyer_share = sh(ri$top_detail_buyer_value, tot_int, computable),
    top_detail_buyer_is_mv = ifelse(computable, ri$top_detail_buyer %in% groups$code[groups$group_id == "motor_vehicles"], NA),
    commodity_output_t007 = pub("T007"),
    total_use_excl_imports = ifelse(use_ok, total_use, NA_real_),
    intermediate_share_of_use = sh(tot_int, total_use, use_ok),
    mv_share_of_use = sh(mv, total_use, use_ok),
    equipment_investment_all_buyers = ifelse(in_table, equip, NA_real_),
    equipment_investment_share_of_use = sh(equip, total_use, use_ok),
    exports_share_of_use = sh(expo, total_use, use_ok),
    stringsAsFactors = FALSE, row.names = NULL)
  out$share_basis_status <- unname(basis)
  out$note <- ifelse(!in_table, "Commodity row not published in this Use table",
              ifelse(n_flagged > 0, "Flagged (non-numeric) intermediate cell: shares not computed",
              ifelse(!computable, "No positive intermediate sales: shares not applicable",
              ifelse(out$own_buyer_group %in% names(CS_ANCHOR_GROUPS),
                     paste0("Own buyer group is ", out$own_buyer_group, ": its share includes intra-group sales"),
                     NA_character_))))
  out
}

# Focus commodities for the J1 presentation: production equipment, tooling and controls; materials;
# electronics and electrical. BEA detail codes (2017 benchmark). Short labels for charts only.
cs_anchor_customers_focus <- function() {
  f <- function(group, x) data.frame(focus_group = group, code = names(x), short_label = unname(x), stringsAsFactors = FALSE)
  rbind(
    f("Production equipment, tooling and controls", c(
      "333517" = "Machine tools", "333514" = "Special dies, tools, jigs, fixtures", "333511" = "Industrial molds",
      "33351B" = "Cutting tools, other metalworking machinery", "33329A" = "Other industrial machinery (incl. robots)",
      "33399B" = "Fluid power cylinders, pumps, motors", "33291A" = "Valves incl. fluid power valves",
      "333613" = "Mechanical power transmission", "333612" = "Speed changers, drives, gears",
      "333991" = "Power-driven handtools", "33399A" = "Other general purpose machinery (incl. welding)",
      "333920" = "Material handling equipment", "333994" = "Industrial process furnaces and ovens",
      "334513" = "Industrial process instruments", "33451A" = "Other measuring and controlling devices",
      "334515" = "Electricity and signal test instruments", "335314" = "Relays and industrial controls")),
    f("Materials", c(
      "331110" = "Iron and steel mills", "331200" = "Steel products from purchased steel",
      "331313" = "Primary aluminum", "331314" = "Secondary aluminum", "33131B" = "Aluminum products",
      "331420" = "Copper rolling and drawing", "331510" = "Ferrous foundries", "331520" = "Nonferrous foundries",
      "332114" = "Custom roll forming", "33211A" = "Forging, stamping, sintering", "325211" = "Plastics resins",
      "326150" = "Urethane and other foam", "326190" = "Other plastics products", "327200" = "Glass and glass products",
      "326210" = "Tires", "326220" = "Rubber and plastics hoses, belting", "326290" = "Other rubber products")),
    f("Electronics and electrical", c(
      "334413" = "Semiconductors", "33441A" = "Other electronic components", "334418" = "Printed circuit assemblies",
      "335911" = "Storage batteries", "335912" = "Primary batteries", "335312" = "Motors and generators",
      "335920" = "Wire and cable", "335930" = "Wiring devices", "335991" = "Carbon and graphite products",
      "335999" = "Other electrical equipment"))
  )
}

# Long table for the J1 chart: intermediate-sales shares to the four comparator groups (left panel) and the
# split of total use into intermediate / equipment investment / exports / other final uses (right panel).
cs_anchor_customers_chart_data <- function(tab, focus) {
  focus <- as.data.frame(focus, stringsAsFactors = FALSE)
  tab <- as.data.frame(tab, stringsAsFactors = FALSE)
  tab <- tab[, setdiff(names(tab), setdiff(names(focus), "code")), drop = FALSE]
  x <- merge(focus, tab, by = "code", all.x = TRUE, sort = FALSE)
  gl <- c(motor_vehicles = "mv_share_of_intermediate", aerospace = "aerospace_share_of_intermediate",
          other_transportation = "other_transportation_share_of_intermediate", machinery = "machinery_share_of_intermediate")
  left <- do.call(rbind, lapply(names(gl), function(g) data.frame(
    code = x$code, focus_group = x$focus_group, short_label = x$short_label, panel = "buyers",
    series = g, value = x[[gl[[g]]]], stringsAsFactors = FALSE)))
  # Residual final uses (consumption, structures, IPP, inventory change, other government): can be negative
  # when inventories were drawn down.
  other_fd <- 1 - x$intermediate_share_of_use - x$equipment_investment_share_of_use - x$exports_share_of_use
  right <- rbind(
    data.frame(series = "intermediate", value = x$intermediate_share_of_use),
    data.frame(series = "equipment_investment", value = x$equipment_investment_share_of_use),
    data.frame(series = "exports", value = x$exports_share_of_use),
    data.frame(series = "other_final_uses", value = other_fd))
  right <- cbind(data.frame(code = x$code, focus_group = x$focus_group, short_label = x$short_label, panel = "uses",
                            stringsAsFactors = FALSE), right)
  rbind(left, right[, names(left)])
}
