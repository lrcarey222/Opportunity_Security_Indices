# Figure 10 (exploratory): complementary allied industrial capabilities in the lithium-ion battery chain.
# Pure functions (no IO). The script scripts/10_allied_capabilities.R reads the inputs and renders.
#
# Chart A (heatmap): economy x battery node, share of world supply on ONE measure per node (physical output where the
# AIB run holds a production listing - IEA 2025 mine / refinery output, GCIM 2025 operating cell capacity - otherwise
# world export share of 2024 trade). Country rows: the United States and every trusted-network partner that holds
# >= 10% of world supply of at least one node. Group rows: the 64-economy trusted network (incl. the US), China,
# other potentially coercive suppliers, non-aligned suppliers and the share a partial listing does not attribute.
# Last row: the AIB residual gap (share of the trusted network's imports of the node not restored after re-routing
# all non-Chinese trade when China's exports stop).
# Chart B: what is being built: GCIM battery-cell capacity by status (operating 2025 vs pipeline to 2030) by
# supplier group, and foreign-parent capital in US battery manufacturing by parent home economy (CM-FDI).

# ---- Node specification --------------------------------------------------------------------------------------------
# basis: "output" (production listing of the AIB run), "exports" (2024 world export share), "capacity" (GCIM
# operating capacity). The basis is fixed per node so that every row of a column reads the same measure and the
# supplier-group rows add up. Cathode materials read exports because GCIM's EAM listing names only China, Korea and
# the US (its "shares" are a coverage artefact).
FIG10_NODES <- data.frame(
  node_id = c("lithium-minerals", "cobalt-ores", "natural-graphite",
              "lithium-chemicals", "nickel-intermediates-and-chemicals", "cobalt-intermediates-and-chemicals",
              "cathode-materials-and-precursors", "synthetic-graphite-anode-grade", "battery-materials-foil-electrolyte",
              "accumulator-parts-and-separators", "li-ion-cells-and-packs"),
  label = c("Lithium\nore", "Cobalt\nore", "Natural\ngraphite",
            "Lithium\nchemicals", "Nickel\ninterm.", "Cobalt\ninterm.",
            "Cathode\nmaterials", "Anode\ngraphite", "Foil &\nelectro-\nlyte", "Separ-\nators &\nparts", "Li-ion\ncells"),
  # Six-stage label of each node in the AIB run (aib_node_classification.csv supply_chain; checked by the script).
  step = c(rep("Extraction", 3), rep("Refining", 6), "Components", "Assembly"),
  basis = c("output", "output", "output", "output", "output", "output", "exports", "output", "exports", "exports",
            "capacity"),
  stringsAsFactors = FALSE)
FIG10_STEPS <- c("Extraction", "Refining", "Components", "Assembly")
# Components is a one-column stage: its header wraps so it does not run into Assembly at 6.5 in.
FIG10_STEP_LABEL <- c(Extraction = "Extraction", Refining = "Refining & processing", Components = "Compo-\nnents",
                      Assembly = "Assembly")
FIG10_CHOICE_LABEL <- c(secure = "Secure", preserve = "Preserve", catch_up = "Catch Up", partner = "Partner",
                        accelerate = "Accelerate", watch = "Watch")
FIG10_NAMES <- c(COD = "DR Congo", NLD = "Netherlands", TWN = "Taiwan", KOR = "South Korea")
FIG10_BASIS_LABEL <- c(output = "output", exports = "exports", capacity = "capacity")

# Share bins (ordinal display classes of a continuous share; the exact value is printed in every cell).
FIG10_BREAKS <- c(0, 0.02, 0.05, 0.10, 0.25, 0.50, 1.0001)
FIG10_BIN_LABEL <- c("<2%", "2-5%", "5-10%", "10-25%", "25-50%", "50%+")

# ---- Supplier groups (United States perspective) -------------------------------------------------------------------
# Precedence: USA > China (CHN, HKG, MAC) > trusted network (the AIB run's 64-economy demand scope) > potentially
# coercive to the US (OSI rule, sp_coercive_pairs(): the coercive powers plus the opposite UN-voting bloc) >
# non-aligned (everything else, including economies the alignment table does not cover). Trusted wins over the bloc
# rule: the user decision of 2026-11-25 makes the 64-economy network "allied" everywhere; the overlap (economies in
# both) is returned so it can be reported.
fig10_groups <- function(iso3, trusted, coercive_to_us) {
  iso3 <- toupper(as.character(iso3))
  out <- ifelse(iso3 == "USA", "USA",
         ifelse(iso3 %in% c("CHN", "HKG", "MAC"), "CHN",
         ifelse(iso3 %in% trusted, "trusted",
         ifelse(iso3 %in% coercive_to_us, "coercive", "nonaligned"))))
  out
}

# ---- Node supply shares ---------------------------------------------------------------------------------------------
# exporter_metrics: node_id, exporter_iso, world_share (aib_inputs.rds). production: node_id, iso3, production_share,
# production_source (aib_inputs.rds). Returns one row per node x economy that the node's basis lists, with the
# node's unattributed remainder (partial production listings) in `residual` and `complete` (TRUE where an economy
# absent from the listing truly holds 0).
fig10_node_shares <- function(exporter_metrics, production, nodes = FIG10_NODES) {
  out <- list()
  for (i in seq_len(nrow(nodes))) {
    n <- nodes$node_id[i]; b <- nodes$basis[i]
    if (b == "exports") {
      x <- exporter_metrics[exporter_metrics$node_id == n & !is.na(exporter_metrics$world_share), ]
      d <- data.frame(node_id = n, iso3 = x$exporter_iso, share = x$world_share, source = "Comtrade 2024 world export share",
                      stringsAsFactors = FALSE)
    } else {
      x <- production[production$node_id == n & !is.na(production$production_share), ]
      if (!nrow(x)) stop("fig10_node_shares(): no production listing for ", n)
      d <- data.frame(node_id = n, iso3 = x$iso3, share = x$production_share, source = x$production_source,
                      stringsAsFactors = FALSE)
    }
    tot <- sum(d$share)
    if (tot > 1.0001) stop("fig10_node_shares(): shares of ", n, " sum to ", round(tot, 4))
    d$residual <- max(0, 1 - tot)
    # Export shares are each exporter over all exporters; GCIM lists every plant it tracks (its shares sum to 1):
    # both are complete listings. IEA mine/refinery listings name the main producers plus a dropped residual.
    d$complete <- b == "exports" || d$residual[1] < 0.005
    d$basis <- b
    out[[n]] <- d
  }
  do.call(rbind, out)
}

# ---- Chart A data ----------------------------------------------------------------------------------------------------
# shares: fig10_node_shares(). group_of: function(iso3) -> group code. gap: data.frame(node_id, residual_gap,
# node_classification, data_quality). min_share: a trusted partner gets a row when it holds at least this share of
# one node. flag: ISO3 codes to mark (trusted-network members that the OSI bloc rule counts as potentially coercive).
fig10a_data <- function(shares, group_of, gap, nodes = FIG10_NODES, min_share = 0.10, flag = character(),
                        cnames = c(YF_COUNTRY_NAME, FIG10_NAMES), choice = NULL,
                        choice_row = "OSI choice for the US") {
  shares$group <- group_of(shares$iso3)
  partners <- unique(shares$iso3[shares$group == "trusted" & shares$share >= min_share])
  # Order partners by the first node (chain order) in which they hold their largest share, then by that share.
  ord <- do.call(rbind, lapply(partners, function(p) {
    s <- shares[shares$iso3 == p, ]; s$pos <- match(s$node_id, nodes$node_id); s <- s[order(-s$share, s$pos), ][1, ]
    data.frame(iso3 = p, pos = s$pos, share = s$share)
  }))
  ord <- ord[order(ord$pos, -ord$share), ]
  rows_c <- c("USA", ord$iso3)
  nm <- function(i) { v <- unname(cnames[i]); ifelse(is.na(v), i, v) }
  cty <- expand.grid(iso3 = rows_c, node_id = nodes$node_id, stringsAsFactors = FALSE)
  key <- paste(shares$iso3, shares$node_id)
  m <- match(paste(cty$iso3, cty$node_id), key)
  cty$share <- shares$share[m]
  comp <- tapply(shares$complete, shares$node_id, function(z) z[1])
  resid <- tapply(shares$residual, shares$node_id, function(z) z[1])
  cty$complete <- unname(comp[cty$node_id])
  cty$listed <- !is.na(cty$share)
  cty$share[is.na(cty$share) & cty$complete] <- 0          # complete listing: absent = true zero
  cty$unlisted_max <- ifelse(cty$listed | cty$complete, NA_real_, unname(resid[cty$node_id]))
  cty$row <- ifelse(cty$iso3 %in% flag, paste0(nm(cty$iso3), " ‡"), nm(cty$iso3))
  cty$block <- "economies"; cty$kind <- ifelse(cty$iso3 == "USA", "us", "partner")
  # Supplier-group rows (sums over listed economies; lower bounds where the listing is partial).
  grp_levels <- c("trusted_all", "CHN", "coercive", "nonaligned", "unattributed")
  grp_label <- c(trusted_all = "Trusted network (64, incl. US)", CHN = "China",
                 coercive = "Other potentially coercive", nonaligned = "Non-aligned", unattributed = "Not attributed")
  g <- do.call(rbind, lapply(nodes$node_id, function(n) {
    s <- shares[shares$node_id == n, ]
    v <- c(trusted_all = sum(s$share[s$group %in% c("USA", "trusted")]), CHN = sum(s$share[s$group == "CHN"]),
           coercive = sum(s$share[s$group == "coercive"]), nonaligned = sum(s$share[s$group == "nonaligned"]),
           unattributed = s$residual[1])
    data.frame(iso3 = names(v), node_id = n, share = unname(v), stringsAsFactors = FALSE)
  }))
  g$complete <- TRUE; g$listed <- TRUE; g$unlisted_max <- NA_real_
  g$row <- unname(grp_label[g$iso3]); g$block <- "groups"; g$kind <- ifelse(g$iso3 == "unattributed", "unattributed", "group")
  # AIB residual gap row.
  gm <- gap[match(nodes$node_id, gap$node_id), ]
  gp <- data.frame(iso3 = "gap", node_id = nodes$node_id, share = gm$residual_gap, complete = TRUE, listed = !is.na(gm$residual_gap),
                   unlisted_max = NA_real_, row = "Gap if China's exports stop", block = "gap", kind = "gap",
                   stringsAsFactors = FALSE)
  gp$aib_class <- gm$node_classification; gp$aib_data_quality <- gm$data_quality
  cty$aib_class <- NA_character_; cty$aib_data_quality <- NA_character_
  g$aib_class <- NA_character_; g$aib_data_quality <- NA_character_
  # Measure row (which basis each column reads; text only).
  ms <- gp; ms$iso3 <- "measure"; ms$share <- NA_real_; ms$listed <- FALSE; ms$row <- "Measure"; ms$block <- "measure"
  ms$kind <- "measure"; ms$aib_class <- NA_character_; ms$aib_data_quality <- NA_character_
  gp$choice <- NA_character_; gp$yard <- NA_character_; ms$choice <- NA_character_; ms$yard <- NA_character_
  cty$choice <- NA_character_; cty$yard <- NA_character_; g$choice <- NA_character_; g$yard <- NA_character_
  # OSI strategic-choice row (US, Batteries technology x stage cell; a different layer from the AIB nodes).
  # choice: data.frame(supply_chain, strategic_choice, yard).
  ch <- NULL
  if (!is.null(choice)) {
    ch <- ms; ch$iso3 <- "choice"; ch$row <- choice_row; ch$block <- "choice"; ch$kind <- "choice"
    cm <- choice[match(nodes$step[match(ch$node_id, nodes$node_id)], choice$supply_chain), ]
    ch$choice <- cm$strategic_choice; ch$yard <- cm$yard
  }
  d <- rbind(ch[, names(gp)], cty[, names(gp)], g[, names(gp)], gp, ms)
  d$group <- ifelse(d$block == "economies", group_of(d$iso3), ifelse(d$block == "groups", d$iso3, d$block))
  nd <- nodes[match(d$node_id, nodes$node_id), ]
  d$node_label <- nd$label; d$step <- nd$step; d$basis <- nd$basis
  d$row <- factor(d$row, levels = rev(c(choice_row, unique(cty$row), unname(grp_label[grp_levels]), "Gap if China's exports stop", "Measure")))
  d$node_label <- factor(d$node_label, levels = nodes$label)
  d$step <- factor(d$step, levels = FIG10_STEPS)
  d$block <- factor(d$block, levels = c("choice", "economies", "groups", "gap", "measure"))
  d$bin <- cut(d$share, FIG10_BREAKS, labels = FIG10_BIN_LABEL, right = FALSE, include.lowest = TRUE)
  d$label <- fig10_pct_label(d$share)
  d$label[!d$listed & d$block == "economies"] <- "n/l"
  d$label[d$block == "gap" & is.na(d$share)] <- "n/a"
  d$label[d$block == "measure"] <- unname(FIG10_BASIS_LABEL[d$basis[d$block == "measure"]])
  d$label[d$block == "choice"] <- ifelse(is.na(d$choice[d$block == "choice"]), "n/a",
                                         unname(FIG10_CHOICE_LABEL[d$choice[d$block == "choice"]]))
  d[order(d$block, d$row, d$node_label), ]
}

fig10_pct_label <- function(x) ifelse(is.na(x), NA_character_, ifelse(x > 0 & x < 0.005, "<1", ifelse(x == 0, "0", sprintf("%.0f", 100 * x))))

# Fill colour per cell (identity scale; both grounds via the current YF_* palette).
fig10_fill <- function(d) {
  seq6 <- YF_SEQ[1:6]
  if (YF_GROUND == "blue") seq6 <- YF_SEQ[1:6]
  # Gap row: orange ramp.
  gap_cols <- if (YF_GROUND == "white") c("#fef3e9", "#fde6d4", "#fbd3b0", "#f8ad6d", "#f58229", "#b45309")
              else c("#14314d", "#4a3326", "#7a4a2a", "#b5652a", "#f58229", "#fbbf77")
  b <- as.integer(d$bin)
  out <- ifelse(d$block == "gap", gap_cols[b], seq6[b])
  out[is.na(d$share) | d$kind == "unattributed"] <- YF_COL[["missing"]]
  out[d$kind == "unattributed" & !is.na(d$share) & d$share >= 0.005] <- YF_INK[["faint"]]
  out[is.na(out)] <- YF_COL[["missing"]]
  out[d$kind == "measure"] <- YF_INK[["surface"]]
  if (!is.null(d$yard)) { k <- d$kind == "choice" & !is.na(d$yard); out[k] <- unname(YF_YARD_TINT[d$yard[k]]) }
  out
}
fig10_text_col <- function(d) {
  dark <- if (YF_GROUND == "white") as.integer(d$bin) >= 4 else as.integer(d$bin) >= 5
  dark[is.na(dark)] <- FALSE
  out <- ifelse(dark, if (YF_GROUND == "white") "#ffffff" else "#001f3e", YF_INK[["primary"]])
  out[d$label %in% c("n/l", "n/a") | d$kind %in% c("unattributed", "measure")] <- YF_INK[["muted"]]
  if (!is.null(d$yard)) { k <- d$kind == "choice" & !is.na(d$yard)
    out[k] <- ifelse(d$yard[k] == "small", if (YF_GROUND == "white") "#b45309" else "#fbbf77", YF_INK[["primary"]]) }
  out
}

fig10a_plot <- function(d, family = "") {
  d$fill <- fig10_fill(d); d$tcol <- fig10_text_col(d)
  d$face <- ifelse(d$kind %in% c("us", "gap", "choice"), "bold", ifelse(d$kind == "measure", "italic", "plain"))
  levels(d$step) <- unname(FIG10_STEP_LABEL[levels(d$step)])
  ggplot2::ggplot(d, ggplot2::aes(node_label, row)) +
    ggplot2::geom_tile(ggplot2::aes(fill = fill), colour = YF_INK[["surface"]], linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = tcol, fontface = face), size = yf_pt(7), family = family) +
    ggplot2::scale_fill_identity() + ggplot2::scale_colour_identity() +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::facet_grid(block ~ step, scales = "free", space = "free") +
    yf_theme(base = 8, family = family, grid = "none") +
    ggplot2::theme(
      strip.text.y = ggplot2::element_blank(), strip.placement = "outside",
      strip.text.x = ggplot2::element_text(size = 7.2, face = "bold", hjust = 0.5, vjust = 0, lineheight = 0.9, colour = YF_INK[["primary"]],
                                           margin = ggplot2::margin(0, 0, 3, 0)),
      axis.text.x.top = ggplot2::element_text(size = 7, colour = YF_INK[["secondary"]], lineheight = 0.85, vjust = 0),
      axis.text.y = ggplot2::element_text(size = 7.4, colour = YF_INK[["primary"]], hjust = 1),
      panel.spacing.x = grid::unit(0.07, "in"), panel.spacing.y = grid::unit(0.07, "in"), strip.clip = "off",
      plot.margin = ggplot2::margin(2, 6, 2, 2)) +
    ggplot2::labs(x = NULL, y = NULL)
}

# A small key strip (share bins, gap ramp, not listed).
fig10a_key <- function(family = "") {
  k <- data.frame(x = seq_along(FIG10_BIN_LABEL), lab = FIG10_BIN_LABEL, stringsAsFactors = FALSE)
  k$bin <- factor(k$lab, levels = FIG10_BIN_LABEL)
  k$block <- "economies"; k$kind <- "partner"; k$share <- c(0.01, 0.03, 0.07, 0.15, 0.35, 0.6)
  k$fill <- fig10_fill(k)
  g <- k; g$block <- "gap"; g$fill <- fig10_fill(g); g$x <- g$x + 7.6
  miss <- data.frame(x = 15.2, fill = YF_COL[["missing"]], lab = "n/l")
  ggplot2::ggplot() +
    ggplot2::geom_tile(data = k, ggplot2::aes(x, 1, fill = fill), width = 0.96, height = 0.7) +
    ggplot2::geom_text(data = k, ggplot2::aes(x, 0.3, label = lab), size = yf_pt(6.6), family = family, colour = YF_INK[["secondary"]], vjust = 1) +
    ggplot2::geom_tile(data = g, ggplot2::aes(x, 1, fill = fill), width = 0.96, height = 0.7) +
    ggplot2::geom_text(data = g, ggplot2::aes(x, 0.3, label = lab), size = yf_pt(6.6), family = family, colour = YF_INK[["secondary"]], vjust = 1) +
    ggplot2::geom_tile(data = miss, ggplot2::aes(x, 1, fill = fill), width = 0.96, height = 0.7) +
    ggplot2::annotate("text", x = 0.45, y = 1.62, label = "Share of world supply", hjust = 0, size = yf_pt(7), family = family, colour = YF_INK[["primary"]], fontface = "bold") +
    ggplot2::annotate("text", x = 8.05, y = 1.62, label = "Gap if China's exports stop", hjust = 0, size = yf_pt(7), family = family, colour = YF_INK[["primary"]], fontface = "bold") +
    ggplot2::annotate("text", x = 14.75, y = 1.62, label = "Not listed", hjust = 0, size = yf_pt(7), family = family, colour = YF_INK[["primary"]], fontface = "bold") +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(limits = c(0.4, 16.5), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(-0.25, 1.85), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(0, 6, 0, 6))
}

# ---- Chart B data: what is being built --------------------------------------------------------------------------------
FIG10_STATUS <- c(operating = "Operating (2025)", ramping = "Operating, ramping up", construction = "Under construction",
                  announced = "Announced")

# gcim: data.frame(country, iso3, product, category, value) of the GCIM mfg_ind_capacity sheet, Batteries Cells only
# (GWh). Returns capacity by supplier group x status.
fig10b_gcim <- function(gcim, group_of) {
  cat_map <- c("Current operational capacity" = "operating", "Operational yet to come online" = "ramping",
               "Under construction - anticipated capacity" = "construction", "Announced - anticipated capacity" = "announced")
  g <- gcim[gcim$category %in% names(cat_map), ]
  g$status <- unname(cat_map[g$category])
  g$group <- group_of(g$iso3)
  a <- stats::aggregate(value ~ group + status, g, sum)
  full <- expand.grid(group = c("CHN", "USA", "trusted", "coercive", "nonaligned"), status = names(FIG10_STATUS), stringsAsFactors = FALSE)
  a <- merge(full, a, all.x = TRUE); a$value[is.na(a$value)] <- 0
  a$status <- factor(a$status, levels = names(FIG10_STATUS))
  a[order(a$group, a$status), ]
}

# cmfdi: cm_fdi_projects_tbl rows (destination USA, tech Batteries, index_use). Capital x attribution_weight (the share
# of a joint venture attributed to the foreign parent; the US partner's share is not foreign capital), USD bn, by parent
# home economy and status. top: economies shown individually (others pooled by group).
fig10b_fdi <- function(cmfdi, group_of, top = 4, cnames = c(YF_COUNTRY_SHORT, FIG10_NAMES)) {
  s_map <- c(Completed = "built", Operational = "built", "Under Construction" = "construction", Announced = "announced")
  x <- cmfdi[cmfdi$status %in% names(s_map), ]
  x <- x[!is.na(x$capital_usd_m), ]   # undisclosed capital is not counted (reported in the notes)
  x$status2 <- unname(s_map[x$status])
  x$usd_bn <- x$capital_usd_m * x$attribution_weight / 1000
  tot <- sort(tapply(x$usd_bn, x$home_iso3, sum), decreasing = TRUE)
  keep <- names(tot)[seq_len(min(top, length(tot)))]
  x$group <- group_of(x$home_iso3)
  x$who <- ifelse(x$home_iso3 %in% keep, x$home_iso3,
                  ifelse(x$group == "trusted", "Other trusted", ifelse(x$group == "CHN", "CHN", "Other")))
  a <- stats::aggregate(usd_bn ~ who + status2, x, sum)
  a$group <- ifelse(a$who %in% keep, group_of(a$who), ifelse(a$who == "Other trusted", "trusted", "nonaligned"))
  a$label <- ifelse(a$who %in% names(cnames), unname(cnames[a$who]), a$who)
  a$n_projects <- as.integer(table(x$who, x$status2)[cbind(a$who, a$status2)])
  a$status2 <- factor(a$status2, levels = c("built", "construction", "announced"))
  a
}

# Status fills: operating solid group colour; ramping 70%; construction 40% tint; announced hollow (outline only).
fig10_mix <- function(col, w, bg = YF_INK[["surface"]]) {
  a <- grDevices::col2rgb(col) / 255; b <- grDevices::col2rgb(bg) / 255
  m <- a * w + b * (1 - w); grDevices::rgb(m[1, ], m[2, ], m[3, ])
}

fig10b_cells_plot <- function(a, family = "", trusted_label = "Trusted partners") {
  lv <- c("nonaligned", "coercive", "trusted", "USA", "CHN")
  # Groups with no plant in the GCIM listing are not drawn (GCIM tracks a fixed set of economies: absence is a
  # coverage limit, not a measured zero).
  has <- tapply(a$value, a$group, sum); lv <- lv[lv %in% names(has)[has > 0]]
  a <- a[a$group %in% lv, ]
  a$group <- factor(a$group, levels = lv)
  a <- a[order(a$group, a$status), ]
  a$xmax <- stats::ave(a$value, a$group, FUN = cumsum); a$xmin <- a$xmax - a$value
  a$y <- as.integer(a$group)
  base <- unname(YF_GROUP[as.character(a$group)])
  w <- c(operating = 1, ramping = 0.62, construction = 0.32, announced = 0)[as.character(a$status)]
  a$fill <- ifelse(a$status == "announced", NA, mapply(fig10_mix, base, w))
  a$line <- base
  tot <- stats::aggregate(cbind(value, op = ifelse(status == "operating", value, 0)) ~ group, a, sum)
  tot$y <- as.integer(tot$group)
  tot$lab <- sprintf("%s GWh operating; %s GWh pipeline", format(round(tot$op), big.mark = ",", trim = TRUE),
                     format(round(tot$value - tot$op), big.mark = ",", trim = TRUE))
  ylab <- c(nonaligned = "Non-aligned", coercive = "Other potentially\ncoercive", trusted = trusted_label,
            USA = "United States", CHN = "China")
  xmax <- max(tot$value) * 1.02
  ggplot2::ggplot(a) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.34, ymax = y + 0.34, fill = fill, colour = line),
                       linewidth = 0.35) +
    ggplot2::geom_text(data = tot, ggplot2::aes(x = value, y = y, label = lab), hjust = -0.04, size = yf_pt(7),
                       family = family, colour = YF_INK[["secondary"]]) +
    ggplot2::scale_fill_identity(na.value = NA) + ggplot2::scale_colour_identity() +
    ggplot2::scale_y_continuous(breaks = seq_along(lv), labels = unname(ylab[lv]), expand = c(0.02, 0.02)) +
    ggplot2::scale_x_continuous(labels = function(x) format(x, big.mark = ","), expand = c(0, 0),
                                limits = c(0, max(tot$value) * 1.62), breaks = seq(0, 7000, 1000)) +
    yf_theme(base = 8, family = family, grid = "x") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.4, colour = YF_INK[["primary"]], lineheight = 0.9),
                   axis.text.x = ggplot2::element_text(size = 7)) +
    ggplot2::labs(x = NULL, y = NULL)
}

fig10b_fdi_plot <- function(a, family = "") {
  who_tot <- sort(tapply(a$usd_bn, a$label, sum))
  a$label <- factor(a$label, levels = names(who_tot))
  a <- a[order(a$label, a$status2), ]
  a$xmax <- stats::ave(a$usd_bn, a$label, FUN = cumsum); a$xmin <- a$xmax - a$usd_bn
  a$y <- as.integer(a$label)
  base <- unname(YF_GROUP[a$group])
  w <- c(built = 1, construction = 0.32, announced = 0)[as.character(a$status2)]
  a$fill <- ifelse(a$status2 == "announced", NA, mapply(fig10_mix, base, w))
  tot <- data.frame(label = names(who_tot), value = as.numeric(who_tot)); tot$y <- match(tot$label, levels(a$label))
  built <- tapply(ifelse(a$status2 == "built", a$usd_bn, 0), as.character(a$label), sum)
  tot$built <- as.numeric(built[tot$label])
  tot$lab <- sprintf("$%.1fbn (%.1fbn built)", tot$value, tot$built)
  ggplot2::ggplot(a) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.34, ymax = y + 0.34, fill = fill, colour = base),
                       linewidth = 0.35) +
    ggplot2::geom_text(data = tot, ggplot2::aes(x = value, y = y, label = lab), hjust = -0.05, size = yf_pt(7), family = family,
                       colour = YF_INK[["secondary"]]) +
    ggplot2::scale_fill_identity(na.value = NA) + ggplot2::scale_colour_identity() +
    ggplot2::scale_y_continuous(breaks = tot$y, labels = tot$label, expand = c(0.03, 0.03)) +
    ggplot2::scale_x_continuous(expand = c(0, 0), limits = c(0, max(tot$value) * 1.5), labels = function(x) paste0("$", x, "bn")) +
    yf_theme(base = 8, family = family, grid = "x") +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.4, colour = YF_INK[["primary"]]),
                   axis.text.x = ggplot2::element_text(size = 7)) +
    ggplot2::labs(x = NULL, y = NULL)
}

# Status key for chart B (operating solid / ramping / construction tint / announced hollow) in a neutral ink.
fig10b_key <- function(family = "", col = YF_INK[["secondary"]]) {
  k <- data.frame(x = c(0, 2.45, 4.6, 7.25), lab = c("Operating / built", "Ramping up", "Under construction", "Announced"),
                  w = c(1, 0.62, 0.32, 0))
  k$fill <- ifelse(k$w == 0, NA, mapply(fig10_mix, col, k$w))
  ggplot2::ggplot(k) +
    ggplot2::geom_rect(ggplot2::aes(xmin = x, xmax = x + 0.32, ymin = 0.2, ymax = 0.8, fill = fill), colour = col, linewidth = 0.35) +
    ggplot2::geom_text(ggplot2::aes(x = x + 0.42, y = 0.5, label = lab), hjust = 0, size = yf_pt(7), family = family, colour = YF_INK[["primary"]]) +
    ggplot2::scale_fill_identity(na.value = NA) +
    ggplot2::scale_x_continuous(limits = c(-0.05, 10.5), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(0, 6, 0, 10))
}
