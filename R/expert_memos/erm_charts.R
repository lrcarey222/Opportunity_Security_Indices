# Expert review memos: exhibits (pure; ggplot objects, no IO).
#
# Each erm_ex_<type>(spec, ctx) returns list(plot, height (inches at 7 in wide), alt, units, year, definitions,
# sources, keys). `ctx` is the table bundle scripts/83 assembles (cells, details, layers, summ, obs, nodes,
# roles, names_map, mineral_demand, brief_cfg). Colors follow config/country_brief.yml charts.colors (the
# Explorer's choice colors); text is Arial-compatible so the SVGs render the same in every viewer.

ERM_INK <- "#111827"; ERM_MUTED <- "#4b5563"; ERM_RULE <- "#d1d5db"
ERM_GROUP_COLORS <- c("China" = "#f58229", "Core members" = "#1889b0", "Partners" = "#55c4c5", "Rest of world" = "#c5cad3")

erm_theme <- function(base = 8.5) {
  ggplot2::theme_minimal(base_size = base, base_family = "sans") +
    ggplot2::theme(
      text = ggplot2::element_text(color = ERM_INK), axis.text = ggplot2::element_text(color = ERM_MUTED),
      panel.grid.minor = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(color = "#eceef1", linewidth = 0.3),
      legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_blank(),
      legend.key.size = ggplot2::unit(9, "pt"), legend.margin = ggplot2::margin(0, 0, 0, 0),
      plot.margin = ggplot2::margin(4, 8, 2, 2), axis.title = ggplot2::element_text(size = base - 0.5, color = ERM_MUTED))
}

erm_choice_colors <- function(ctx) {
  cc <- ctx$brief_cfg$charts$colors
  c("Secure" = cc$secure, "Preserve" = cc$preserve, "Catch Up" = cc$catch_up, "Partner" = cc$partner,
    "High deployment priority" = cc$deploy_high, "Medium deployment priority" = cc$deploy_medium,
    "Low deployment priority" = cc$deploy_low, "Watch" = "#e5e7eb", "Not assessed" = "#ffffff")
}

erm_choice_text <- function(choice) ifelse(choice %in% c("Preserve"), "#ffffff", ERM_INK)

erm_wrap <- function(x, w = 28) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")

erm_stage_label <- function(ctx, tech, stage) {
  ph <- ctx$core$meta$phrases[[paste(tech, stage, sep = "|")]]
  if (is.null(ph)) stage else erm_cap(ph)
}

erm_measure_label <- function(var, year) {
  switch(var,
         "manufacturing.share_now" = paste("operating capacity", year),
         "manufacturing.share_2030" = paste("announced capacity", year),
         "trade.atlas_share" = paste("world exports", year),
         "production.mining" = paste("mine production", year),
         "production.refining" = paste("refined production", year),
         "investment.annual" = paste("investment", year),
         "production.uranium" = paste("uranium mine production", year),
         "resources.uranium_resources" = paste("identified uranium resources", year),
         "production.mine_usgs" = paste("mine production (USGS)", year),
         "production.mining_ei" = paste("mine production (EI)", year),
         "resources.mineral_reserves" = paste("mineral reserves", year),
         "manufacturing.capacity_now" = paste("operating capacity", year),
         paste(var, year))
}

# 1. Who supplies each step: China, trusted core members, partners and the rest of the world.
erm_ex_supply_structure <- function(spec, ctx) {
  rows <- spec$rows
  if (is.null(rows)) {
    tech <- spec$tech
    st <- spec$stages %||% c("Extraction", "Refining", "Components", "Assembly", "Recovery")
    rows <- lapply(st, function(s) {
      item <- paste(erm_slug(tech), tolower(s), sep = "-")
      have <- ctx$summ[ctx$summ$item == item & ctx$summ$eu_mode == "members", , drop = FALSE]
      pick <- if (any(have$var == "manufacturing.share_now")) list(var = "manufacturing.share_now", year = max(have$year[have$var == "manufacturing.share_now"]))
              else if (any(have$var == "trade.atlas_share")) list(var = "trade.atlas_share", year = max(have$year[have$var == "trade.atlas_share"]))
              else NULL
      if (is.null(pick)) return(NULL)
      list(item = item, var = pick$var, year = pick$year, label = erm_stage_label(ctx, tech, s))
    })
    rows <- Filter(Negate(is.null), rows)
  }
  d <- do.call(rbind, lapply(rows, function(r) {
    x <- ctx$summ[ctx$summ$item == r$item & ctx$summ$var == r$var & ctx$summ$year == r$year & ctx$summ$eu_mode == "members", , drop = FALSE]
    if (!nrow(x)) return(NULL)
    lab <- paste0(r$label, "\n(", erm_measure_label(r$var, r$year), ")")
    data.frame(row = lab, group = names(ERM_GROUP_COLORS), share = c(x$china, x$core, x$partner, max(0, 1 - x$china - x$core - x$partner)),
               stringsAsFactors = FALSE)
  }))
  d$row <- factor(d$row, levels = rev(unique(d$row)))
  d$group <- factor(d$group, levels = names(ERM_GROUP_COLORS))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = share, y = row, fill = group)) +
    ggplot2::geom_col(width = 0.68, color = "white", linewidth = 0.3, position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_text(data = d[d$share >= 0.06, ], ggplot2::aes(label = erm_fmt_pct(share)), position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE),
                       size = 2.6, color = ifelse(d$group[d$share >= 0.06] %in% c("Core members"), "white", ERM_INK)) +
    ggplot2::scale_fill_manual(values = ERM_GROUP_COLORS) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(100 * x, "%"), expand = c(0, 0), limits = c(0, 1.0001)) +
    ggplot2::labs(x = "Share of world total", y = NULL) + erm_theme()
  vars <- unique(vapply(rows, function(r) r$var, ""))
  list(plot = p, height = 0.55 + 0.42 * length(rows),
       alt = "Stacked bars of world supply shares by supply-chain step: China, trusted core members, partners and the rest of the world.",
       units = "share of the world total of the measure named under each step",
       year = paste(unique(vapply(rows, function(r) as.character(r$year), "")), collapse = " and "),
       definitions = "Core members and partners form the trusted network; operating capacity counts plants by location, not owner; export shares use the step's HS6 basket, which can include products outside the technology.",
       sources = unique(c(vapply(vars, function(v) ctx$src_of_var[[v]] %||% "", ""), "posture")), keys = character())
}

# 2. Operating versus announced manufacturing capacity, by economy (plant location).
erm_ex_capacity_shift <- function(spec, ctx) {
  item <- spec$item
  o <- ctx$obs[ctx$obs$item == item & ctx$obs$var %in% c("manufacturing.share_now", "manufacturing.share_2030") & !ctx$obs$geo %in% "EUU", , drop = FALSE]
  now <- o[o$var == "manufacturing.share_now", c("geo", "value")]
  fut <- o[o$var == "manufacturing.share_2030", c("geo", "value")]
  m <- merge(stats::setNames(now, c("geo", "now")), stats::setNames(fut, c("geo", "fut")), all = TRUE)
  m[is.na(m)] <- 0
  m <- m[order(-pmax(m$now, m$fut)), ]
  m <- utils::head(m, spec$top %||% 10)
  m$name <- erm_country_name(m$geo, ctx$short_names)
  m$name <- factor(m$name, levels = rev(m$name))
  long <- rbind(data.frame(name = m$name, share = m$now, when = "Operating, 2025"),
                data.frame(name = m$name, share = m$fut, when = "Announced to 2030 (if all built)"))
  p <- ggplot2::ggplot(m, ggplot2::aes(y = name)) +
    ggplot2::geom_segment(ggplot2::aes(x = now, xend = fut, yend = name), color = "#9ca3af", linewidth = 0.6) +
    ggplot2::geom_point(data = long, ggplot2::aes(x = share, color = when), size = 2.4) +
    ggplot2::geom_text(ggplot2::aes(x = pmax(now, fut), label = paste0(erm_fmt_pct(now), " \u2192 ", erm_fmt_pct(fut))), hjust = -0.15, size = 2.5, color = ERM_MUTED) +
    ggplot2::scale_color_manual(values = c("Operating, 2025" = "#111827", "Announced to 2030 (if all built)" = "#f58229")) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(100 * x, "%"), expand = ggplot2::expansion(mult = c(0.01, 0.22))) +
    ggplot2::labs(x = "Share of world manufacturing capacity", y = NULL) + erm_theme()
  list(plot = p, height = 0.6 + 0.24 * nrow(m),
       alt = "Dot plot of each economy's share of world manufacturing capacity, operating in 2025 and announced to 2030.",
       units = "share of world manufacturing capacity (plant location)", year = "2025 (operating) and 2030 (announced pipeline)",
       definitions = "Announced capacity adds projects under construction, announced and paused to operating plants and assumes all are built; it is a pipeline, not a forecast.",
       sources = c(ctx$src_of_var[["manufacturing.share_now"]]), keys = character())
}

# 3. Annual manufacturing investment by origin group.
erm_ex_investment_trend <- function(spec, ctx) {
  x <- ctx$summ[ctx$summ$item == spec$item & ctx$summ$var == "investment.annual" & ctx$summ$eu_mode == "members", , drop = FALSE]
  x <- x[order(x$year), ]
  d <- do.call(rbind, lapply(seq_len(nrow(x)), function(i) data.frame(
    year = x$year[i], group = names(ERM_GROUP_COLORS),
    usd = x$W[i] * c(x$china[i], x$core[i], x$partner[i], max(0, 1 - x$china[i] - x$core[i] - x$partner[i])))))
  d$group <- factor(d$group, levels = rev(names(ERM_GROUP_COLORS)))
  tot <- stats::aggregate(usd ~ year, d, sum)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = factor(year), y = usd, fill = group)) +
    ggplot2::geom_col(width = 0.7, color = "white", linewidth = 0.25) +
    ggplot2::geom_text(data = tot, ggplot2::aes(x = factor(year), y = usd, label = erm_fmt_num(usd, 0), fill = NULL), vjust = -0.4, size = 2.5, color = ERM_MUTED) +
    ggplot2::scale_fill_manual(values = ERM_GROUP_COLORS, breaks = names(ERM_GROUP_COLORS)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.1))) +
    ggplot2::labs(x = NULL, y = "US$ billion (2024 prices)") + erm_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_line(color = "#eceef1", linewidth = 0.3), panel.grid.major.x = ggplot2::element_blank())
  list(plot = p, height = 2.5, alt = "Stacked columns of annual investment by year and the location group of the project.",
       units = "US$ billion, 2024 prices", year = paste(range(x$year), collapse = "-"),
       definitions = spec$definitions %||% "Investment is capital spending on manufacturing plants by plant location (Clean Investment Monitor).",
       sources = c(ctx$src_of_var[["investment.annual"]]), keys = character())
}

# 4. Specialization matrix: economies x steps of one technology, colored by choice, labeled with Competitive Position.
erm_ex_choice_matrix <- function(spec, ctx) {
  tech <- spec$tech
  isos <- unlist(spec$countries)
  st <- spec$stages %||% c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
  x <- ctx$cells[ctx$cells$tech == tech & ctx$cells$iso3 %in% isos & ctx$cells$stage %in% st, , drop = FALSE]
  x$name <- erm_country_name(x$iso3, ctx$short_names)
  x$name <- factor(x$name, levels = rev(erm_country_name(isos, ctx$short_names)))
  x$col <- factor(vapply(x$stage, function(s) erm_wrap(erm_stage_label(ctx, tech, s), 16), ""),
                  levels = vapply(st, function(s) erm_wrap(erm_stage_label(ctx, tech, s), 16), ""))
  x$lab <- ifelse(is.na(x$cp) | x$stage == "Deployment", "", erm_fmt_score(x$cp))
  x$frag <- x$robust %in% c("fragile", "sensitive")
  cols <- erm_choice_colors(ctx)
  p <- ggplot2::ggplot(x, ggplot2::aes(x = col, y = name)) +
    ggplot2::geom_tile(ggplot2::aes(fill = choice), color = "white", linewidth = 0.8) +
    ggplot2::geom_tile(data = x[x$frag, ], fill = NA, color = ERM_INK, linewidth = 0.35, linetype = "22", width = 0.92, height = 0.86) +
    ggplot2::geom_text(ggplot2::aes(label = lab), size = 2.5, color = erm_choice_text(x$choice)) +
    ggplot2::scale_fill_manual(values = cols, breaks = intersect(names(cols), unique(x$choice)), drop = TRUE) +
    ggplot2::scale_x_discrete(position = "top") + ggplot2::labs(x = NULL, y = NULL) + erm_theme() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom", axis.text.x = ggplot2::element_text(size = 7, color = ERM_INK)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2))
  list(plot = p, height = 1.25 + 0.2 * length(isos),
       alt = sprintf("Matrix of %d economies by the supply-chain steps of %s, colored by strategic choice and labeled with Competitive Position.", length(isos), tech),
       units = "Competitive Position, 0-100 (a rank among economies that supply the step; no label where not measured)", year = paste0("data release of ", ctx$meta$posture_date),
       definitions = "Cell color is the economy's own strategic choice for the step under the Explorer's rules; a dashed outline marks a choice that is sensitive or fragile to the decision thresholds in the review robustness tests. China is shown for reference; its choices are computed by the same rules and are not recommendations.",
       sources = c("posture", "robust"), keys = character())
}

# 5. Strategy map of one economy: technologies x steps.
erm_ex_country_map <- function(spec, ctx) {
  iso <- spec$iso3
  x <- ctx$cells[ctx$cells$iso3 == iso, , drop = FALSE]
  techs <- unlist(ctx$core$meta$techs)
  st <- unlist(ctx$core$meta$stages)
  x$tech <- factor(x$tech, levels = rev(techs))
  x$stage <- factor(x$stage, levels = st, labels = c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery"))
  x$lab <- ifelse(x$choice == "Not assessed", "n.a.", ifelse(is.na(x$cp) | x$stage == "Deployment", "", erm_fmt_score(x$cp)))
  x$frag <- x$robust %in% c("fragile", "sensitive")
  cols <- erm_choice_colors(ctx)
  p <- ggplot2::ggplot(x, ggplot2::aes(x = stage, y = tech)) +
    ggplot2::geom_tile(ggplot2::aes(fill = choice), color = "white", linewidth = 0.8) +
    ggplot2::geom_tile(data = x[x$frag, ], fill = NA, color = ERM_INK, linewidth = 0.35, linetype = "22", width = 0.92, height = 0.86) +
    ggplot2::geom_text(ggplot2::aes(label = lab), size = 2.5, color = ifelse(x$choice == "Not assessed", "#9ca3af", erm_choice_text(x$choice))) +
    ggplot2::scale_fill_manual(values = cols, breaks = intersect(names(cols), unique(x$choice))) +
    ggplot2::scale_x_discrete(position = "top") + ggplot2::labs(x = NULL, y = NULL) + erm_theme() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom", axis.text.x = ggplot2::element_text(color = ERM_INK)) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2))
  list(plot = p, height = 3.6, alt = sprintf("Strategy map of %s: eleven technologies by six supply-chain stages, colored by strategic choice.", erm_country_name(iso, ctx$short_names)),
       units = "Competitive Position, 0-100 (rank among economies that supply the step)", year = paste0("data release of ", ctx$meta$posture_date),
       definitions = "Cell color is the strategic choice under the Explorer's rules; n.a. marks steps without the data for a choice; a dashed outline marks a choice that is sensitive or fragile in the review robustness tests.",
       sources = c("posture", "robust"), keys = character())
}

# 6. Strategic Industrial Value vs Competitive Position for one economy's producing steps.
erm_ex_value_position <- function(spec, ctx) {
  iso <- spec$iso3
  x <- ctx$cells[ctx$cells$iso3 == iso & ctx$cells$stage != "Deployment" & !is.na(ctx$cells$cp) & !is.na(ctx$cells$siv), , drop = FALSE]
  x$step_l <- erm_wrap(x$step, 22)
  lab <- x[x$choice %in% c("Secure", "Preserve", "Catch Up") | x$siv >= 0.7 | x$cp >= 0.85, , drop = FALSE]
  lab <- utils::head(lab[order(-(lab$siv + lab$cp)), ], spec$labels %||% 14)
  cols <- erm_choice_colors(ctx); cols["Watch"] <- "#9ca3af"
  p <- ggplot2::ggplot(x, ggplot2::aes(x = 100 * siv, y = 100 * cp)) +
    ggplot2::geom_vline(xintercept = 60, linetype = "22", color = "#9ca3af", linewidth = 0.3) +
    ggplot2::geom_hline(yintercept = 75, linetype = "22", color = "#9ca3af", linewidth = 0.3) +
    ggplot2::geom_point(ggplot2::aes(fill = choice), shape = 21, size = 2.6, color = ERM_INK, stroke = 0.25) +
    ggrepel::geom_text_repel(data = lab, ggplot2::aes(label = step_l), size = 2.2, color = ERM_INK, lineheight = 0.85,
                             min.segment.length = 0.1, segment.color = "#9ca3af", segment.size = 0.2, max.overlaps = 40, seed = 1) +
    ggplot2::scale_fill_manual(values = cols, breaks = intersect(names(cols), unique(x$choice))) +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0.01, 0.01)) + ggplot2::scale_y_continuous(limits = c(0, 100), expand = c(0.01, 0.01)) +
    ggplot2::labs(x = "Strategic Industrial Value (0-100; bar at 60)", y = "Competitive Position (0-100; top quarter at 75)") + erm_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_line(color = "#eceef1", linewidth = 0.3))
  list(plot = p, height = 3.5, alt = sprintf("Scatter of %s's producing supply-chain steps by Strategic Industrial Value and Competitive Position, colored by choice.", erm_country_name(iso, ctx$short_names)),
       units = "scores 0-100", year = paste0("data release of ", ctx$meta$posture_date),
       definitions = "Strategic Industrial Value combines market, industrial-commons and future-option value (market size alone is capped below the bar); Competitive Position ranks the economy among those that supply the step. Both are NEIS model scores, not measured outputs.",
       sources = c("posture"), keys = character())
}

# 7. Clean-technology mineral demand, IEA Stated Policies, as a multiple of 2025.
erm_ex_mineral_demand <- function(spec, ctx) {
  md <- ctx$mineral_demand
  mins <- unlist(spec$minerals)
  x <- md[md$mineral %in% mins & md$label == "Total clean technologies", , drop = FALSE]
  base <- x[x$scenario == "observed", c("mineral", "kt")]
  x <- x[x$scenario != "observed", ]
  x$mult <- x$kt / base$kt[match(x$mineral, base$mineral)]
  x$name <- tools::toTitleCase(gsub("-", " ", x$mineral))
  x$year <- factor(x$year)
  p <- ggplot2::ggplot(x, ggplot2::aes(x = name, y = mult, fill = year)) +
    ggplot2::geom_hline(yintercept = 1, color = ERM_MUTED, linewidth = 0.3) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(erm_fmt_num(mult, 1), "x")), position = ggplot2::position_dodge(width = 0.75), vjust = -0.4, size = 2.3, color = ERM_MUTED) +
    ggplot2::scale_fill_manual(values = c("2030" = "#b4e7fe", "2035" = "#55c4c5", "2040" = "#1889b0")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(x = NULL, y = "Clean-technology demand, multiple of 2025") + erm_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_line(color = "#eceef1", linewidth = 0.3), panel.grid.major.x = ggplot2::element_blank())
  list(plot = p, height = 2.4, alt = "Grouped columns of projected clean-technology mineral demand in 2030, 2035 and 2040 as a multiple of 2025.",
       units = "multiple of 2025 demand", year = "2025 (observed) to 2040 (projection)",
       definitions = "IEA Stated Policies Scenario, demand from clean technologies only (the Total clean technologies line of the IEA Global Critical Minerals Outlook); a scenario projection, not a forecast.",
       sources = c("iea_cm"), keys = character())
}

# 8. Capability versus recorded policy priority for one economy's producing steps.
erm_ex_policy_capability <- function(spec, ctx) {
  iso <- spec$iso3
  c0 <- ctx$cells[ctx$cells$iso3 == iso & !ctx$cells$stage %in% c("Deployment") & !is.na(ctx$cells$cp), , drop = FALSE]
  d0 <- ctx$details[ctx$details$iso3 == iso, c("tech", "stage", "policy_priority", "policy_alignment")]
  x <- merge(c0, d0, by = c("tech", "stage"))
  x <- x[!is.na(x$policy_priority) & x$choice != "Not assessed", , drop = FALSE]
  x$step_l <- erm_wrap(x$step, 22)
  lab <- x[(x$cp >= 0.75 & x$policy_priority < 0.4) | (x$cp < 0.4 & x$policy_priority >= 0.75) | x$choice %in% c("Secure", "Preserve"), , drop = FALSE]
  lab <- utils::head(lab[order(-abs(lab$cp - lab$policy_priority)), ], spec$labels %||% 12)
  cols <- erm_choice_colors(ctx); cols["Watch"] <- "#9ca3af"
  p <- ggplot2::ggplot(x, ggplot2::aes(x = 100 * cp, y = 100 * policy_priority)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "22", color = "#9ca3af", linewidth = 0.3) +
    ggplot2::geom_point(ggplot2::aes(fill = choice), shape = 21, size = 2.5, color = ERM_INK, stroke = 0.25) +
    ggrepel::geom_text_repel(data = lab, ggplot2::aes(label = step_l), size = 2.2, color = ERM_INK, lineheight = 0.85, min.segment.length = 0.1,
                             segment.color = "#9ca3af", segment.size = 0.2, max.overlaps = 40, seed = 2) +
    ggplot2::scale_fill_manual(values = cols, breaks = intersect(names(cols), unique(x$choice))) +
    ggplot2::scale_x_continuous(limits = c(0, 100)) + ggplot2::scale_y_continuous(limits = c(0, 100)) +
    ggplot2::labs(x = "Competitive Position (0-100)", y = "Recorded policy priority (rank within the economy, 0-100)") + erm_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_line(color = "#eceef1", linewidth = 0.3))
  list(plot = p, height = 3.4, alt = sprintf("Scatter of %s's producing steps by Competitive Position and recorded policy priority, colored by choice.", erm_country_name(iso, ctx$short_names)),
       units = "scores 0-100", year = "policy records to October 2026; positions 2022-2024 benchmark",
       definitions = "Recorded policy priority ranks the steps within the economy by the industrial-policy interventions recorded for them (support, protection, momentum); it is a within-economy rank, not a level, and it never decides a choice. Points far above the diagonal are where policy attention exceeds measured position; far below, where a position receives little recorded attention.",
       sources = c("posture", "policy"), keys = character())
}

# 9. Import exposure: China's share of the economy's imports, by step, for the steps with the highest import dependence.
erm_ex_import_exposure <- function(spec, ctx) {
  iso <- spec$iso3
  d0 <- ctx$details[ctx$details$iso3 == iso & !ctx$details$stage %in% "Deployment", , drop = FALSE]
  c0 <- ctx$cells[ctx$cells$iso3 == iso, c("tech", "stage", "choice", "step")]
  x <- merge(d0, c0, by = c("tech", "stage"))
  x <- x[!is.na(x$china_import_share) & !is.na(x$import_dependence), , drop = FALSE]
  x <- utils::head(x[order(-x$china_import_share * pmin(1, x$import_dependence)), ], spec$top %||% 12)
  x$step_l <- factor(erm_cap(x$step), levels = rev(erm_cap(x$step)))
  cols <- erm_choice_colors(ctx); cols["Watch"] <- "#9ca3af"
  p <- ggplot2::ggplot(x, ggplot2::aes(y = step_l)) +
    ggplot2::geom_col(ggplot2::aes(x = china_import_share, fill = choice), width = 0.65) +
    ggplot2::geom_text(ggplot2::aes(x = china_import_share, label = paste0(erm_fmt_pct(china_import_share), "  (import reliance ", erm_fmt_pct(pmin(1, import_dependence)), ")")),
                       hjust = -0.05, size = 2.3, color = ERM_MUTED) +
    ggplot2::scale_fill_manual(values = cols, breaks = intersect(names(cols), unique(x$choice))) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(100 * v, "%"), limits = c(0, 1.45), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
    ggplot2::labs(x = "China's share of the economy's imports of the step", y = NULL) + erm_theme()
  list(plot = p, height = 0.7 + 0.23 * nrow(x), alt = sprintf("Bars of China's share of %s's imports by supply-chain step, colored by choice.", erm_country_name(iso, ctx$short_names)),
       units = "share of the economy's imports of the step's HS6 basket; import reliance = imports / apparent use, capped at 100%", year = "2022-2024 benchmark",
       definitions = "Import exposure is not a security vulnerability by itself: the Secure test also needs concentration, hard substitution, long reconstitution or control from abroad.",
       sources = c("comtrade", "posture"), keys = character())
}

erm_exhibit <- function(spec, ctx) {
  f <- switch(spec$type,
              supply_structure = erm_ex_supply_structure, capacity_shift = erm_ex_capacity_shift,
              investment_trend = erm_ex_investment_trend, choice_matrix = erm_ex_choice_matrix,
              country_map = erm_ex_country_map, value_position = erm_ex_value_position,
              mineral_demand = erm_ex_mineral_demand, policy_capability = erm_ex_policy_capability,
              import_exposure = erm_ex_import_exposure,
              stop("unknown exhibit type ", spec$type))
  f(spec, ctx)
}
