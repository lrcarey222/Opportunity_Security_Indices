# Yards & Fences publication charts: shared NEIS chart style (pure, no IO).
#
# The look is the NEIS card used by the trade-fence explainer, Energy Strong and Chart of the Day packages
# (R/chart_of_day/cod_card.R on main): orange top bar, NEIS logo, orange rule, Roboto Medium headline, grey subtitle,
# the chart, a hairline and the source footer. Two grounds: "white" (NEIS ink scale) and "blue" (NEIS navy #001f3e
# with white type). Chart builders take every colour from YF_INK and YF_COL, which a script sets per ground with
#   list2env(yf_palette(ground), globalenv())
# so the same builder draws both grounds.
#
# Visual grammar used across all five chart families (keep it consistent):
#   observed           solid line / filled mark
#   forecast/scenario  dashed line / lighter fill
#   announced          hollow mark or outlined bar
#   realized/operating filled mark or solid bar
#   proposed policy    hollow / hatched;  enacted solid
#   missing / unknown  grey "n/a" placeholder (YF_COL[["missing"]]) - never drawn as zero
#   zero               an explicit 0 value (a tick or "0" label), distinct from missing
#   partial 2026       labelled "2026 YTD" or "2026 (Jan-<m>)" and drawn with the forecast/partial style

yf_palette <- function(ground = c("white", "blue")) {
  ground <- match.arg(ground)
  pick <- function(white, blue) if (ground == "white") white else blue
  ink <- switch(ground,
    white = c(primary = "#111827", secondary = "#374151", muted = "#6b7280", grid = "#e5e7eb", faint = "#f3f4f6",
              surface = "#ffffff", hairline = "#d1d5db", placeholder = "#9ca3af"),
    blue = c(primary = "#ffffff", secondary = "#d1d5db", muted = "#9ca3af", grid = "#14314d", faint = "#0e2a47",
             surface = "#001f3e", hairline = "#33506d", placeholder = "#7d8b99"))
  list(
    YF_GROUND = ground,
    YF_INK = ink,
    # The three yards, used identically on every exhibit (NEIS palette; separated by hue AND lightness so they survive
    # deuteranopia/protanopia; charts still pair colour with a direct label or shape - see YF_YARD_SHAPE).
    #   small  = security         NEIS orange (the alert colour)
    #   medium = competitiveness  NEIS deep blue
    #   large  = deployment       NEIS light teal
    #   none   = not assessed / insufficient evidence (neutral grey, drawn hatched or hollow where possible)
    #   mixed  = layers in more than one yard (roll-up only)
    YF_YARD = c(small = "#f58229", medium = pick("#016787", "#3fa5cd"), large = pick("#55c4c5", "#a8e3e0"),
                mixed = pick("#9c8fc4", "#b8acdf"), none = pick("#d1d5db", "#4a6179")),
    YF_YARD_TINT = c(small = pick("#fde6d4", "#4a3326"), medium = pick("#cfe3ea", "#123d5e"), large = pick("#dcf2f2", "#16455a"),
                     none = pick("#f3f4f6", "#0e2a47")),
    # Supplier groups (OSI classifications: trusted = the 64-economy trusted network; coercive = posture bloc rule;
    # China shown on its own where the data allow; non-aligned = neither). Never merge non-aligned into coercive.
    YF_GROUP = c(USA = pick("#1889b0", "#3fa5cd"), trusted = pick("#2a9d9e", "#55c4c5"), CHN = "#c2410c",
                 coercive = pick("#b8505e", "#e08a95"), nonaligned = pick("#6b7280", "#9ca3af"), all = pick("#111827", "#ffffff")),
    YF_TEXT_BASE = pick("black", "#ffffff"),
    # Consistent country colours across every family (colourblind-checked pairs: USA/CHN blue/orange, EU green,
    # JPN rose, KOR teal, IND purple, AUS gold). Others recede in grey.
    YF_COUNTRY = c(USA = pick("#1889b0", "#3fa5cd"), CHN = "#f58229", EU = pick("#7f9a1f", "#a3b63b"),
                    JPN = pick("#b8505e", "#e08a95"), KOR = pick("#2a9d9e", "#55c4c5"), IND = pick("#7b5aa6", "#b39ddb"),
                    AUS = pick("#c08a00", "#e6b422"), CAN = pick("#8c5a3c", "#c89a7a"), GBR = pick("#4b5563", "#cbd5e1"),
                    DEU = pick("#6b7f1a", "#c2d36b"), FRA = pick("#3b6fa0", "#8fb8de"), BRA = pick("#2e7d32", "#81c784"),
                    IDN = pick("#9e5a00", "#f0b46a"), VNM = pick("#a0522d", "#e3a07a"), THA = pick("#5d4037", "#bcaaa4"),
                    MEX = pick("#00695c", "#4db6ac"), TUR = pick("#ad1457", "#f48fb1"), ZAF = pick("#455a64", "#90a4ae"),
                    Other = pick("#9ca3af", "#5d7189"), World = pick("#374151", "#d1d5db")),
    # Series roles.
    YF_COL = c(
      accent = "#f58229", blue = pick("#1889b0", "#3fa5cd"), dark_blue = pick("#016787", "#b4e7fe"),
      green = pick("#7f9a1f", "#a3b63b"), teal = pick("#2a9d9e", "#55c4c5"), rose = pick("#b8505e", "#e08a95"),
      # chart family 2 categories
      financial = "#f58229", investment = pick("#1889b0", "#3fa5cd"), electricity = pick("#7f9a1f", "#a3b63b"),
      # energy commodities (family 1)
      oil = pick("#374151", "#e5e7eb"), gas = "#f58229", lng = pick("#b8505e", "#e08a95"), gasoline = pick("#1889b0", "#3fa5cd"),
      bev = pick("#1889b0", "#3fa5cd"), phev = pick("#55c4c5", "#55c4c5"), ev = pick("#016787", "#b4e7fe"),
      # generation technologies (family 3)
      coal = pick("#4b5563", "#9ca3af"), gas_gen = pick("#8c5a3c", "#c89a7a"), oil_gen = pick("#6b7280", "#7d8b99"),
      fossil = pick("#4b5563", "#9ca3af"), nuclear = pick("#7b5aa6", "#b39ddb"), hydro = pick("#016787", "#5fb8de"),
      other_clean = pick("#c08a00", "#e6b422"), geothermal = pick("#c08a00", "#e6b422"), bioenergy = pick("#6b7f1a", "#c2d36b"),
      solar = "#f5b829", wind = pick("#2a9d9e", "#55c4c5"), storage = pick("#b8505e", "#e08a95"),
      # status grammar (family 4)
      announced = pick("#9ca3af", "#7d8b99"), negotiation = pick("#d1d5db", "#5d7189"), signed = pick("#55c4c5", "#55c4c5"),
      implementation = pick("#1889b0", "#3fa5cd"), operational = "#f58229",
      # neutral roles
      other = pick("#9ca3af", "#5d7189"), other_line = pick("#9ca3af", "#7d8b99"), missing = pick("#e5e7eb", "#14314d"),
      missing_line = pick("#9ca3af", "#7d8b99"), zero = pick("#6b7280", "#9ca3af"), track = pick("#e5e7eb", "#14314d"),
      callout_fill = pick("#fdf1e7", "#0b3157"), event = pick("#b8505e", "#e08a95")),
    # Sequential scale for heatmaps (low -> high), readable on both grounds.
    YF_SEQ = if (ground == "white") c("#f3f4f6", "#c6e3ef", "#7cc0db", "#1889b0", "#016787", "#001f3e")
              else c("#0e2a47", "#14456b", "#1b6a96", "#3fa5cd", "#8fd0ea", "#e6f6fd"),
    # Diverging (negative orange, positive blue), centre = ground-neutral.
    YF_DIV = if (ground == "white") c("#b45309", "#f58229", "#fbd3b0", "#f3f4f6", "#b4dcec", "#1889b0", "#016787")
              else c("#fbbf77", "#f58229", "#7a4a2a", "#14314d", "#1b6a96", "#3fa5cd", "#b4e7fe")
  )
}
list2env(yf_palette("white"), environment())

# Country display names used on every chart.
YF_COUNTRY_NAME <- c(USA = "United States", CHN = "China", EU = "European Union", JPN = "Japan", KOR = "South Korea",
                      IND = "India", AUS = "Australia", CAN = "Canada", GBR = "United Kingdom", DEU = "Germany", FRA = "France",
                      ITA = "Italy", BRA = "Brazil", IDN = "Indonesia", VNM = "Vietnam", THA = "Thailand", MYS = "Malaysia",
                      PHL = "Philippines", MEX = "Mexico", TUR = "Türkiye", ZAF = "South Africa", SAU = "Saudi Arabia",
                      ARG = "Argentina", RUS = "Russia", NOR = "Norway", SGP = "Singapore", TWN = "Taiwan", NZL = "New Zealand",
                      CHL = "Chile", PAK = "Pakistan", BGD = "Bangladesh", World = "World")
YF_COUNTRY_SHORT <- c(USA = "US", CHN = "China", EU = "EU", JPN = "Japan", KOR = "Korea", IND = "India", AUS = "Australia",
                       CAN = "Canada", GBR = "UK", DEU = "Germany", FRA = "France", ITA = "Italy", BRA = "Brazil",
                       IDN = "Indonesia", VNM = "Vietnam", THA = "Thailand", MEX = "Mexico", TUR = "Türkiye",
                       ZAF = "South Africa", SAU = "Saudi Arabia", ARG = "Argentina", RUS = "Russia")

# Colour for a vector of country codes (anything unknown -> Other).
yf_country_col <- function(iso) {
  out <- unname(YF_COUNTRY[iso]); out[is.na(out)] <- YF_COUNTRY[["Other"]]; out
}

yf_pt <- function(x) x / ggplot2::.pt

# House ggplot theme (the explainer's tfe_theme / es_theme), sized for the 6.5-inch card body.
yf_theme <- function(base = 9.5, family = "", grid = c("y", "x", "both", "none")) {
  grid <- match.arg(grid)
  gl <- ggplot2::element_line(colour = YF_INK[["grid"]], linewidth = 0.3)
  bl <- ggplot2::element_blank()
  ggplot2::theme_minimal(base_size = base, base_family = family) +
    ggplot2::theme(
      panel.grid.minor = bl,
      panel.grid.major.x = if (grid %in% c("x", "both")) gl else bl,
      panel.grid.major.y = if (grid %in% c("y", "both")) gl else bl,
      axis.text = ggplot2::element_text(colour = YF_INK[["secondary"]]),
      axis.title = ggplot2::element_text(colour = YF_INK[["secondary"]], size = ggplot2::rel(0.92)),
      axis.ticks = bl,
      strip.text = ggplot2::element_text(colour = YF_INK[["primary"]], face = "bold", hjust = 0, size = ggplot2::rel(1)),
      legend.position = "top", legend.justification = "left", legend.title = bl,
      legend.text = ggplot2::element_text(colour = YF_INK[["primary"]], size = ggplot2::rel(0.95)),
      legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.margin = ggplot2::margin(0, 0, 2, -4),
      legend.key.size = ggplot2::unit(0.8, "lines"),
      text = ggplot2::element_text(colour = YF_INK[["primary"]]),
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      panel.background = ggplot2::element_rect(fill = NA, colour = NA),
      plot.margin = ggplot2::margin(4, 14, 2, 8))
}

# Label formatters.
yf_usd <- function(x, digits = 0) ifelse(is.na(x), NA_character_,
  ifelse(abs(x) >= 1e12, sprintf(paste0("$%.", max(digits, 1), "ftn"), x / 1e12),
  ifelse(abs(x) >= 1e9, sprintf(paste0("$%.", digits, "fbn"), x / 1e9),
  ifelse(abs(x) >= 1e6, sprintf("$%.0fm", x / 1e6),
  ifelse(abs(x) >= 1e3, sprintf("$%.0fk", x / 1e3), sprintf("$%.0f", x))))))
yf_pct <- function(x, digits = 0) ifelse(is.na(x), NA_character_, sprintf(paste0("%.", digits, "f%%"), 100 * x))
yf_signed_pct <- function(x, digits = 0) ifelse(is.na(x), NA_character_, sprintf(paste0("%+.", digits, "f%%"), 100 * x))

# Event marker data: verified dates only (callers pass the events they have verified, with a source).
yf_event_layer <- function(events, y = Inf, family = "", size = 7) {
  if (is.null(events) || !nrow(events)) return(list())
  list(ggplot2::geom_vline(data = events, ggplot2::aes(xintercept = date), colour = YF_COL[["event"]], linewidth = 0.35,
                           linetype = "22"),
       ggplot2::geom_text(data = events, ggplot2::aes(x = date, y = y, label = label), colour = YF_COL[["event"]], hjust = -0.04,
                          vjust = 1.2, size = yf_pt(size), family = family, inherit.aes = FALSE, lineheight = 0.9))
}

# Herfindahl-Hirschman concentration of a non-negative vector (0-1; NA when all missing or zero).
yf_hhi <- function(x) { x <- x[!is.na(x) & x > 0]; if (!length(x)) return(NA_real_); s <- x / sum(x); sum(s^2) }
# Cosine similarity of two non-negative vectors (NA-safe: pairs with a missing side are dropped).
yf_cosine <- function(a, b) { k <- !is.na(a) & !is.na(b); a <- a[k]; b <- b[k]
  if (!length(a) || sum(a^2) == 0 || sum(b^2) == 0) return(NA_real_); sum(a * b) / sqrt(sum(a^2) * sum(b^2)) }
# Index a series to the mean of its base-period values (=100). NA when the base is missing or non-positive.
yf_index <- function(x, base_mask) { b <- mean(x[base_mask], na.rm = TRUE); if (!is.finite(b) || b <= 0) return(rep(NA_real_, length(x))); 100 * x / b }

# ---- Yards & Fences vocabulary -------------------------------------------------------------------------------------
YF_YARD_LABEL <- c(small = "Small yard: security", medium = "Medium yard: competitiveness",
                   large = "Large yard: deployment", mixed = "Mixed (layers differ)", none = "Not assessed")
YF_YARD_SHORT <- c(small = "Security", medium = "Competitiveness", large = "Deployment", mixed = "Mixed", none = "Not assessed")
# Redundant shape encoding for point charts (filled shapes 21-25 take fill).
YF_YARD_SHAPE <- c(small = 24, medium = 21, large = 22, mixed = 23, none = 4)
YF_GROUP_LABEL <- c(USA = "United States", trusted = "Trusted partners", CHN = "China",
                    coercive = "Potentially coercive suppliers", nonaligned = "Non-aligned suppliers", all = "All suppliers")
# Explorer stage order (six-stage taxonomy) and technology order.
YF_STAGES <- c("Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery")
YF_STAGE_LABEL <- c(Extraction = "Extraction", Refining = "Refining & processing", Components = "Components",
                    Assembly = "Assembly & equipment", Deployment = "Deployment", Recovery = "Recovery")
