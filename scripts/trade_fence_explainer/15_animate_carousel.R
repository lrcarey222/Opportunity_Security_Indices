source(local({
  resolve_bootstrap_path <- function() {
    candidate_starts <- character()
    fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (length(fa) > 0) candidate_starts <- c(candidate_starts, dirname(sub("^--file=", "", fa[1])))
    candidate_starts <- unique(c(candidate_starts, getwd()))
    for (start in candidate_starts) {
      d <- normalizePath(start, winslash = "/", mustWork = FALSE)
      while (dirname(d) != d) {
        bootstrap <- file.path(d, "scripts", "utils", "bootstrap.R")
        if (file.exists(bootstrap)) return(bootstrap)
        d <- dirname(d)
      }
    }
    stop("Unable to resolve script path for bootstrap.")
  }
  resolve_bootstrap_path()
}))

# Animated NEIS cards for a LinkedIn carousel: each chart as a 1080 x 1350 px (4:5) Chart of the Day card whose chart
# builds up over TFE_SOCIAL$anim_seconds and then holds. Writes, per ground, <output_dir>/carousel/<ground>/<chart>.mp4
# (H.264, 24 fps), <chart>.gif (540 px wide, 12 fps), <chart>_still.png (the final frame) and carousel_stills.pdf (the
# stills as one document, for a LinkedIn document post, which cannot animate). Same data as 02_draw_charts.R; the
# headline is the chart's, the subtitle its first sentences, the footer its source line.
# Options: --charts=00a,00b,00c  --ground=blue|white|both  --preview (five stills per chart, no video).
# OPSI_TFE_ANIM_DIR overrides the output folder (for test renders). Needs ragg, av (bundles FFmpeg) and magick.

for (f in c("explainer_data.R", "explainer_charts.R", "trade_overview_charts.R", "regression_charts.R", "neis_card.R", "neis_animation.R"))
  source(file.path(repo_root, "R", "trade_fence_explainer", f))
config <- getOption("opportunity_security.config")
cfg <- yaml::read_yaml(Sys.getenv("OPSI_TRADE_FENCE_EXPLAINER", file.path(repo_root, "config", "trade_fence_explainer.yml")))
abs_path <- function(p) if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(repo_root, p)
out_dir <- abs_path(cfg$output_dir)
data_dir <- file.path(out_dir, "data")
rd <- function(f) utils::read.csv(file.path(data_dir, f), check.names = FALSE, stringsAsFactors = FALSE, na.strings = c("", "NA"))
info <- rd("build_info.csv")
I <- stats::setNames(info$value, info$item)
pc <- function(x, d = 1) formatC(x, format = "f", digits = d)

arg <- function(name, default) {
  a <- grep(paste0("^--", name, "="), commandArgs(trailingOnly = TRUE), value = TRUE)
  if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default
}
keys <- strsplit(arg("charts", "00a,00b,00c"), ",", fixed = TRUE)[[1]]
grounds <- switch(arg("ground", "both"), both = c("blue", "white"), arg("ground", "both"))
preview <- "--preview" %in% commandArgs(trailingOnly = TRUE)
anim_dir <- Sys.getenv("OPSI_TFE_ANIM_DIR", file.path(out_dir, "carousel"))
spec <- TFE_SOCIAL

# fonts, as in 02_draw_charts.R (no download here: run 02 first)
font_dir <- file.path(repo_root, config$raw_data_dir, "fonts", "roboto")
roboto <- file.path(font_dir, paste0("Roboto-", c("Regular", "Bold", "Italic", "Medium"), ".ttf"))
fam <- "Arial"; fam_medium <- "Arial"
if (all(file.exists(roboto))) {
  systemfonts::register_font("Roboto", plain = roboto[1], bold = roboto[2], italic = roboto[3], bolditalic = roboto[2])
  systemfonts::register_font("Roboto Medium", plain = roboto[4], bold = roboto[2])
  fam <- "Roboto"; fam_medium <- "Roboto Medium"
}
card_series <- "US trade fences across the electro-industrial stack"
src_trade <- "Sources: US Census Bureau imports for consumption by HTS-10 line and partner (via the Trade War Tracker); US exports by HS6 (Census data as reported to UN Comtrade); NEIS electro-industrial HS6 basket."

# --- the charts: data and text (as in 02_draw_charts.R) ---------------------------------------------------------------
CH <- list()
bt <- rd("00a_trade_by_technology.csv"); bt <- bt[!is.na(bt$imports_2026), ]
bs0 <- rd("00a_trade_by_stage.csv")
ovt <- rd("00a_electro_industrial_trade_overview.csv"); tc <- ovt[ovt$level == "total" & grepl("^Clean", ovt$key), ]
stc <- bs0[grepl("^Clean", bs0$basket), ]
CH[["00a"]] <- list(file = "00a_electro_industrial_trade_overview", label = "Chart 1", d = list(tech = bt, stage = bs0),
  title = "America's electro-industrial trade deficit sits in a few technologies, and mostly at assembly",
  subtitle = sprintf("In January-August 2026 the US imported $%sbn of clean-energy and grid goods and exported $%sbn (%s to 1). %s%% of the imports are assembled goods and %s%% components.",
                     pc(tc$imports_2026 / 1e9, 0), pc(tc$exports_2026 / 1e9, 0), pc(tc$imports_2026 / tc$exports_2026, 1),
                     pc(100 * stc$import_share_of_basket[stc$stage == "Assembly"], 0), pc(100 * stc$import_share_of_basket[stc$stage == "Components"], 0)),
  notes = c("Technology rows overlap (a product in several technologies counts in each); stages count each product once and exclude Deployment.", src_trade))

b0 <- rd("00b_trade_rewiring.csv")
b0p <- b0[!b0$tech %in% c("Oil", "Gas", "Coal", "Refined copper cathodes"), ]
cnb <- b0[b0$tech == "Batteries", ]
n_down <- sum(b0p$china_share_change_pts < 0 & b0p$kind == "Technology")
CH[["00b"]] <- list(file = "00b_trade_rewiring", label = "Chart 2", d = list(rewiring = b0p),
  title = "US electro-industrial trade is being rewired, not simply reduced",
  subtitle = sprintf("Change in US imports and in China's share of them, January-August 2024 to 2026; bubble size is 2026 imports. Imports grew in five of six clean-energy and grid technologies while China's share fell in all %d.", n_down),
  notes = c("A falling China share is not by itself a success: it can reflect rerouting, Chinese-owned plants abroad or a smaller market.", src_trade))

tl0 <- rd("00_policy_timeline.csv")
win <- list(start = c("2024-01-01", "2026-01-01"), end = c("2024-08-31", "2026-08-31"), label = c("Jan-Aug 2024", "Jan-Aug 2026"),
            latest = paste0(I[["data_month"]], "-28"))
CH[["00c"]] <- list(file = "00c_policy_timeline", label = "Chart 2b", d = list(timeline = tl0, win = win),
  title = "The policy environment changed fast between the two trade windows",
  subtitle = "Key US measures for the electro-industrial stack, January 2024 to the 4 December 2026 snapshot; shading marks the January-August windows compared in the trade charts.",
  notes = c(TFE_CAUSAL_NOTE, "Sources: Federal Register; HTSUS; Trade War Tracker registry (full list: data/00_policy_timeline.csv)."))

stopifnot(all(keys %in% names(CH)))
for (k in keys) source(file.path(repo_root, "R", "trade_fence_explainer", paste0("anim_", k, ".R")))

# --- render -----------------------------------------------------------------------------------------------------------------
draw_frame <- function(path, ch, fn, t) {
  ragg::agg_png(path, width = spec$width, height = spec$height, units = "in", res = spec$dpi, background = TFE_INK[["surface"]])
  on.exit(grDevices::dev.off())
  cd <- tfe_social_card(fn(ch$d, t, fam), ch$title, ch$subtitle, ch$notes, ink = TFE_INK, family = fam, family_medium = fam_medium,
                        eyebrow = card_series, label = ch$label)
  grid::grid.draw(cd$grob)
  invisible(cd$body_h)
}

for (g in grounds) {
  list2env(c(tfe_palette_explainer(g), tfe_palette_overview(g), tfe_palette_regression(g)), globalenv())
  gdir <- file.path(anim_dir, g)
  dir.create(gdir, recursive = TRUE, showWarnings = FALSE)
  stills <- character()
  for (k in keys) {
    ch <- CH[[k]]; fn <- get(paste0("tfe_anim_", k))
    if (preview) {
      pdir <- file.path(gdir, "preview"); dir.create(pdir, showWarnings = FALSE)
      for (t in c(0, 0.15, 0.35, 0.6, 0.85, 1)) {
        bh <- draw_frame(file.path(pdir, sprintf("%s_t%03d.png", k, round(100 * t))), ch, fn, t)
      }
      message(sprintf("%s %s: preview stills in %s (chart body %.2f in tall)", g, k, pdir, bh))
      next
    }
    tmp <- file.path(tempdir(), paste0("frames_", k, "_", g)); unlink(tmp, recursive = TRUE); dir.create(tmp)
    n_anim <- round(spec$fps * spec$anim_seconds); n_hold <- round(spec$fps * spec$hold_seconds)
    files <- file.path(tmp, sprintf("f%04d.png", seq_len(n_anim + 1 + n_hold)))
    for (i in 0:n_anim) draw_frame(files[i + 1], ch, fn, i / n_anim)
    file.copy(rep(files[n_anim + 1], n_hold), files[(n_anim + 2):length(files)], overwrite = TRUE)
    mp4 <- file.path(gdir, paste0(ch$file, ".mp4"))
    av::av_encode_video(files, output = mp4, framerate = spec$fps, vfilter = "format=yuv420p", verbose = FALSE)
    gif_frames <- magick::image_scale(magick::image_read(files[seq(1, length(files), by = 2)]), "540")
    magick::image_write(magick::image_animate(gif_frames, delay = 8, loop = 0, optimize = TRUE), file.path(gdir, paste0(ch$file, ".gif")))
    still <- file.path(gdir, paste0(ch$file, "_still.png"))
    file.copy(files[n_anim + 1], still, overwrite = TRUE)
    stills <- c(stills, still)
    unlink(tmp, recursive = TRUE)
    message(sprintf("%s %s: %s (%d frames, %.1f s)", g, k, mp4, length(files), length(files) / spec$fps))
  }
  if (length(stills)) magick::image_write(magick::image_read(stills), path = file.path(gdir, "carousel_stills.pdf"), format = "pdf", density = spec$dpi)
}
