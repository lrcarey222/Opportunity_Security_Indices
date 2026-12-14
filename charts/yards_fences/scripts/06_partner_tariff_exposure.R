# Figure 6: tariff restrictiveness faced by trusted partners vs potentially coercive suppliers (6a) and vs China and
# non-aligned suppliers (6b), in the supply-chain steps where the US strategy relies on partners, diversification or
# affordable access. IO only; builders in R/fig06_tariff_exposure.R, shared inputs in scripts/lib_fig67.R.
source(file.path(Sys.getenv("YF_DIR", "charts/yards_fences"), "scripts", "lib_render.R"))
yf_figure("fig06")
source(file.path(YF_DIR, "scripts", "lib_fig67.R"))

x <- f06_rows(cur, F06_ROWS, trusted_share)
stopifnot(nrow(x) == length(F06_ROWS), !anyNA(x$tri_trusted), !anyNA(x$tri_coercive))

n <- nrow(x)
tr_rng <- range(x$tri_trusted)
n_above_open <- sum(x$tri_trusted >= OPEN)
n_coer_higher <- sum(x$tri_coercive > x$tri_trusted)
ratio_med <- stats::median(x$tri_coercive / x$tri_trusted)
pct <- function(v) sprintf("%.0f%%", v)
rowtxt <- function(k) { r <- x[x$key == k, ]; sprintf("%s (trusted %.1f%%, coercive %.1f%%)", r$row_label, r$tri_trusted, r$tri_coercive) }
exc <- x[x$tri_coercive <= x$tri_trusted * 1.1, ]
# QC: other open-gate clean-energy steps outside the brief's list, quoted in the note so the row selection is not read as exhaustive.
oth <- cur[paste(cur$tech, cur$stage) %in% c("Electric Vehicles Components", "Electric Vehicles Assembly", "Electric Grid Components", "Solar Refining"), ]
stopifnot(nrow(oth) == 4, all(oth$strategic_choice %in% c("preserve", "partner", "watch", "secure", "catch_up")))
oth_rng <- range(oth$tri_trusted)

sub_common <- paste0("Trade Restrictiveness Index (TRI, %): the uniform tariff with the same welfare cost as the actual tariffs on ",
                     "the step's imports, by supplier group. August 2026 observed duties + AD/CVD, 2024 import weights.")
notes6 <- c(
  paste0("Note: TRI is not a statutory rate, collected duty, consumer-price effect, effective protection or pass-through. ",
         "Trusted = OSI trusted network; potentially coercive = China, Russia and the China-leaning bloc (OSI rule); non-aligned = neither ",
         "(e.g. Mexico, Taiwan, India). Rows: the ten clean-energy steps named in the report brief plus Wind refining (the other ",
         "Partner step with material imports); in each the US choice (OSI, 2026-12-05) keeps trusted supply open: Preserve and Partner ",
         "(gate open to trusted producers), Watch (open to all), Secure (closed to coercive, open to trusted). Steps of this kind not shown ",
         sprintf("(EV components and assembly, grid components, solar refining) also charge trusted partners %.0f-%.0f%%; ", oth_rng[1], oth_rng[2]),
         "trusted TRI under 5% is found mainly in fossil and mineral extraction and refining (Figure 7). Deployment omitted (same goods as Assembly)."),
  SOURCE_67)

# ---- 6a -------------------------------------------------------------------------------------------------------------
title_a <- sprintf("US tariffs also fall on trusted partners: they face %.0f-%s tariff restrictiveness in each of %d clean-energy steps where the US posture keeps the gate open to them",
                   tr_rng[1], pct(tr_rng[2]), n)
d6a <- x[c("tech", "stage", "row_label", "strategic_choice", "choice_label", "yard", "yard_rollup", "tri_trusted", "tri_coercive",
           "trusted_import_share", "imports_usd", "thin", "verdict4", "verdict_reason", "y")]
d6a$tri_vintage <- "Aug 2026 observed + AD/CVD (collected_2026-08_adcvd)"
meta_common <- list(vintage = VINTAGE_67, placement = "Section 4: How far is this from what the United States already does?")
finding6 <- sprintf(paste0("In all %d steps the trusted-partner TRI is at or above the audit's 5%% open line (%.1f%%-%.1f%%). Potentially ",
                           "coercive suppliers pay more in %d of %d (median ratio %.1fx), so tariffs do discriminate, but they are not ",
                           "confined to adversaries. Exceptions: %s."),
                    n, tr_rng[1], tr_rng[2], n_coer_higher, n, ratio_med, paste(vapply(exc$key, rowtxt, ""), collapse = "; "))
yf_render("fig06a_trusted_vs_coercive", "fig06", function() f06a_plot(x, FAM, xmax = 70, open = OPEN),
  body_h = 0.29 * n + 0.95, title = title_a,
  subtitle = paste0(sub_common, " Trusted partners vs potentially coercive suppliers."),
  notes = notes6[1], source = notes6[2], data = d6a,
  meta = c(meta_common, list(headline = title_a, version = "A",
    caption = paste0("Tariff restrictiveness on US imports from trusted partners and from potentially coercive suppliers, in ",
                     n, " supply-chain steps where the US strategic choice relies on partners or open access (Aug 2026 observed + AD/CVD)."),
    finding = finding6,
    caveats = c("TRI is a welfare-equivalent uniform tariff (Waugh), not a statutory, collected, consumer-price or effective rate.",
                "Fixed 2024 import weights; lines with no Aug 2026 trade take their partner's HS8/HS6 rate.",
                "AD/CVD at all-others / country-wide deposit rates, capped at 100% per line; company-specific rates and circumvention rulings not seen.",
                "Section 232 metals duties carry most of the trusted-partner TRI in several steps (docs/us_trade_restrictiveness.md).",
                "Choice/yard from the 2026-12-05 posture; Batteries Refining is now Secure (was Catch Up in the audit build).",
                "Dec 4 2026 statutory snapshot raises some trusted values (e.g. Wind assembly 21.8% -> 34.0%); not mixed in here."),
    status = "Requires targeted validation")))

# ---- 6b -------------------------------------------------------------------------------------------------------------
cn_gt_na <- sum(x$tri_china > x$tri_nonaligned, na.rm = TRUE)
tr_gt_na <- sum(x$tri_trusted > x$tri_nonaligned, na.rm = TRUE)
cn_top <- sum(x$tri_china >= pmax(x$tri_trusted, x$tri_nonaligned), na.rm = TRUE)
tr_gt_na_rows <- x$row_label[!is.na(x$tri_nonaligned) & x$tri_trusted > x$tri_nonaligned]
title_b <- sprintf("China faces the most restrictive US tariffs in %d of %d steps, but trusted partners pay more than non-aligned suppliers in %d",
                   cn_top, n, tr_gt_na)
d6b <- f06_long(x, c("trusted", "CHN", "nonaligned"))
d6b$tri_vintage <- "Aug 2026 observed + AD/CVD (collected_2026-08_adcvd)"
yf_render("fig06b_trusted_china_nonaligned", "fig06", function() f06b_plot(x, FAM, xmax = 50, open = OPEN),
  body_h = 0.29 * n + 0.75, title = title_b,
  subtitle = paste0(sub_common, " Trusted partners vs China vs non-aligned suppliers (China is part of the coercive group in 6a)."),
  notes = notes6[1], source = notes6[2], data = d6b,
  meta = c(meta_common, list(headline = title_b, version = "B",
    caption = paste0("Tariff restrictiveness on US imports from trusted partners, China and non-aligned suppliers in the same ", n,
                     " steps (Aug 2026 observed + AD/CVD)."),
    finding = sprintf(paste0("China faces the highest TRI of the three groups in %d of %d steps and more than non-aligned suppliers in %d. ",
                             "Trusted partners pay more than non-aligned suppliers in %d (%s); in the rest non-aligned suppliers pay as much or more."),
                      cn_top, n, cn_gt_na, tr_gt_na, paste(tr_gt_na_rows, collapse = ", ")),
    caveats = c("Non-aligned is not coercive and is not a partner group: it is the OSI residual (neither trusted nor coercive).",
                "Non-aligned includes USMCA partner Mexico, whose USMCA-qualifying goods enter duty-free; it is a heterogeneous group.",
                "China is part of the potentially coercive group in 6a; values are not additive across panels.",
                "Same TRI definition and vintage as 6a."),
    status = "Requires targeted validation")))

saveRDS(list(x = x, cur = cur, pdiff = pdiff, qc = qc67), yf_processed("fig06_rows.rds"))
message("fig06 done")
