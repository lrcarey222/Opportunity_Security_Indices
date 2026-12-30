# Cell context for NEIS Intelligence (R/dashboard/posture/posture_context.R): assessed headline cells only, the
# Explorer's labels carried with the data, export growth only where momentum quality is ok.

pc_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)
for (f in c("R/change/posture_vintage.R", "R/dashboard/posture/posture_context.R")) source(file.path(pc_root, f))

pc_tbl <- function() tibble::tibble(
  iso3 = c("USA", "USA", "JPN", "KAZ"), tech = c("Electric Grid", "Electric Grid", "Solar", "Solar"),
  supply_chain = c("Components", "Deployment", "Assembly", "Assembly"),
  strategic_posture = c("compete", "deploy", "compete", "not_assessed"),
  strategic_choice = c("partner", "accelerate", "preserve", "not_assessed"),
  posture_confidence = c("moderate", "high", "high", NA), stage_evidence_quality_cp = c("medium", NA, "high", NA),
  supply_chain_need = c(0.8, NA, 0.5, NA), deployment_need = c(NA, 0.7, NA, NA), choice_prize = c(0.65, NA, 0.9, NA),
  cp_contender_pct = c(0.62, NA, 0.95, NA), recommended_partner_1 = c("JPN", NA, NA, NA), recommended_partner_2 = c("KOR", NA, NA, NA),
  trade_momentum_raw = c(0.2, NA, 0.5, 2), trade_momentum_quality = c("ok", NA, "small_base", "ok"),
  home_share_exposure = c(0.03, NA, 0.2, 0.001), china_share_base = c(0.31, NA, NA, NA), china_share_t12m = c(0.06, NA, NA, NA),
  current_trade_flag = c("china_down", NA, NA, NA), exposure_window_end = c(202609, NA, NA, NA)
)

test_that("the context keeps assessed headline cells, carries the Explorer's labels and screens export growth", {
  d <- posture_context_doc(pc_tbl(), techs = c("Electric Grid", "Solar"), stage_display = c(Components = "Component Manufacturing"),
                           thresholds = list(cp = 0.75), labels = list(choice = list(partner = "Partner"), posture = list(), evidence_status = list()),
                           created = "x", git_commit = "y", core_file = "posture-core.abc.json")
  expect_equal(d$n, 3L)                                   # KAZ not assessed: out
  c <- d$cells
  expect_equal(c$id[[1]], "aib:posture:JPN:solar:assembly")
  usa <- which(c$id == "aib:posture:USA:electric-grid:components")
  expect_equal(c$choice[[usa]], "partner")
  expect_equal(as.character(c$partners[[usa]]), c("JPN", "KOR"))
  expect_equal(c$export_growth[[usa]], round(exp(0.2) - 1, 3))
  expect_true(is.na(c$export_growth[[which(c$iso3 == "JPN")]]))   # small base: no growth figure
  expect_equal(c$need[[which(c$stage == "Deployment")]], 0.7)     # deployment need at Deployment
  expect_equal(d$labels$choice$partner, "Partner")
  expect_equal(d$labels$stage$Components, "Component Manufacturing")
  expect_equal(d$core, "posture-core.abc.json")
  expect_equal(d$meta$momentum_window_end, 202609)
})
