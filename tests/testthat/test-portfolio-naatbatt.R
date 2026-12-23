root <- testthat::test_path("..", "..")
for (f in sort(list.files(file.path(root, "R", "portfolio"), "\\.R$", full.names = TRUE))) source(f)

test_that("NAATBatt capacity, status and QC parsing", {
  expect_equal(naat_parse_number(c("5,000", "<1", "", "150 (Planned)", "90-150", NA)), c(5000, NA, NA, 150, NA, NA))
  expect_equal(naat_status(c("Commercial", "Under Construction", "Pre-commercial/ startup", "Paused construction", "Canceled", "Planned")),
               c("operating", "construction", "planned", "paused", "cancelled", "planned"))
  expect_equal(naat_model_status(c("ramping", "pre_fid", "under_construction", "cancelled")),
               c("operating", "planned", "construction", "cancelled"))
  expect_equal(naat_qc_year(c("8/9/2021 3/12/2026", "2024-02-17 00:00:00", "45114", "", "9/20/2026")),
               c(2026L, 2024L, 2023L, NA, 2026L))
})

test_that("NAATBatt units convert to model units by stage", {
  v <- naat_capacity_model(c(36, 1646, 60000, 5640, 15000, 27400, 30, 10),
                           c("GWh/yr", "MWh/yr", "MT cathode active material/yr", "MT contained Li/yr", "MT Lithium hydroxide/yr",
                             "MT/yr LCE", "GWh-equivalent/yr", "GWh/yr"),
                           c("NMC", "NCA", "NMC", "Lithium carbonate", "Lithium hydroxide", "Lithium carbonate", "Lithium", "NMC"),
                           c("cells", "cells", "cam", "lithium", "lithium", "lithium", "lithium", "cam"))
  expect_equal(v, c(36, 1.646, 60, 5640 * 5.323e-3, 13.2, 27.4, NA, NA))
  expect_equal(naat_unit_flag(c("MT contained Li/yr", "MT/yr"), c("lithium", "lithium")) != "", c(TRUE, FALSE))
  expect_equal(naat_chem(c("Lithium iron phosphate", "NMC", "NMCA, LFP", "Other/Unknown")), c("lfp", "nmc_nca", "mixed", NA))
})

test_that("naat_compare flags status, capacity and chemistry conflicts; stale rows are not for review", {
  naat <- data.frame(naat_id = c("1", "2", "3"), status = c("paused", "operating", "construction"),
                     status_raw = c("Paused construction", "Commercial", "Under construction"),
                     capacity_model = c(17, 10, 36), units = "GWh/yr", chem = c("lfp", "nmc_nca", "lfp"),
                     qc_year = c(2026L, 2026L, 2023L), unit_flag = "", notes = "", stringsAsFactors = FALSE)
  pipe <- data.frame(plant_id = c("A", "B", "C"), stage = "cells", chem_group = c("lfp", "nmc_nca", "nmc_nca"), company = "x",
                     status = c("under_construction", "operating", "paused"), nameplate_model = c(17, 22, 36),
                     online_year = 2026, p_central = 1, stringsAsFactors = FALSE)
  cw <- data.frame(plant_id = c("A", "B", "C"), naat_id = c("1", "2", "3"), role = "primary", match_note = "", stringsAsFactors = FALSE)
  out <- naat_compare(naat, pipe, cw, qc_cutoff = 2026L)
  out <- out[order(out$plant_id), ]
  expect_equal(out$status_conflict, c(TRUE, FALSE, TRUE))
  expect_equal(out$capacity_conflict, c(FALSE, TRUE, FALSE))
  expect_equal(out$chem_conflict, c(FALSE, FALSE, TRUE))
  expect_equal(out$review, c(TRUE, TRUE, FALSE))
})

test_that("naat_prepare and naat_candidates keep unmatched model-stage capacity only", {
  df <- data.frame(ID = c("10", "11", "12"), Status = c("Planned", "Canceled", "Commercial"), Company = c("New", "Old", "Matched"),
                   `Product/Facility Type` = "Prismatic cells", Product = "LFP", `Facility Country` = "US",
                   `Production Capacity` = c("20", "30", "5"), `Production Units` = "GWh/yr", `QC Date` = "9/20/2026",
                   check.names = FALSE, stringsAsFactors = FALSE)
  n <- naat_prepare(df, "cells")
  expect_equal(n$stage, rep("cells", 3))
  cand <- naat_candidates(n, data.frame(plant_id = "X", naat_id = "12", role = "primary", match_note = ""))
  expect_equal(cand$naat_id, "10")
})
