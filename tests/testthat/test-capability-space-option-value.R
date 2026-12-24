# Output J3 (anchor role): option value of auto pilot capabilities for other technologies. Fixtures only.
cs_ov_root <- local({
  d <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  while (dirname(d) != d && !file.exists(file.path(d, "R", "capability_space", "cs_option_value.R"))) d <- dirname(d)
  d
})
source(file.path(cs_ov_root, "R", "capability_space", "cs_extend.R"))
source(file.path(cs_ov_root, "R", "capability_space", "cs_option_value.R"))

ov_apps <- function() data.frame(
  activity_id   = c("ACT-01", "ACT-01", "ACT-02", "ACT-03", "ACT-03",
                    "NEW-01", "NEW-01", "NEW-01", "NEW-02", "NEW-02", "OTH-01", "OTH-01"),
  capability_id = c("CAP-DES-001", "CAP-SFT-004", "CAP-SFT-004", "CAP-DES-003-ev-traction-inverter", "CAP-MFG-002",
                    "CAP-DES-001", "CAP-SFT-004", "CAP-DES-003-grid-inverter", "CAP-SCN-004", "CAP-MFG-002",
                    "CAP-SCN-004", "CAP-DES-001"),
  essentiality  = c("essential", "complementary", "substitutable", "essential", "complementary",
                    "essential", "complementary", "essential", "essential", "complementary",
                    "essential", "essential"),
  confidence    = c(rep("high", 5), "high", "low", "medium", "low", "medium", "high", "high"),
  ice_ev_relation = c("shared", "shared", "shared", "ev_new", "shared", rep("not_vehicle_specific", 7)),
  stringsAsFactors = FALSE)

test_that("each requirement gets one exclusive class against auto activities only", {
  r <- cs_option_value_requirements(ov_apps())
  expect_setequal(unique(r$technology), c("NEW", "OTH"))
  cl <- function(a, c) r$option_value_class[r$activity_id == a & r$capability_id == c]
  expect_equal(cl("NEW-01", "CAP-DES-001"), "auto_anchored_essential")      # essential in ACT-01
  expect_equal(cl("NEW-01", "CAP-SFT-004"), "same_capability")              # in auto, never essential there
  expect_equal(cl("NEW-01", "CAP-DES-003-grid-inverter"), "same_base_capability")
  expect_equal(cl("NEW-02", "CAP-MFG-002"), "same_capability")
  # CAP-SCN-004 is required by OTH-01 but by no ACT activity: another extension never counts as auto
  expect_equal(cl("NEW-02", "CAP-SCN-004"), "not_in_auto")
  expect_equal(cl("OTH-01", "CAP-SCN-004"), "not_in_auto")
  expect_true(all(r$option_value_class %in% cs_option_value_classes()))
  expect_equal(r$n_auto_same[r$activity_id == "NEW-01" & r$capability_id == "CAP-SFT-004"], 2L)
  expect_equal(r$auto_same_in[r$activity_id == "NEW-01" & r$capability_id == "CAP-SFT-004"], "ACT-01;ACT-02")
  expect_equal(r$n_auto_essential[r$activity_id == "NEW-01" & r$capability_id == "CAP-SFT-004"], 0L)
  g <- r[r$capability_id == "CAP-DES-003-grid-inverter", ]
  expect_equal(g$auto_base_only_in, "ACT-03")
  expect_equal(g$n_auto_base_essential, 1L)
  expect_equal(r$mapping_confidence[r$activity_id == "NEW-01" & r$capability_id == "CAP-SFT-004"], "low")
  expect_equal(r$auto_ice_ev_relations[r$activity_id == "NEW-01" & r$capability_id == "CAP-DES-001"], "shared")
  expect_true(is.na(r$auto_ice_ev_relations[r$capability_id == "CAP-SCN-004"][1]))
})

test_that("unmapped requirements: missing key is unknown, empty list is zero", {
  maps <- list(
    new = list(activities = list(list(id = "NEW-01"), list(id = "NEW-02")),
               unmapped_requirements = list(list(activity = "NEW-01", need = "x", nearest_existing_cap = "CAP-DES-001", why_not_covered = "y"),
                                            list(activity = "NEW-02", need = "z", nearest_existing_cap = "CAP-MFG-002", why_not_covered = "w"))),
    oth = list(activities = list(list(id = "OTH-01"))))
  u <- cs_option_value_unmapped(maps)
  expect_equal(nrow(u$rows), 2)
  expect_equal(u$recorded$unmapped_recorded[u$recorded$technology == "OTH"], FALSE)
  maps$oth$unmapped_requirements <- list()
  expect_equal(cs_option_value_unmapped(maps)$recorded$unmapped_recorded[2], TRUE)
})

test_that("technology table reports counts and both denominators, NA where unmapped is unknown", {
  r <- cs_option_value_requirements(ov_apps())
  maps <- list(new = list(activities = list(list(id = "NEW-01"), list(id = "NEW-02")),
                          unmapped_requirements = list(list(activity = "NEW-02", need = "x", nearest_existing_cap = "CAP-DES-001", why_not_covered = "y"))),
               oth = list(activities = list(list(id = "OTH-01"))))
  t <- cs_option_value_by_technology(r, cs_option_value_unmapped(maps))
  n <- t[t$technology == "NEW", ]
  expect_equal(n$n_requirements, 5L)
  expect_equal(n$n_essential_requirements, 3L)
  expect_equal(c(n$n_auto_anchored_essential, n$n_same_capability, n$n_same_base_capability, n$n_not_in_auto), c(1L, 2L, 1L, 1L))
  expect_equal(c(n$n_essential_auto_anchored_essential, n$n_essential_same_base_capability, n$n_essential_not_in_auto), c(1L, 1L, 1L))
  expect_equal(n$n_unmapped, 1L)
  expect_equal(n$n_requirements_listed, 6L)
  expect_equal(n$share_of_mapped_same_capability, 2 / 5)
  expect_equal(n$share_of_mapped_in_auto_any, 4 / 5)
  expect_equal(n$share_of_listed_unmapped, 1 / 6)
  cls_shares <- unlist(n[paste0("share_of_listed_", cs_option_value_classes())])
  expect_equal(sum(cls_shares) + n$share_of_listed_unmapped, 1)
  expect_equal(n$n_low_confidence_mappings, 2L)
  o <- t[t$technology == "OTH", ]
  expect_false(o$unmapped_recorded)
  expect_true(is.na(o$n_unmapped))
  expect_true(is.na(o$share_of_listed_unmapped))
  expect_equal(o$n_not_in_auto, 1L)
  expect_false(any(grepl("score|index", names(t))))
})
