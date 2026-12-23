root <- normalizePath(file.path(testthat::test_path(), "..", ".."), winslash = "/", mustWork = FALSE)
for (f in c("cs_diag_registry.R", "cs_extend.R")) source(file.path(root, "R", "capability_space", f), local = TRUE)

caps <- data.frame(
  capability_id = c("CAP-MFG", "CAP-MFG-001", "CAP-MFG-002", "CAP-OPS-001"),
  level = c("family", "capability", "capability", "capability"),
  family_id = c("CAP-MFG", "CAP-MFG", "CAP-MFG", "CAP-OPS"),
  name = c("Manufacturing", "Stamping", "Assembly", "Maintenance"),
  transferability_status = c(NA, "partially_evidenced", "hypothesized", NA),
  transferability_evidence = c(NA, "Shared with appliances.", "", NA),
  applications = c(NA, "automotive;appliances", "automotive", NA),
  stringsAsFactors = FALSE)
links <- data.frame(
  link_id = c("l1", "l2", "l3", "l4"), study_id = c("s1", "s2", "s3", "s3"),
  finding_id = c("f1", "f2", "f3", "f4"), estimate_id = c("e1", "", "", ""),
  relationship_type = c("learning_by_doing", "learning_by_doing", "exit_capability_depreciation", "competition_innovation"),
  capability_ids = c("CAP-MFG", "CAP-MFG-002", "CAP-MFG", "CAP-MFG"),
  causal_credibility = c("descriptive_correlation", "structural_model", "qualitative", "plausibly_causal"),
  conflicts_with = c(NA, NA, "l1", NA), effect_sign = c("decrease", "decrease", "decrease", "increase"),
  stringsAsFactors = FALSE)
ice <- data.frame(capability_id = "CAP-MFG-001", n_activities = 2L, relations = "shared",
                  classification = "shared between ICE and EV")

test_that("preservation matrix derives status from links without scoring", {
  pm <- cs_preservation_matrix(caps, links, ice)
  expect_equal(nrow(pm), 4 * length(CS_PRESERVATION_DIMENSIONS))
  cell <- function(id, d) pm[pm$capability_id == id & pm$dimension == d, ]
  # capability-level structural-model link takes precedence over inherited family links
  expect_equal(cell("CAP-MFG-002", "dependence_on_scale")$basis, "capability_links")
  expect_equal(cell("CAP-MFG-002", "dependence_on_scale")$evidence_status, "partially_evidenced")
  # family-level descriptive link only -> hypothesized, inherited
  expect_equal(cell("CAP-MFG-001", "dependence_on_scale")$evidence_status, "hypothesized")
  expect_equal(cell("CAP-MFG-001", "dependence_on_scale")$basis, "family_links")
  # an explicit conflicts_with flag -> contested; opposing signs alone do not
  expect_equal(cell("CAP-MFG-001", "recoverability")$evidence_status, "contested")
  # no links for the OPS family -> unknown
  expect_equal(cell("CAP-OPS-001", "direct_productivity")$evidence_status, "unknown")
  # sign filter: an 'increase' finding is a benefit, not a risk
  expect_equal(cell("CAP-MFG-001", "competition_benefits")$evidence_status, "partially_evidenced")
  expect_equal(cell("CAP-MFG-001", "competition_risks")$link_ids, "l3")  # exit link only; the increase is excluded
  # mapping-based dimensions are never above hypothesized
  expect_equal(cell("CAP-MFG-001", "obsolescence_exposure")$evidence_status, "hypothesized")
  expect_match(cell("CAP-MFG-001", "dependence_on_domestic_auto")$note, "1 of 2")
  expect_equal(cell("CAP-MFG-001", "cross_sector_transferability")$evidence_status, "partially_evidenced")
  expect_false(any(pm$evidence_status == "measured"))
  expect_false(any(grepl("score", names(pm))))
})

test_that("draft capability tags narrow family links to the named capabilities", {
  tags <- data.frame(link_id = c("l1", "l3"), family_id = "CAP-MFG", resolution = c("specific", "family_general"),
                     capability_ids = c("CAP-MFG-002", ""), stringsAsFactors = FALSE)
  pm <- cs_preservation_matrix(caps, links, ice, tags = tags)
  cell <- function(id, d) pm[pm$capability_id == id & pm$dimension == d, ]
  # l1 (learning_by_doing) now reaches CAP-MFG-002 only; CAP-MFG-001 loses it
  expect_equal(cell("CAP-MFG-001", "direct_productivity")$evidence_status, "unknown")
  expect_equal(cell("CAP-MFG-001", "direct_productivity")$basis, "none")
  expect_equal(cell("CAP-MFG-002", "direct_productivity")$basis, "capability_links")  # l2 names it directly
  # a family_general resolution keeps the family-wide inheritance
  expect_equal(cell("CAP-MFG-001", "recoverability")$link_ids, "l3")
  expect_equal(cell("CAP-MFG-001", "recoverability")$basis, "family_links")
  # untagged pairs (l4) still inherit; family rows keep every family link
  expect_equal(cell("CAP-MFG-001", "competition_benefits")$link_ids, "l4")
  expect_equal(cell("CAP-MFG", "direct_productivity")$link_ids, "l1")
  # without tags the result is unchanged
  expect_equal(cs_preservation_matrix(caps, links, ice, tags = NULL), cs_preservation_matrix(caps, links, ice))
})

test_that("draft tags are basis capability_tags_draft when no direct link exists", {
  lk <- links; lk$capability_ids[2] <- "CAP-MFG"  # l2 becomes family-level too
  tags <- data.frame(link_id = "l2", family_id = "CAP-MFG", resolution = "specific", capability_ids = "CAP-MFG-002",
                     stringsAsFactors = FALSE)
  pm <- cs_preservation_matrix(caps, lk, ice, tags = tags)
  r <- pm[pm$capability_id == "CAP-MFG-002" & pm$dimension == "dependence_on_scale", ]
  expect_equal(r$basis, "capability_tags_draft"); expect_equal(r$link_ids, "l1;l2")
  r1 <- pm[pm$capability_id == "CAP-MFG-001" & pm$dimension == "dependence_on_scale", ]
  expect_equal(r1$link_ids, "l1"); expect_equal(r1$evidence_status, "hypothesized")
})

test_that("link tag validation flags bad rows", {
  tags <- data.frame(link_id = c("l1", "l1", "zz", "l3", "l4", "l4"),
                     family_id = c("CAP-MFG", "CAP-MFG", "CAP-MFG", "CAP-OPS", "CAP-MFG", "CAP-MFG"),
                     resolution = c("specific", "specific", "specific", "family_general", "specific", "family_general"),
                     capability_ids = c("CAP-MFG-001", "CAP-OPS-001", "CAP-MFG-001", "", "", "CAP-MFG-001"),
                     stringsAsFactors = FALSE)
  v <- cs_validate_link_tags(tags, links, caps)
  expect_true(any(grepl("duplicate", v$issue)))
  expect_true(any(grepl("not a capability of the family: CAP-OPS-001", v$issue)))
  expect_true(any(v$link_id == "zz" & v$issue == "unknown link_id"))
  expect_true(any(v$link_id == "l3" & grepl("family is not tagged", v$issue)))
  expect_true(any(grepl("specific resolution without", v$issue)))
  expect_true(any(grepl("non-specific resolution", v$issue)))
  ok <- data.frame(link_id = "l1", family_id = "CAP-MFG", resolution = "specific", capability_ids = "CAP-MFG-001",
                   stringsAsFactors = FALSE)
  expect_equal(nrow(cs_validate_link_tags(ok, links, caps)), 0)
})

test_that("curated overrides replace cells and keep the derived status", {
  ov <- data.frame(capability_id = "CAP-MFG-001", dimension = "recoverability", evidence_status = "hypothesized",
                   confidence = "low", refs = "s9", note = "curated", stringsAsFactors = FALSE)
  pm <- cs_preservation_matrix(caps, links, ice, ov)
  r <- pm[pm$capability_id == "CAP-MFG-001" & pm$dimension == "recoverability", ]
  expect_equal(r$evidence_status, "hypothesized"); expect_equal(r$derived_status, "contested")
  expect_true(r$curated); expect_equal(r$basis, "curated_override"); expect_equal(r$study_ids, "s9")
  bad <- ov; bad$dimension <- "nonexistent"
  expect_error(cs_preservation_matrix(caps, links, ice, bad), "unknown cell")
  w <- cs_preservation_wide(pm)
  expect_equal(nrow(w), 4); expect_true(all(CS_PRESERVATION_DIMENSIONS %in% names(w)))
})

test_that("evidence inventory keeps one row per link and flags estimates", {
  studies <- data.frame(study_id = c("s1", "s2", "s3"), title = c("A", "B", "C"), year = c(2000, 2001, 2002))
  findings <- data.frame(finding_id = c("f1", "f2", "f3", "f4"), effect_sign = links$effect_sign)
  estimates <- data.frame(estimate_id = "e1", estimate = -0.28, unit = "elasticity")
  inv <- cs_evidence_inventory(links, studies, findings, estimates)
  expect_equal(nrow(inv), nrow(links))
  expect_equal(sum(inv$has_estimate), 1)
  expect_true(all(inv$category %in% c(unique(CS_EVIDENCE_CATEGORIES), "Other")))
  s <- cs_evidence_summary(inv)
  expect_equal(sum(s$n_links), nrow(links))
  expect_equal(sum(s$n_flagged_conflict), 1)
})

test_that("capability map counts requirements per capability", {
  m <- data.frame(activity_id = c("ACT-01", "ACT-02", "ACT-02"), capability_id = c("CAP-MFG-001", "CAP-MFG-001", "CAP-MFG-002"),
                  essentiality = c("essential", "complementary", "essential"), ice_ev_relation = c("shared", "ev_new", "shared"),
                  requirement_nature = "process_knowledge", evidence_strength = c("strong", "weak", "moderate"),
                  confidence = c("high", "low", "medium"))
  cm <- cs_capability_map(m, caps)
  expect_equal(cm$n_activities[cm$capability_id == "CAP-MFG-001"], 2)
  expect_equal(cm$ice_ev_relations[cm$capability_id == "CAP-MFG-001"], "ev_new;shared")
  expect_equal(cm$n_low_confidence[cm$capability_id == "CAP-MFG-001"], 1)
})

test_that("capability reuse distinguishes same capability, base capability and new", {
  apps <- data.frame(activity_id = c("ACT-01", "ACT-02", "GPE-01", "GPE-01", "GPE-02"),
                     capability_id = c("CAP-DES-003", "CAP-DES-003-ev-traction-inverter", "CAP-DES-003-grid-inverter",
                                       "CAP-DES-003", "CAP-SCI-009"),
                     essentiality = "essential")
  r <- cs_capability_reuse(apps, "GPE-")
  expect_equal(r$reuse, c("same_base_capability", "same_capability", "new_to_registry"))
  expect_equal(r$pilot_base_only[1], "ACT-01;ACT-02")
  expect_equal(cs_base_capability("CAP-DES-003-grid-inverter"), "CAP-DES-003")
})

test_that("group RCA and patent specialization equal 1 for an average country", {
  # World: A, B held as product rows; C only in totals. World exports of x = 40, of y = 100.
  ex <- data.frame(geo_id = c("A", "A", "B", "B"), period = 2020L, code = c("x", "y", "x", "y"), value = c(10, 30, 10, 50),
                   world_share = c(10 / 40, 30 / 100, 10 / 40, 50 / 100))
  tot <- data.frame(geo_id = c("A", "B", "C"), period = 2020L, value = c(100, 100, 300))
  grp <- data.frame(code = c("x", "y"), group = c("g1", "g2"))
  r <- cs_group_rca(ex, tot, grp)
  expect_equal(r$world_group[r$geo_id == "A" & r$group == "g1"], 40)          # backed out from world shares
  expect_equal(r$rca[r$geo_id == "A" & r$group == "g1"], (10 / 100) / (40 / 500))  # world total includes C
  expect_false("C" %in% r$geo_id)                                              # no product rows -> not reported
  expect_equal(unique(r$n_codes_mapped), 1L)
  # a reporter with product rows but none in a group gets 0
  r2 <- cs_group_rca(ex[!(ex$geo_id == "B" & ex$code == "y"), ], tot, grp)
  expect_equal(r2$value[r2$geo_id == "B" & r2$group == "g2"], 0)
  pc <- data.frame(geo_id = c("A", "B"), period = 2020L, scope = "s", value = c(5, 15))
  pt <- data.frame(geo_id = c("A", "B"), period = 2020L, value = c(50, 50))
  sp <- cs_patent_specialization(pc, pt)
  expect_equal(sp$specialization[sp$geo_id == "A"], 0.5)
})
