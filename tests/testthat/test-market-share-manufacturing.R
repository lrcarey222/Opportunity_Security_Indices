# Manufacturing-capacity Market Share (EO Market Share and ES Foreign Dependency, Midstream).
#
# Since 2026-12-15 the theme reads each economy's share of world current operational capacity per
# product from the Clean Investment Monitor (GCIM, Q4 2025 snapshot, Year 2025) and Green Hydrogen
# Assembly from IEA ETP 2026 electrolysers. It used to read the IEA ETP 2024 pipeline-to-2035
# shares of five entities. Each product sits in its own stage, so nothing is copied onto the other
# manufacturing stage, and GCIM lists EU members one by one.

repo_root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = TRUE)

source(file.path(repo_root, "R", "utils", "scurve.R"))
source(file.path(repo_root, "R", "utils", "country.R"))
source(file.path(repo_root, "R", "utils", "schema.R"))
source(file.path(repo_root, "R", "utils", "supply_chain_stages.R"))
source(file.path(repo_root, "R", "categories", "investment", "investment_momentum.R"))
source(file.path(repo_root, "R", "categories", "foreign_dependency", "market_share_manufacturing.R"))
source(file.path(repo_root, "R", "categories", "foreign_dependency", "foreign_dependency.R"))

# The GCIM mfg_ind_capacity sheet as investment_read_gcim_sheet() returns it (invented values).
msm_gcim <- function() {
  op <- "Current operational capacity"
  rows <- data.frame(
    Country = c("China", "Viet Nam", "Germany", "US", "Not specified",   # solar modules
                "China", "Viet Nam", "US",                               # solar cells
                "China", "Germany", "US", "India",                       # nacelles
                "China", "US",                                           # blades
                "China", "Germany", "US",                                # battery cells
                "China", "Germany", "US",                                # ZEVs
                "Germany"),                                             # announced only
    Technology = c(rep("Solar", 8), rep("Wind", 6), rep("Batteries", 3), rep("Zero Emission Vehicles", 3), "Solar"),
    Product = c(rep("Modules", 5), rep("Cells", 3), rep("Nacelles", 4), rep("Blades", 2), rep("Cells", 3), rep("ZEVs", 3), "Cells"),
    Category = c(rep(op, 20), "Announced - anticipated capacity"),
    Value = c(80, 6, 0, 4, 10, 90, 5, 5, 70, 20, 10, 0, 60, 40, 85, 5, 10, 70, 20, 10, 50),
    stringsAsFactors = FALSE
  )
  rows$Segment <- "Manufacturing"
  rows
}

msm_ei <- function() {
  data.frame(
    Country = c("China", "Viet Nam", "India", "Germany", "France", "United States"),
    EU = c(0, 0, 0, 1, 1, 0),
    stringsAsFactors = FALSE
  )
}

msm_elec <- function() {
  utils::read.csv(file.path(repo_root, "data", "reference", "iea_etp2026_electrolyser_shares.csv"),
                  stringsAsFactors = FALSE, na.strings = "")
}

msm_share <- function(tbl, country, tech, stage = "Assembly", data_type = "raw") {
  hit <- tbl[tbl$Country == country & tbl$tech == tech & tbl$data_type == data_type & tbl$supply_chain == stage, ]
  if (nrow(hit) != 1) stop("expected one row for ", country, "/", tech, "/", stage, "/", data_type, ", found ", nrow(hit))
  hit$value
}

test_that("GCIM shares are each economy's current operational capacity over every listed row", {
  out <- market_share_manufacturing_build_capacity(msm_ei(), msm_gcim(), msm_elec())

  # Modules: 80 + 6 + 0 + 4 + 10 ("Not specified" stays in the world total) = 100.
  expect_equal(msm_share(out, "China", "Solar"), 0.80)
  expect_equal(msm_share(out, "Viet Nam", "Solar"), 0.06)
  expect_equal(msm_share(out, "United States", "Solar"), 0.04)
  # A roster economy GCIM does not list holds an observed zero.
  expect_equal(msm_share(out, "India", "Solar"), 0)
  # EU members carry their own capacity, not a bloc share; announced capacity does not count.
  expect_equal(msm_share(out, "Germany", "Wind"), 0.20)
  expect_equal(msm_share(out, "France", "Wind"), 0)
  expect_equal(msm_share(out, "Germany", "Solar", stage = "Components"), 0)
  expect_equal(unique(out$Year[out$tech != "Green Hydrogen"]), 2025L)
  expect_match(unique(out$source[out$tech == "Solar"]), "Clean Investment Monitor")
})

test_that("each product sits in its own stage and nothing is copied onto the other stage", {
  out <- market_share_manufacturing_build_capacity(msm_ei(), msm_gcim(), msm_elec())
  stage <- dplyr::distinct(out[out$tech != "Clean Tech Midstream", ], tech, supply_chain)
  # Battery cells are Batteries Assembly (#383); Batteries Components has no GCIM product.
  expect_equal(stage$supply_chain[stage$tech == "Batteries"], "Assembly")
  expect_setequal(stage$supply_chain[stage$tech == "Solar"], c("Components", "Assembly"))
  expect_setequal(stage$supply_chain[stage$tech == "Wind"], c("Components", "Assembly"))
  expect_equal(stage$supply_chain[stage$tech == "Electric Vehicles"], "Assembly")
  expect_equal(msm_share(out, "China", "Solar", stage = "Components"), 0.90)
  expect_equal(msm_share(out, "United States", "Batteries"), 0.10)
  expect_false(any(grepl("copied from", out$explanation, fixed = TRUE)))
  expect_equal(msm_share(out, "Germany", "Electric Vehicles"), 0.20)
})

test_that("electrolysers come from IEA ETP 2026, with each EU member carrying Europe's share", {
  out <- market_share_manufacturing_build_capacity(msm_ei(), msm_gcim(), msm_elec())
  expect_equal(msm_share(out, "China", "Green Hydrogen"), 0.60)
  expect_equal(msm_share(out, "United States", "Green Hydrogen"), 0.10)
  expect_equal(msm_share(out, "France", "Green Hydrogen"), 0.16)
  expect_false(any(out$Country == "India" & out$tech == "Green Hydrogen"))
  expect_equal(unique(out$Year[out$tech == "Green Hydrogen"]), 2024L)
  expect_match(unique(out$source[out$tech == "Green Hydrogen"]), "Energy Technology Perspectives 2026")
  expect_false("Electrolyzers" %in% out$tech)
})

test_that("the electrolyser file must add to 1 and the residual is nobody's share", {
  e <- electrolyser_capacity_shares(msm_elec())
  expect_setequal(e$iso3, c("CHN", "EUU", "USA"))
  expect_equal(e$is_aggregate[e$iso3 == "EUU"], TRUE)
  bad <- msm_elec()
  bad$share[bad$iso3 %in% "CHN"] <- 0.5
  expect_error(electrolyser_capacity_shares(bad), "add to")
})

test_that("the index ranks within each tech x stage and the composite leaves ZEVs out", {
  out <- market_share_manufacturing_build_capacity(msm_ei(), msm_gcim(), msm_elec())
  solar <- out[out$tech == "Solar" & out$supply_chain == "Assembly" & out$data_type == "index", ]
  solar <- solar[match(c("China", "Viet Nam", "India", "Germany", "France", "United States"), solar$Country), ]
  expect_equal(solar$value, median_scurve(c(0.80, 0.06, 0, 0, 0, 0.04)))
  comp <- out[out$tech == "Clean Tech Midstream", ]
  expect_equal(unique(comp$supply_chain), "Assembly")
  expect_equal(nrow(comp), nrow(msm_ei()))
  expect_false(grepl("ZEV", comp$explanation[[1]]))
})

test_that("the two pillars read the same rows; a product the sheet lacks stops", {
  es <- foreign_dependency_build_cleantech_midstream(msm_ei(), msm_gcim(), msm_elec())
  eo <- market_share_manufacturing_build_capacity(msm_ei(), msm_gcim(), msm_elec())
  expect_equal(es$value, eo$value)
  expect_type(es$Year, "character")
  no_zev <- msm_gcim()[msm_gcim()$Technology != "Zero Emission Vehicles", ]
  expect_error(market_share_manufacturing_build_capacity(msm_ei(), no_zev), "no Zero Emission Vehicles / ZEVs rows")
  two <- rbind(GCIM_CAPACITY_PRODUCTS, data.frame(technology = "Solar", product = "Wafers", tech = "Solar"))
  expect_error(gcim_product_capacity_shares(msm_gcim(), two), "Two GCIM products fall in one")
})

test_that("the electrolyser index counts the EU bloc once, however many members carry its share", {
  # Regression (2026-12-16 review): ranking every member copy of ETP's Europe share in one pool
  # weighed the bloc once per member, so an entity below the bloc moved with the size of the
  # roster's EU membership. The bloc is one entity in the rank pool and each member takes its index.
  # A fourth listed entity (India, invented) makes the pool sensitive to the copies.
  elec <- msm_elec()
  elec <- rbind(elec, elec[elec$iso3 %in% "USA", ])
  elec$iso3[nrow(elec)] <- "IND"
  elec$entity[nrow(elec)] <- "India"
  elec$share[nrow(elec)] <- 0.05
  elec$share[is.na(elec$iso3) | elec$iso3 == ""] <- 0.09
  ei2 <- msm_ei()
  ei7 <- rbind(ei2, data.frame(Country = c("Italy", "Spain", "Poland", "Cyprus", "Latvia"), EU = 1))
  idx <- function(ei, c) {
    o <- market_share_manufacturing_build_capacity(ei, msm_gcim(), elec)
    msm_share(o, c, "Green Hydrogen", data_type = "index")
  }
  # Four entities, each ranked once: CHN 0.60, Europe 0.16, USA 0.10, IND 0.05.
  ent <- median_scurve(c(0.60, 0.16, 0.10, 0.05))
  for (ei in list(ei2, ei7)) {
    expect_equal(idx(ei, "China"), ent[1])
    expect_equal(idx(ei, "Germany"), ent[2])
    expect_equal(idx(ei, "United States"), ent[3])
    expect_equal(idx(ei, "India"), ent[4])
  }
  expect_equal(idx(ei7, "Cyprus"), idx(ei7, "Germany"))
  expect_gt(idx(ei7, "United States"), 0)
  expect_lt(idx(ei7, "United States"), idx(ei7, "Germany"))
  # With the shipped file ETP names three entities and the United States holds the smallest share,
  # so it takes the bottom of that three-entity pool (sheet item 17 asks NEIS about this).
  o <- market_share_manufacturing_build_capacity(ei7, msm_gcim(), msm_elec())
  expect_equal(msm_share(o, "United States", "Green Hydrogen", data_type = "index"), 0)
})
