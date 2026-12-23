root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
source(file.path(root, "R", "capability_space", "cs_anchor_customers.R"))

# Fixture: a tiny BEA-style concordance and Use table (long form; blank cells absent).
fx_conc <- data.frame(
  bea_code = c("336111", "3363A0", "336411", "336611", "333517", "331110", "541100",
               "3361MV", "3364OT", "333", "331", "5411"),
  label = c("Automobiles", "Brakes", "Aircraft", "Ships", "Machine tools", "Steel", "Legal",
            "Motor vehicles, bodies and trailers, and parts", "Other transportation equipment", "Machinery",
            "Primary metals", "Legal services"),
  level = c(rep("detail", 7), rep("summary", 5)),
  summary_code = c("3361MV", "3361MV", "3364OT", "3364OT", "333", "331", "5411",
                   "3361MV", "3364OT", "333", "331", "5411"),
  stringsAsFactors = FALSE)

cell <- function(r, c, v) data.frame(row_code = r, col_code = c, value = v, stringsAsFactors = FALSE)
fx_use <- rbind(
  # 331110 steel: intermediate 100 = MV 40 (30 + 10), aerospace 5, ships 5, machinery 20, steel (own) 30
  cell("331110", c("336111", "3363A0", "336411", "336611", "333517", "331110"), c(30, 10, 5, 5, 20, 30)),
  cell("331110", c("T001", "F02E00", "F04000", "F05000", "T007"), c(100, 0, 20, -50, 70)),
  # 333517 machine tools: intermediate 20 = MV 5, machinery (own) 10, steel 5; equipment investment 60+10, exports 10
  cell("333517", c("336111", "333517", "331110"), c(5, 10, 5)),
  cell("333517", c("F02E00", "F10E00", "F04000", "F01000"), c(60, 10, 10, 0)),
  # 541100 legal: intermediate 50 = steel 30, machinery 20; MV buys nothing (blank cells)
  cell("541100", c("331110", "333517"), c(30, 20)),
  cell("541100", "F01000", 50),
  # 336611 ships: no intermediate sales at all (final demand only)
  cell("336611", c("F06C00"), 40),
  # 336411 aircraft: one flagged (non-numeric) intermediate cell
  cell("336411", c("336111", "336411"), c(NA, 7)),
  # value-added and total rows are not commodities
  cell("V00100", "336111", 99), cell("T005", "336111", 999)
)
fx_rows <- data.frame(code = c("331110", "333517", "541100", "336611", "336411", "331314"),
                      label = c("Steel", "Machine tools", "Legal", "Ships", "Aircraft", "Secondary aluminum"),
                      stringsAsFactors = FALSE)

test_that("column and row roles", {
  expect_equal(cs_anchor_customers_column_type(c("336111", "S00500", "GSLGE", "T001", "F02E00", "F10S00")),
               c("industry", "industry", "industry", "total", "final_demand", "final_demand"))
  expect_equal(cs_anchor_customers_row_type(c("331110", "V00100", "T005", "S00300")),
               c("commodity", "value_added", "total", "commodity"))
})

test_that("buyer groups split 3364OT and keep unmapped codes apart", {
  g <- cs_anchor_customers_buyer_groups(c("336111", "3363A0", "336411", "336611", "333517", "331110", "999999"), fx_conc)
  expect_equal(g$group_id, c("motor_vehicles", "motor_vehicles", "aerospace", "other_transportation", "machinery",
                             "331", "unmapped:999999"))
  expect_equal(g$group_label[g$code == "331110"], "Primary metals")
  expect_equal(g$group_label[g$code == "336111"], unname(CS_ANCHOR_GROUPS["motor_vehicles"]))
})

test_that("statuses keep reported / zero / missing / not_available / not_applicable apart", {
  b <- cs_anchor_customers_basis_status(c(TRUE, TRUE, TRUE, FALSE, TRUE), c(0, 0, 1, 0, 0), c(10, 10, 10, 0, 0))
  expect_equal(b, c("ok", "ok", "not_available", "missing", "not_applicable"))
  expect_equal(cs_anchor_customers_share_status(c(5, 0, 5, NA, 0), b), b |> replace(1:2, c("reported", "zero")))
})

ind_cols <- unique(fx_use$col_code[cs_anchor_customers_column_type(fx_use$col_code) == "industry"])
groups <- cs_anchor_customers_buyer_groups(ind_cols, fx_conc)
tab <- cs_anchor_customers_shares(fx_use, groups, fx_rows)
row <- function(code) tab[tab$code == code, ]

test_that("shares of intermediate sales by buyer group", {
  s <- row("331110")
  expect_equal(s$total_intermediate_sales, 100)
  expect_equal(s$published_total_intermediate_t001, 100)
  expect_equal(s$mv_purchases, 40)
  expect_equal(s$mv_share_of_intermediate, 0.40)
  expect_equal(s$aerospace_share_of_intermediate, 0.05)
  expect_equal(s$other_transportation_share_of_intermediate, 0.05)
  expect_equal(s$machinery_share_of_intermediate, 0.20)
  expect_equal(s$mv_share_status, "reported")
  expect_true(s$mv_is_largest_buyer_group)
  expect_equal(s$mv_rank_among_buyer_groups, 1L)
  expect_equal(s$n_buying_groups, 5L)
  expect_equal(s$own_buyer_group, "331")
  expect_equal(s$largest_other_buyer_group, "motor_vehicles")
  expect_equal(s$top_detail_buyer_share, 0.30)  # 336111 ties with own industry 331110 at 30; code order breaks it
  expect_equal(s$top_detail_buyer, "331110")
  expect_false(s$top_detail_buyer_is_mv)
})

test_that("total use excludes imports; equipment investment is reported but not allocated", {
  s <- row("331110")
  expect_equal(s$total_use_excl_imports, 120)           # 100 intermediate + 20 exports (imports -50 excluded)
  expect_equal(s$exports_share_of_use, 20 / 120)
  expect_equal(s$mv_share_of_use, 40 / 120)
  m <- row("333517")
  expect_equal(m$total_intermediate_sales, 20)
  expect_equal(m$mv_share_of_intermediate, 0.25)
  expect_equal(m$equipment_investment_all_buyers, 70)    # F02E00 + F10E00, no buyer attached
  expect_equal(m$total_use_excl_imports, 100)
  expect_equal(m$equipment_investment_share_of_use, 0.70)
  expect_equal(m$intermediate_share_of_use, 0.20)
  expect_equal(m$machinery_share_of_intermediate, 0.50)
  expect_equal(m$largest_buyer_group, "machinery")       # own group
  expect_false(m$mv_is_largest_buyer_group)
  expect_equal(m$mv_rank_among_buyer_groups, 2L)
  expect_equal(m$mv_rank_excl_own_group, 1L)             # tie with 331 at 5: rank 'min'
  expect_match(m$note, "intra-group")
})

test_that("zero, missing, not_applicable and not_available rows are never imputed", {
  z <- row("541100")
  expect_equal(z$mv_share_status, "zero")
  expect_equal(z$mv_share_of_intermediate, 0)
  expect_true(is.na(z$mv_rank_among_buyer_groups))
  expect_false(z$mv_is_largest_buyer_group)
  a <- row("336611")
  expect_equal(a$share_basis_status, "not_applicable")
  expect_true(is.na(a$mv_share_of_intermediate))
  expect_true(is.na(a$mv_is_largest_buyer_group))
  f <- row("336411")
  expect_equal(f$mv_share_status, "not_available")
  expect_equal(f$n_flagged_intermediate_cells, 1L)
  expect_true(is.na(f$mv_share_of_intermediate))
  m <- row("331314")
  expect_false(m$in_use_table)
  expect_equal(m$mv_share_status, "missing")
  expect_true(is.na(m$total_intermediate_sales))
  expect_true(is.na(m$mv_share_of_intermediate))
  expect_false(any(c("V00100", "T005") %in% tab$code))
})

test_that("ties at the top are not called a motor-vehicle lead", {
  u <- rbind(cell("331110", c("336111", "333517"), c(10, 10)))
  t2 <- cs_anchor_customers_shares(u, groups, data.frame(code = "331110", label = "Steel"))
  expect_true(t2$largest_buyer_group_tied)
  expect_equal(t2$mv_rank_among_buyer_groups, 1L)
  expect_false(t2$mv_is_largest_buyer_group)
})

test_that("chart data covers focus rows, keeps NA for missing rows, and use split sums to 1", {
  focus <- data.frame(focus_group = "Materials", code = c("331110", "331314"), short_label = c("Steel", "Sec. Al"),
                      stringsAsFactors = FALSE)
  cd <- cs_anchor_customers_chart_data(tab, focus)
  expect_equal(nrow(cd), 2 * 4 + 2 * 4)
  expect_true(all(is.na(cd$value[cd$code == "331314"])))
  uses <- cd[cd$code == "331110" & cd$panel == "uses", ]
  expect_equal(sum(uses$value), 1)
  expect_equal(cd$value[cd$code == "331110" & cd$series == "motor_vehicles"], 0.40)
  f <- cs_anchor_customers_focus()
  expect_false(anyDuplicated(f$code) > 0)
  expect_true(all(c("333514", "333511", "333517", "335911", "334413", "331110") %in% f$code))
})
