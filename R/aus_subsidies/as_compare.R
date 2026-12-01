# Cross-country comparison of subsidy-value ledgers (US federal spending tracker, Australia, Japan, Korea). Pure: data
# frames in, data frames out; IO in scripts/53_chart_subsidy_gdp.R.
#
# Coverage follows the NEIS policy framework: every fiscal instrument archetype in config/industrial_policy/
# instruments.csv (RD&D, demonstration, grants, tax credits, production incentives, loans, guarantees, equity,
# procurement, offtake, stockpiles, export finance, workforce, enabling infrastructure, public data...), every NIPO
# technology and stage in and adjacent scope, and demand-side technology purchase and deployment incentives. Only
# out-of-scope lines and programme administration are dropped. Consumer energy-price relief is not a NEIS instrument
# and is not counted. Everything is at subsidy value (grants, tax credits, RD&D and paid contracts in full; loans,
# guarantees and equity at their below-market part), nominal USD, shown as a share of nominal GDP. CEEPR RC-2026-10 is
# a QC check on the areas of overlap only (battery, EV, rare-earth and wind manufacturing), not a scope limit.

AS_DROP_ARCHETYPES <- c("out_of_scope", "program_administration")
AS_RDD_ARCHETYPES <- c("rd_grant_mission", "demonstration_funding")
AS_MANUFACTURING_STAGES <- c("Refining", "Components", "Assembly")
AS_SUPPORT_TYPES <- c("RD&D", "Grants", "Tax credits", "Purchase and deployment incentives", "Loans and equity (subsidy value)",
                      "Non-EV vehicles and transport", "Fossil fuel producer support")
AS_SET_ASIDE_TYPES <- c("Non-EV vehicles and transport", "Fossil fuel producer support")
AS_FOSSIL_TECHS <- c("Oil", "Gas", "Coal")
AS_TRANSPORT_TECHS <- c("Transport (non-EV)")

# Two kinds of support are set aside as their own segments (any instrument except RD&D), so they are not read as clean
# industrial strategy: support to oil, gas and coal (Pemex, REPETRO, Trans Mountain, Eskom's coal fleet), and support to
# combustion vehicles and other non-EV transport (South Africa's APDP, Brazil's automotive regimes). RD&D stays RD&D:
# IEA totals carry their small fossil share without a split.
as_segment_type <- function(type, tech) {
  keep <- is.na(tech) | type == "RD&D"
  ifelse(!keep & tech %in% AS_FOSSIL_TECHS, "Fossil fuel producer support",
    ifelse(!keep & tech %in% AS_TRANSPORT_TECHS, "Non-EV vehicles and transport", type))
}

as_support_type <- function(instrument, archetype) {
  ifelse(archetype %in% AS_RDD_ARCHETYPES, "RD&D",
    ifelse(instrument %in% c("tax_credit") | archetype %in% c("investment_tax_credit"), "Tax credits",
      ifelse(instrument %in% c("loan", "guarantee", "equity", "convertible_note") |
               archetype %in% c("concessional_loan", "loan_guarantee", "public_equity"), "Loans and equity (subsidy value)", "Grants")))
}

# Rows -> country x measure x type totals for a window. `df` needs year, scope, archetype, stage, type, usd.
# The manufacturing measure leaves RD&D out: IEA RD&D budgets carry a technology but no supply-chain stage.
as_country_totals <- function(df, country, years) {
  x <- df[df$year %in% years & df$scope %in% c("in", "adjacent") & !(df$archetype %in% AS_DROP_ARCHETYPES), , drop = FALSE]
  one <- function(d, measure) {
    if (!nrow(d)) return(data.frame(country = character(), measure = character(), type = character(), usd = numeric()))
    a <- stats::aggregate(usd ~ type, data = d, FUN = sum)
    data.frame(country = country, measure = measure, type = a$type, usd = a$usd, stringsAsFactors = FALSE)
  }
  rbind(one(x, "All energy and minerals industrial policy support"),
        one(x[x$stage %in% AS_MANUFACTURING_STAGES & x$type != "RD&D", , drop = FALSE], "Manufacturing (refining, components, assembly)"))
}

# IEA public RD&D (national-currency millions, tech TOTAL) -> ledger-shaped rows for one country.
as_iea_rdd_rows <- function(iea, iso3, usd_per_lcu) {
  x <- iea[iea$iso3 == iso3 & iea$tech == "TOTAL", , drop = FALSE]
  if (!nrow(x)) return(data.frame(year = integer(), scope = character(), archetype = character(), stage = character(), type = character(), usd = numeric()))
  data.frame(year = as.integer(x$year), scope = "in", archetype = "rd_grant_mission", stage = "All", type = "RD&D",
             usd = as.numeric(x$lcu_m) * 1e6 * usd_per_lcu(as.integer(x$year)))
}

# Spread multi-year RD&D fund ceilings evenly over the fund's life (Japan's Green Innovation Fund, FY2021-FY2030).
as_spread_fund <- function(total_usd, years) data.frame(year = years, usd = total_usd / length(years))

# Totals -> annual average share of GDP (sum of support / sum of GDP over the window, in percent).
as_share_of_gdp <- function(totals, gdp, years) {
  g <- stats::aggregate(gdp_usd ~ country, data = gdp[gdp$year %in% years, , drop = FALSE], FUN = sum)
  totals$pct_gdp <- 100 * totals$usd / g$gdp_usd[match(totals$country, g$country)]
  totals
}
