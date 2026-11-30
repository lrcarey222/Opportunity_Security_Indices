# Cross-country comparison of subsidy-value ledgers (US federal spending tracker, Australia, Japan, Korea). Pure: data
# frames in, data frames out; IO in scripts/53_chart_subsidy_gdp.R.
#
# Common basis: subsidy value (grants, tax credits and paid contracts in full; loans, guarantees and equity at their
# below-market part), domestic only, in-scope and adjacent technologies, R&D and non-subsidy archetypes excluded,
# consumer purchase incentives excluded; nominal USD; shown as a share of nominal GDP.

AS_NON_SUBSIDY <- c("rd_grant_mission", "permitting_reform", "public_data_information", "program_administration",
                    "standards_certification_testing", "out_of_scope")
AS_MANUFACTURING_STAGES <- c("Refining", "Components", "Assembly")

# Support type for the chart: grants (incl. paid production contracts), tax credits, financing (loan, guarantee and
# equity subsidy value).
as_support_type <- function(instrument, archetype) {
  ifelse(instrument %in% c("tax_credit") | archetype %in% c("investment_tax_credit"), "Tax credits",
         ifelse(instrument %in% c("loan", "guarantee", "equity", "convertible_note") |
                  archetype %in% c("concessional_loan", "loan_guarantee", "public_equity"), "Loans and equity (subsidy value)", "Grants"))
}

# Rows -> country x measure x type totals for a window. `df` needs year, scope, archetype, stage, type, usd.
as_country_totals <- function(df, country, years) {
  x <- df[df$year %in% years & df$scope %in% c("in", "adjacent") & !(df$archetype %in% AS_NON_SUBSIDY), , drop = FALSE]
  one <- function(d, measure) {
    if (!nrow(d)) return(data.frame(country = character(), measure = character(), type = character(), usd = numeric()))
    a <- stats::aggregate(usd ~ type, data = d, FUN = sum)
    data.frame(country = country, measure = measure, type = a$type, usd = a$usd, stringsAsFactors = FALSE)
  }
  rbind(one(x, "All energy and minerals industrial support"), one(x[x$stage %in% AS_MANUFACTURING_STAGES, , drop = FALSE], "Manufacturing (refining, components, assembly)"))
}

# Totals -> annual average share of GDP (sum of support / sum of GDP over the window, in percent).
as_share_of_gdp <- function(totals, gdp, years) {
  g <- stats::aggregate(gdp_usd ~ country, data = gdp[gdp$year %in% years, , drop = FALSE], FUN = sum)
  totals$pct_gdp <- 100 * totals$usd / g$gdp_usd[match(totals$country, g$country)]
  totals
}
