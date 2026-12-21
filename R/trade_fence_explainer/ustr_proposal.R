# The 25 November 2026 USTR proposed actions in the 14 Section 301 structural-excess-capacity (SECP) investigations, as
# an extra tariff scenario on top of the 4 December 2026 statutory regime (scripts/trade_fence_explainer/01_build_data.R).
# Pure: line data and the reference tables in (data/reference/trade_fence_explainer/ustr_301_excess_capacity_*.csv),
# added duty out. These are PROPOSED actions, not in force; the Dec 4 regime is unchanged.
#
# How the notices are read (each assumption is listed in outputs/trade_fence_explainer/DATA_GAPS.md):
# - Rate: the "up to" rate at its maximum. Scenarios: base = the headline rate of each notice; high = the alternative
#   rate if consultations/commitments are judged unsatisfactory (EU, Japan, Switzerland 20; Korea, Taiwan, Indonesia,
#   Malaysia, Thailand, Cambodia 25; Bangladesh 20; China 40 on all goods); India, Singapore and Vietnam propose no higher
#   rate (their alternative is a LOWER rate if an agreement is reached: 17, 10, 20), used in the `deal` sensitivity.
# - Netting: "net of MFN rates and existing Section 301 tariffs" (EU, Japan, Korea, Switzerland, Taiwan base):
#   added = max(0, rate - MFN - existing 301), so MFN + 301 + added = max(rate, MFN + 301); "net of existing Section 301
#   tariffs": added = max(0, rate - existing 301), on top of MFN; China: net of the Section 301 forced-labour duty only,
#   so China's 2018 lists and four-year-review increases stack. MFN = the line's 2024 applied duty rate (the 2018-24
#   Section 232 metals duty and the expired Section 201 safeguard taken out); existing 301 = the line's 2025-26 Section
#   301 duty on 4 December (the engine's full minus no-301 variant, China's four-year-review steps included).
# - Exemptions (13 economies): the notice's Annex (HTSUS 8-digit provisions; scope-limited "Ex", "Aircraft" and
#   "Pharma" provisions are treated as wholly exempt, an upper bound on the exemption) and goods under the listed
#   Section 232 actions: metals, copper and derivatives, passenger vehicles, light trucks and parts (the line's Section
#   232 class), medium- and heavy-duty vehicles and parts (HS 8701, 8702, 8704-8709, 8716), wood products (timber
#   class), patented pharmaceuticals (HS 3002-3004, all of them: upper bound) and semiconductor articles (HS 8541 except
#   photovoltaic cells and modules 8541.42/43, and HS 8542). Polysilicon derivatives (8541.42/43, 3818) are NOT exempt:
#   the Section 232 polysilicon action is not among the listed categories.
# - China: no Section 232 exemption; Annex A goods up to 10% (read as net of the forced-labour duty, like the headline
#   rate); Annex B (the US-China Board of Trade 30-for-30 list) exempt; the high case is 40% on all goods.
# - AD/CVD, Section 338 and other Chapter 99 duties are unchanged and stack.

TFE_USTR_TARGETS <- c("BGD", "KHM", "CHN", "EU", "IND", "IDN", "JPN", "KOR", "MYS", "SGP", "CHE", "TWN", "THA", "VNM")
TFE_USTR_MHDV_HS4 <- c("8701", "8702", "8704", "8705", "8706", "8707", "8708", "8709", "8716")
TFE_USTR_PHARMA_HS4 <- c("3002", "3003", "3004")

# The USTR economy of each trade partner (EU members -> "EU"); NA where no action is proposed.
tfe_ustr_economy <- function(iso3, eu27) {
  e <- ifelse(iso3 %in% eu27, "EU", iso3)
  ifelse(e %in% TFE_USTR_TARGETS, e, NA_character_)
}

# HTSUS 8-digit provision "dddd.dd.dd" of a 10-digit line.
tfe_hts8 <- function(hs10) paste0(substr(hs10, 1, 4), ".", substr(hs10, 5, 6), ".", substr(hs10, 7, 8))

# Section 232 categories the notices exempt (non-China): TRUE where the line is in one of them.
tfe_ustr_232_exempt <- function(hs10, s232) {
  hs4 <- substr(hs10, 1, 4); hs6 <- substr(hs10, 1, 6)
  (!is.na(s232) & s232 %in% c("232 metals", "232 copper", "232 autos & parts", "232 timber")) |
    hs4 %in% TFE_USTR_MHDV_HS4 | hs4 %in% TFE_USTR_PHARMA_HS4 |
    hs4 == "8542" | (hs4 == "8541" & !hs6 %in% c("854142", "854143"))
}

# Added duty (percentage points) of the proposed action on each line under a scenario ("base", "high" or "deal").
# econ: ustr_301_excess_capacity_2026-11-25.csv; hts: ustr_301_excess_capacity_hts.csv. mfn, ex301, fl301: the line's
# MFN rate, existing 2025-26 Section 301 duty and (China) forced-labour Section 301 duty, in percent. Returns a data
# frame: economy, exempt_reason ("" if covered), rate, added.
tfe_ustr_added <- function(hs10, iso3, s232, mfn, ex301, fl301, econ, hts, scenario = c("base", "high", "deal"), eu27) {
  scenario <- match.arg(scenario)
  code <- tfe_ustr_economy(iso3, eu27)
  r <- econ[match(code, econ$economy_code), , drop = FALSE]
  num <- function(x) suppressWarnings(as.numeric(x))
  rate <- switch(scenario, base = num(r$rate_base_pct), high = num(r$rate_high_pct),
                 deal = ifelse(is.na(num(r$rate_if_agreement_pct)), num(r$rate_base_pct), num(r$rate_if_agreement_pct)))
  rule <- if (scenario == "high") r$rule_high else r$rule_base
  h8 <- tfe_hts8(hs10)
  key <- paste(code, h8)
  hx <- hts[hts$economy_code != "CHN" | hts$annex == "annex_b", ]
  exempt_annex <- key %in% paste(hx$economy_code, hx$hts)
  annex_a_cn <- code %in% "CHN" & key %in% paste("CHN", hts$hts[hts$economy_code == "CHN" & hts$annex == "annex_a"])
  exempt_232 <- !code %in% "CHN" & tfe_ustr_232_exempt(hs10, s232)
  is_cn <- code %in% "CHN"
  if (scenario != "high") rate[is_cn & annex_a_cn] <- 10
  if (scenario == "high") { exempt_annex[is_cn] <- FALSE }          # 40% "on all goods of China"
  z <- function(x) ifelse(is.na(x), 0, x)
  added <- ifelse(rule %in% "mfn_301", pmax(0, rate - z(mfn) - z(ex301)),
           ifelse(rule %in% "s301", pmax(0, rate - z(ex301)),
           ifelse(rule %in% "fl301", pmax(0, rate - z(fl301)), 0)))
  reason <- ifelse(is.na(code), "not a USTR target", ifelse(exempt_annex, ifelse(is_cn, "China Annex B", "annex"),
                   ifelse(exempt_232, "Section 232 category", "")))
  added[reason != "" | is.na(added)] <- 0
  data.frame(economy = code, exempt_reason = reason, rate = ifelse(reason == "", rate, NA_real_), added = added,
             china_annex_a = annex_a_cn & scenario != "high", stringsAsFactors = FALSE)
}

# Share of import weight facing a positive added duty, by group (for "import exposure to proposed duties").
tfe_ustr_exposure <- function(w, added, by) {
  tw <- tapply(w, by, sum)
  aw <- tapply(w * (added > 0), by, sum)
  data.frame(group = names(tw), weight = as.numeric(tw), exposed_share = as.numeric(aw / tw), stringsAsFactors = FALSE)
}
