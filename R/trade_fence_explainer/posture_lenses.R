# The strategic-posture question of the trade-fence explainer broken into its three lenses (charts 05c-05e). Pure:
# the chart-5 audit table and the posture engine's USA rows in, one table per lens out.
#
# - Secure: is the US defending where it is vulnerable? Supply-chain need (the posture engine's vulnerability measure,
#   producing stages) against the fence on coercive suppliers.
# - Compete: is the US developing industries where it could be competitive? Strategic Industrial Value (the prize; a
#   property of the technology and stage, so nearly the same for the US and its allies) against the fence on all
#   suppliers, with the Yards & Fences choice (Preserve, Catch Up, Partner, Watch, Secure) saying where the US, or
#   its allies, could compete.
# - Deploy: is the US encouraging deployment where it is demanded? Deployment need (Deployment & Use stage), or one of
#   its families (demand adequacy), against the fence on the goods used to deploy each technology (the Assembly basket).
# The fences are the Trade Restrictiveness Index on the 4 December 2026 regime (observed August 2026 duty plus the
# modelled statutory changes and AD/CVD in force), as in chart 5.

TFE_CHOICE_LABEL <- c(secure = "Secure", preserve = "Preserve", catch_up = "Catch Up", partner = "Partner", accelerate = "Accelerate",
                      watch = "Watch", not_assessed = "Not assessed")

tfe_posture_usa <- function(posture, iso3 = "USA") {
  p <- posture[posture$iso3 == iso3, , drop = FALSE]
  names(p)[names(p) == "supply_chain"] <- "stage"
  p
}

tfe_lens_quadrant <- function(x_high, y_high, labels) {
  ifelse(x_high & y_high, labels[1], ifelse(x_high, labels[2], ifelse(y_high, labels[3], labels[4])))
}

# `audit`: 05_yards_fences_audit.csv (tech, stage, strategic_choice, imports_usd, thin, tri_*_dec4, verdict4);
# `posture`: the engine's USA rows (tfe_posture_usa()). `high_fence`: the audit's high-fence line (percent).
tfe_posture_lenses <- function(audit, posture, high_fence = 15, high_deploy = 0.6, deploy_x = "deployment_need") {
  a <- audit[!is.na(audit$verdict4) & nzchar(as.character(audit$verdict4)), , drop = FALSE]
  m <- merge(a, posture, by = c("tech", "stage"), all.x = TRUE, suffixes = c("", "_posture"))
  m$choice <- unname(TFE_CHOICE_LABEL[as.character(m$strategic_choice)])
  lg <- function(v) toupper(as.character(v)) %in% c("TRUE", "T", "1")
  prod <- m[m$stage != "Deployment", , drop = FALSE]
  dep <- m[m$stage == "Deployment", , drop = FALSE]

  secure <- data.frame(tech = prod$tech, stage = prod$stage, choice = prod$choice,
                       supply_chain_need = prod$supply_chain_need, need_score = prod$supply_chain_need_score, need_high = lg(prod$need_high),
                       security_rationale = prod$security_rationale, coercive_import_share = prod$coercive_import_share,
                       tri_coercive = prod$tri_coercive_dec4, tri_all = prod$tri_all_dec4, imports_usd = prod$imports_usd, thin = lg(prod$thin),
                       stringsAsFactors = FALSE)
  secure$quadrant <- tfe_lens_quadrant(secure$need_high, secure$tri_coercive >= high_fence,
                                       c("Vulnerable and fenced", "Vulnerable, little fence", "Fenced, less vulnerable", "Neither"))

  compete <- data.frame(tech = prod$tech, stage = prod$stage, choice = prod$choice,
                        strategic_industrial_value = prod$strategic_industrial_value, prize_high = lg(prod$prize_high),
                        siv_market = prod$siv_market, siv_commons = prod$siv_commons, siv_option = prod$siv_option,
                        competitive_position = prod$competitive_position_score, cp_high = lg(prod$cp_high),
                        tri_all = prod$tri_all_dec4, tri_trusted = prod$tri_trusted_dec4, imports_usd = prod$imports_usd, thin = lg(prod$thin),
                        stringsAsFactors = FALSE)
  compete$could_compete <- compete$choice %in% c("Preserve", "Catch Up")
  compete$quadrant <- tfe_lens_quadrant(compete$prize_high, compete$tri_all >= high_fence,
                                        c("Valuable and protected", "Valuable, little protection", "Protected, lower value", "Neither"))

  # Deployment need and its three families: dn_<family> is the family percentile within the technology across
  # economies (what deployment_need averages); dn_<family>_score is the mean of its measure percentiles before that
  # ranking. `deploy_x` picks the measure the lens reads (deployment_need, or one family such as dn_demand).
  col <- function(n) if (n %in% names(dep)) dep[[n]] else rep(NA, nrow(dep))
  deploy <- data.frame(tech = dep$tech, stage = dep$stage, choice = dep$choice,
                       deployment_need = dep$deployment_need,
                       dn_demand = col("dn_demand"), dn_policy_gap = col("dn_policy_gap"), dn_system = col("dn_system"),
                       dn_demand_score = col("dn_demand_score"), dn_policy_gap_score = col("dn_policy_gap_score"), dn_system_score = col("dn_system_score"),
                       dn_demand_note = col("dn_demand_note"), dn_confidence = dep$dn_confidence,
                       tri_all = dep$tri_all_dec4, tri_trusted = dep$tri_trusted_dec4, imports_usd = dep$imports_usd, stringsAsFactors = FALSE)
  if (!deploy_x %in% names(deploy)) stop("tfe_posture_lenses(): deploy_x '", deploy_x, "' is not a deployment measure.")
  deploy$lens_x <- deploy[[deploy_x]]
  deploy$lens_x_measure <- deploy_x
  deploy$need_high <- !is.na(deploy$lens_x) & deploy$lens_x >= high_deploy
  deploy$quadrant <- tfe_lens_quadrant(deploy$need_high, deploy$tri_all >= high_fence,
                                       c("Demanded but taxed", "Demanded and open", "Taxed, less demanded", "Neither"))
  list(secure = secure, compete = compete, deploy = deploy)
}
