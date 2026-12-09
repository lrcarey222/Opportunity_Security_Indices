"""Program map rows for EPA and USDA (acct, pa_regex, cells, arch, stage, scope, conf, ips, by_family, support, note)."""
ROWS = [
 ["068-0103", ".*", "AWARD_MIX", "capital_grant", "System Integration", "in", "medium", "", "", "",
  "STAG: water revolving funds (out), GGRF and Solar for All (IRA 2022/2024), clean school bus, heavy-duty vehicles, ports, CPRG; split by EPA awards from the same TAS."],
 ["068-0108", ".*", "AWARD_MIX", "capital_grant", "System Integration", "in", "low", "", "", "",
  "EPM incl. IRA 2022/2026 programmes; program activity UNKNOWN, so split by awards from the same TAS (operations without awards stay unclassified)."],
 ["068-0107", ".*", "AWARD_MIX", "rd_grant_mission", "Applied Innovation", "in", "low", "", "", "", "Science and Technology; split by awards."],
 ["068-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "", "Superfund, WIFIA, LUST and other EPA accounts."],
 ["012-1908", ".*", "AWARD_MIX", "capital_grant", "System Integration", "in", "medium", "", "", "", "REAP grants and loan guarantee subsidy."],
 ["012-1230", "22004", "Solar|Deployment:0.4;Wind|Deployment:0.3;Batteries|Deployment:0.2;Electric Grid|Deployment:0.1", "capital_grant",
  "System Integration", "in", "low", "US-RURAL-TRIBAL-ENERGY-FINANCE", "", "",
  "IRA 22004 Empowering Rural America (New ERA) grants: absent from USAspending award data (2026-11-28), present here; "
  "technology shares as in the award rules."],
 ["012-1230", ".*", "Electric Grid|Deployment:0.6;Gas|Deployment:0.085;Solar|Deployment:0.085;Batteries|Deployment:0.08;Out of scope|All:0.15",
  "concessional_loan", "System Integration", "in", "low", "US-RURAL-TRIBAL-ENERGY-FINANCE", "", "",
  "Rural Electrification and Telecommunications Loans programme account: loan subsidy, re-estimates and administration. The "
  "loans are funded from financing accounts, so award mixes do not reach this account; electric loans (about 85% of volume, "
  "incl. IRA 22001 PACE) take the rural electric award mix, telecom stays out."],
 ["012-2042", ".*", "Electric Grid|Deployment:0.5;Solar|Deployment:0.3;Batteries|Deployment:0.2", "capital_grant", "System Integration", "in", "low", "", "", "", "High Energy Cost Grants."],
 ["012-3106", ".*", "Bioenergy and fuels|All", "loan_guarantee", "Early Adopters", "adjacent", "high", "", "", "", "Biorefinery Assistance (9003)."],
 ["012-2073", ".*", "Bioenergy and fuels|All", "production_incentive", "Market Expansion", "adjacent", "high", "", "", "", "Bioenergy Program for Advanced Biofuels and repowering payments."],
 ["012-*", "EMPOWERING RURAL|NEW ERA|POWERING AFFORDABLE|\\bPACE\\b|RURAL ENERGY|2200[1-4]", "AWARD_MIX", "capital_grant", "System Integration", "in", "low", "", "", "",
  "IRA Title II energy programmes (New ERA, PACE, REAP additions) in whatever account carries them. IRA conservation, forestry "
  "and borrower-relief money falls to the out-of-scope default."],
 ["012-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "", "Nutrition, farm, forest, housing, water and telecom programmes."],
 ["083-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "medium", "", "", "", "Ex-Im programme and administrative accounts; energy deals are picked out at award level."],
]
