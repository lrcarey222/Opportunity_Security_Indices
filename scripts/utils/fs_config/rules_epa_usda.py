"""EPA and USDA award rules on assistance-listing titles (field, regex, cells, archetype, scope, confidence, ips, note)."""
ROWS = [
 # ---- EPA (66.xxx) ----
 ["cfda", r"SOLAR FOR ALL|134\(A\)\(1\)|ZERO EMISSION TECHNOLOGIES", "Solar|Deployment:0.8;Batteries|Deployment:0.2", "capital_grant", "in", "high", "", "GGRF Solar for All (IRA 60103); terminated in 2025."],
 ["cfda", r"NATIONAL CLEAN INVESTMENT|CLEAN COMMUNITIES INVESTMENT|GREENHOUSE GAS REDUCTION FUND",
  "Solar|Deployment:0.3;Buildings efficiency|Deployment:0.35;Electric Vehicles|Deployment:0.15;Batteries|Deployment:0.1;Electric Grid|Deployment:0.1",
  "concessional_loan", "in", "low", "", "GGRF National Clean Investment Fund and Clean Communities Investment Accelerator (IRA 60103); grants to green-finance intermediaries, terminated in 2025; mix assumed."],
 ["cfda", r"CLEAN SCHOOL BUS", "Electric Vehicles|Deployment:0.9;Transport (non-EV)|All:0.1", "capital_grant", "in", "high", "", "IIJA Clean School Bus (mostly electric)."],
 ["cfda", r"HEAVY.DUTY", "Electric Vehicles|Deployment", "capital_grant", "in", "high", "", "IRA 60101 Clean Heavy-Duty Vehicles."],
 ["cfda", r"CLEAN PORTS|AIR POLLUTION AT PORTS", "Electric Vehicles|Deployment:0.5;Transport (non-EV)|All:0.5", "capital_grant", "in", "medium", "", "IRA 60102 Clean Ports."],
 ["cfda", r"DIESEL EMISSION|CLEAN DIESEL", "Electric Vehicles|Deployment:0.3;Transport (non-EV)|All:0.7", "capital_grant", "adjacent", "medium", "", "DERA (diesel replacement, part electric)."],
 ["cfda", r"CLIMATE POLLUTION REDUCTION", "Cross-cutting energy|All", "capital_grant", "adjacent", "medium", "", "IRA 60114 CPRG; implementation grants span sectors (award text could split)."],
 ["cfda", r"METHANE EMISSIONS REDUCTION", "Gas|Extraction:0.6;Oil|Extraction:0.4", "capital_grant", "in", "medium", "US-IRA-METHANE", "IRA 60113 Methane Emissions Reduction Program grants."],
 ["cfda", r"ENVIRONMENTAL PRODUCT DECLARATION|LOW EMBODIED CARBON", "Industrial decarbonisation|All", "public_data_information", "adjacent", "high", "", "IRA 60112, 60116."],
 ["cfda", r"^66\.", "Out of scope|All", "capital_grant", "out", "medium", "", "Other EPA assistance (water revolving funds, Superfund, brownfields, air and environmental justice grants)."],
 # ---- USDA (10.xxx) ----
 ["cfda", r"RURAL ENERGY FOR AMERICA", "Solar|Deployment:0.7;Batteries|Deployment:0.1;Wind|Deployment:0.1;Geothermal|Deployment:0.1", "capital_grant", "in", "medium", "", "REAP grants and loan guarantees (IRA 22002 added funds)."],
 ["cfda", r"EMPOWERING RURAL AMERICA|NEW ERA", "Solar|Deployment:0.4;Wind|Deployment:0.3;Batteries|Deployment:0.2;Electric Grid|Deployment:0.1", "capital_grant", "in", "low", "", "IRA 22004 New ERA."],
 ["cfda", r"POWERING AFFORDABLE CLEAN ENERGY|\bPACE\b", "Solar|Deployment:0.6;Wind|Deployment:0.2;Batteries|Deployment:0.2", "concessional_loan", "in", "low", "", "IRA 22001 PACE loans."],
 ["cfda", r"RURAL ENERGY SAVINGS", "Buildings efficiency|Deployment", "concessional_loan", "adjacent", "high", "", ""],
 ["cfda", r"HIGH ENERGY COST", "Electric Grid|Deployment:0.5;Solar|Deployment:0.3;Batteries|Deployment:0.2", "capital_grant", "in", "low", "", ""],
 ["cfda", r"BIOREFINER|ADVANCED BIOFUEL|BIOENERGY", "Bioenergy and fuels|All", "loan_guarantee", "adjacent", "high", "", "9003 biorefinery guarantees; advanced biofuel payments."],
 ["cfda", r"ELECTRIFICATION|ELECTRIC", "Electric Grid|Deployment:0.7;Gas|Deployment:0.1;Solar|Deployment:0.1;Batteries|Deployment:0.1", "concessional_loan", "in", "low", "US-RURAL-TRIBAL-ENERGY-FINANCE", "RUS electric loans to co-ops (mostly distribution); split assumed."],
 ["cfda", r"^10\.", "Out of scope|All", "concessional_loan", "out", "medium", "", "RUS water, telecom and other USDA loans."],
]
