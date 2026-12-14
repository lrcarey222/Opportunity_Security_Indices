"""Program map rows for DOT, Interior, Commerce, Treasury, GSA, HUD and DoD (DPA Fund).
Row: acct, pa_regex, cells, arch, stage, scope, conf, ips, by_family, support, note[, defc_regex].

Rules of thumb, so these agencies sit consistently with NIPO and the DOE / EPA / USDA rows:
- follow NIPO's treatment where it has a record (AML reclamation = Coal|Recovery, coal-community support = Coal,
  federal leasing = fossil extraction under permitting_reform);
- regulators and safety enforcement (BSEE, PHMSA, FAA, NHTSA) are out, as FERC and NRC are in the DOE rows;
- where a File B line bundles an energy programme with others, split it by the awards it funds (File C, AWARD_MIX) when
  they are pulled (FHWA 069-0548, FTA 069-2812); otherwise use the statutory share of the line's appropriation and
  mark it low or medium confidence (the share is of budget authority, so it misstates obligations while one programme
  obligates faster than the rest);
- Treasury elective payments and point-of-sale credits are tax expenditures paid as outlays: they also appear in the
  tax-expenditure outlay ledger, and the ledgers are never added.
"""
IIJA = r"^(Z|1)$"
X = "Cross-cutting energy|All"
C45X = ("Solar|Components:0.25;Solar|Assembly:0.1;Batteries|Components:0.3;Batteries|Assembly:0.15;Wind|Components:0.05;"
        "Wind|Assembly:0.05;Batteries|Refining:0.05;Electric Vehicles|Refining:0.05")
C48 = "Solar|Deployment:0.6;Batteries|Deployment:0.3;Wind|Deployment:0.05;Geothermal|Deployment:0.05"
TE_NOTE = "Also in the tax-expenditure outlay ledger (Treasury Table 5); never add the two."

ROWS = [
 # ---- Transportation ----
 ["069-0548", "^HIGHWAY INFRASTRUCTURE PROGRAMS$", "AWARD_MIX", "enabling_infrastructure",
  "Market Expansion", "in", "high", "US-NEVI-CFI", "", "",
  "IIJA Div. J highway infrastructure programs (USD 9.454bn a year: NEVI formula USD 1bn, the rest mainly bridges). Split by "
  "the IIJA obligations of the awards this account funds (File C): NEVI has its own assistance listing, 20.277. The "
  "statutory share (10.6%) was used until 2026-11-29.", IIJA],
 ["069-8083", "CHARGING AND FUELING", "Electric Vehicles|Deployment:0.9;Green Hydrogen|Deployment:0.1", "enabling_infrastructure",
  "Market Expansion", "in", "high", "US-NEVI-CFI", "", "", "Charging and Fueling Infrastructure discretionary grants (IIJA, USD 2.5bn)."],
 ["069-2812", "^IIJA ACT", "AWARD_MIX", "capital_grant", "Market Expansion", "in", "medium",
  "US-FTA-LOW-NO", "", "",
  "IIJA Div. J transit infrastructure grants (USD 2.05bn a year: Low or No Emission buses USD 1.05bn, State of Good Repair "
  "USD 0.95bn; FTA FY2025 apportionments notice, Federal Register doc. 2025-17784). Split by the IIJA obligations of the "
  "awards this account funds (File C); bus awards (20.526) by fleet type in their descriptions (rules_dot.py). The "
  "statutory share (51%) was used until 2026-11-29."],
 ["069-1402", ".*", "Gas|Deployment", "capital_grant", "Market Expansion", "in", "high", "", "", "",
  "Natural Gas Distribution Infrastructure Safety and Modernization grants (IIJA, USD 1bn): replacing leak-prone municipal gas mains."],
 ["069-1339", "SUSTAINABLE AVIATION FUEL", "Bioenergy and fuels|All", "capital_grant", "Early Adopters", "adjacent", "high", "", "", "",
  "IRA 40007 FAST-SAF grants."],
 ["069-1339", "INFLATION REDUCTION", X, "capital_grant", "Early Adopters", "adjacent", "medium", "", "", "",
  "IRA 40007 FAST-Tech low-emission aviation technology grants and administration."],
 ["069-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "",
  "Highways, transit, rail, aviation, maritime and safety programmes. The carbon reduction programme and CMAQ fund some EV "
  "charging but are not separable and stay out."],
 # ---- Interior ----
 ["014-5015", "ENVIRONMENTAL RESTORATION", "Coal|Recovery", "capital_grant", "Market Expansion", "in", "high", "US-IIJA-AML", "", "",
  "Abandoned mine land reclamation grants (IIJA USD 11.3bn plus SMCRA fees); NIPO records it as Coal|Recovery."],
 ["014-2641", ".*", "Oil|Recovery:0.5;Gas|Recovery:0.5", "capital_grant", "Market Expansion", "in", "medium", "", "", "",
  "Energy Community Revitalization Program: orphaned oil and gas well plugging and remediation (IIJA 40601, USD 4.7bn); "
  "treated like AML reclamation."],
 ["014-1109", "^ENERGY AND MINERALS$", "Oil|Extraction:0.45;Gas|Extraction:0.3;Coal|Extraction:0.1;Geothermal|Extraction:0.05;"
  "Solar|Deployment:0.05;Wind|Deployment:0.05", "permitting_reform", "", "in", "low",
  "US-FOSSIL-LEASING-ROYALTY;US-FED-ENERGY-PERMITTING", "", "",
  "BLM energy and minerals: leasing, permitting and inspection on federal land. Shares are indicative (oil and gas dominate)."],
 ["014-1917", "^RENEWABLE ENERGY$", "Wind|Deployment", "permitting_reform", "", "in", "high", "US-FED-ENERGY-PERMITTING", "", "",
  "BOEM offshore renewable energy leasing and permitting (offshore wind)."],
 ["014-1917", "^CONVENTIONAL ENERGY$", "Oil|Extraction:0.6;Gas|Extraction:0.4", "permitting_reform", "", "in", "high",
  "US-FOSSIL-LEASING-ROYALTY", "", "", "BOEM offshore oil and gas leasing."],
 ["014-1917", "^MARINE MINERALS$", "Critical minerals (other)|Extraction", "permitting_reform", "", "adjacent", "medium", "", "", "",
  "BOEM marine minerals programme."],
 ["014-1917", ".*", "Wind|Deployment:0.4;Oil|Extraction:0.35;Gas|Extraction:0.25", "program_administration", "", "in", "low", "", "", "",
  "BOEM environmental studies, direction and IRA funds, split like its leasing programmes."],
 ["014-0804", "^ENERGY AND MINERAL RESOURCES", "Critical minerals (other)|Extraction:0.6;Oil|Extraction:0.15;Gas|Extraction:0.15;"
  "Geothermal|Extraction:0.1", "public_data_information", "Research", "in", "low", "", "", "",
  "USGS energy and mineral resources: Earth MRI critical-mineral mapping (IIJA) and oil, gas and geothermal assessments."],
 ["014-2100", "INFLATION REDUCTION", "Solar|Deployment:0.2;Electric Grid|Deployment:0.2;Out of scope|All:0.6", "capital_grant",
  "Market Expansion", "in", "low", "", "", "",
  "BIA IRA funds: tribal electrification (IRA 80003, about USD 150m) beside climate resilience and housing."],
 ["014-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "",
  "Parks, wildlife, water (Reclamation, incl. IRA drought funds), Indian programmes, offshore safety (BSEE) and revenue sharing."],
 # ---- Commerce ----
 ["013-0520", ".*", "Semiconductors|All", "capital_grant", "Market Expansion", "adjacent", "high", "", "rd_contract=rd_grant_mission", "",
  "CHIPS for America Fund: manufacturing incentives (USD 39bn), R&D and workforce."],
 ["013-0500", "CHIPS|CREATING HELPFUL INCENTIVES", "Semiconductors|All", "rd_grant_mission", "Applied Innovation", "adjacent", "high",
  "", "", "", "NIST CHIPS research (metrology)."],
 ["013-0525", "CHIPS|CREATING HELPFUL INCENTIVES", "Semiconductors|All", "rd_grant_mission", "Applied Innovation", "adjacent", "high",
  "", "", "", "CHIPS R&D through NIST industrial technology services (NSTC, advanced packaging, Manufacturing USA institute)."],
 ["013-2050", "COAL COMMUNITIES", "Coal|Recovery", "workforce_skills", "", "in", "medium", "", "", "",
  "EDA Assistance to Coal Communities; NIPO records the comparable ARC POWER initiative under Coal."],
 ["013-2050", "NUCLEAR CLOSURE", "Nuclear|Recovery", "workforce_skills", "", "in", "medium", "", "", "",
  "EDA Assistance to Nuclear Closure Communities."],
 ["013-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "",
  "NOAA, Census, broadband, export administration and general EDA programmes (Tech Hubs span many sectors)."],
 # ---- Treasury ----
 ["020-0964", ".*", "Electric Vehicles|Deployment", "investment_tax_credit", "Market Expansion", "in", "high",
  "", "", "", "30D clean vehicle credit paid to dealers at the point of sale (transfer election). " + TE_NOTE],
 ["020-0965", ".*", "Electric Vehicles|Deployment", "investment_tax_credit", "Market Expansion", "in", "high",
  "", "", "", "25E previously owned clean vehicle credit paid at the point of sale. " + TE_NOTE],
 ["020-0963", "ADVANCED MANUFACTURING PRODUCTION", C45X, "production_incentive", "Market Expansion", "in", "medium",
  "US-45X-BATT;US-45X-SOLAR;US-45X-WIND", "", "", "45X elective payments; shares as in the tax-expenditure map. " + TE_NOTE],
 ["020-0963", "^ENERGY PROPERTY CREDIT", C48, "investment_tax_credit", "Market Expansion", "in", "medium", "", "", "",
  "48 elective payments (tax-exempt and public entities). " + TE_NOTE],
 ["020-0963", "CLEAN ELECTRICITY INVESTMENT", C48, "investment_tax_credit", "Market Expansion", "in", "medium",
  "US-48E45Y-SOLAR", "", "", "48E elective payments. " + TE_NOTE],
 ["020-0963", "CARBON OXIDE", "CCUS and carbon removal|All", "production_incentive", "Market Expansion", "adjacent", "high",
  "US-45Q", "", "", "45Q elective payments. " + TE_NOTE],
 ["020-0963", "COMMERCIAL CLEAN VEHICLE", "Electric Vehicles|Deployment", "investment_tax_credit", "Market Expansion", "in", "high",
  "", "", "", "45W elective payments. " + TE_NOTE],
 ["020-0963", "REFUELING PROPERTY", "Electric Vehicles|Deployment:0.9;Green Hydrogen|Deployment:0.1", "investment_tax_credit",
  "Market Expansion", "in", "high", "", "", "", "30C elective payments. " + TE_NOTE],
 ["020-0963", ".*", "Unclassified|All", "investment_tax_credit", "Market Expansion", "in", "low", "", "", "",
  "Other elective-payment credits (45, 45Y, 45U, 45V, 48C...) as they appear. " + TE_NOTE],
 ["020-0962", ".*", "Semiconductors|All", "investment_tax_credit", "Market Expansion", "adjacent", "high", "", "", "",
  "48D advanced manufacturing investment credit (CHIPS), elective payments. " + TE_NOTE],
 ["020-0947", ".*", "Solar|Deployment:0.5;Wind|Deployment:0.3;Buildings efficiency|Deployment:0.2", "concessional_loan", "Market Expansion",
  "in", "medium", "", "", "", "Direct-pay subsidy on New Clean Renewable Energy Bonds (pre-2018 issues)."],
 ["020-0948", ".*", "Buildings efficiency|Deployment:0.5;Solar|Deployment:0.3;Wind|Deployment:0.2", "concessional_loan", "Market Expansion",
  "in", "medium", "", "", "", "Direct-pay subsidy on Qualified Energy Conservation Bonds (pre-2018 issues)."],
 ["020-0140", ".*", "Wind|Deployment:0.6;Solar|Deployment:0.3;Geothermal|Deployment:0.05;Bioenergy and fuels|All:0.05", "capital_grant",
  "Market Expansion", "in", "medium", "", "", "", "ARRA 1603 grants in lieu of tax credits (tail payments)."],
 ["020-0958", ".*", X, "program_administration", "", "adjacent", "medium", "", "", "", "IRS IRA energy-security funds (administering the energy credits)."],
 ["020-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "",
  "Debt interest, refunds, refundable personal credits, COVID relief, IRS operations, international contributions (incl. the Clean Technology Fund)."],
 # ---- GSA ----
 ["047-4542", "INFLATION REDUCTION", "Industrial decarbonisation|All:0.64;Buildings efficiency|Deployment:0.36", "government_procurement",
  "Early Adopters", "adjacent", "medium", "", "", "",
  "IRA 60503 low-embodied-carbon construction materials (USD 2.15bn) and 60504/60505 emerging technologies and high-performance "
  "green buildings (USD 1.225bn), shares of USD 3.375bn."],
 ["047-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "", "Federal buildings (incl. IIJA land ports of entry) and other GSA funds."],
 # ---- HUD ----
 ["086-0482", ".*", "Buildings efficiency|Deployment", "capital_grant", "Market Expansion", "adjacent", "high", "", "", "",
  "Green and Resilient Retrofit Program (IRA 30002): grants and loan subsidy for assisted multifamily housing."],
 ["086-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "", "Housing assistance, community development and FHA."],
 # ---- DoD (DPA Fund only) ----
 ["097-0360", ".*", "Batteries|Extraction:0.01;Batteries|Refining:0.01;Electric Grid|Refining:0.005;Electric Vehicles|Components:0.005;"
  "Out of scope|All:0.97", "capital_grant", "Early Adopters", "in", "low", "US-DPA-T3-MATERIALS", "", "",
  "DPA Title III Fund: mostly defence production (engines, munitions, COVID-19 supplies). Battery minerals (graphite, manganese, "
  "cobalt, lithium, cathode), high-purity aluminium and NdFeB magnets were about 3% of the 97 largest awards 2018-26."],
 ["097-*", ".*", "Out of scope|All", "out_of_scope", "", "out", "high", "", "", "", "Other defence accounts."],
]
