"""Ex-Im award rules (field, regex, cells, archetype, scope, confidence, ips, note)."""
ROWS = [
 ["recipient", r"PROJECT VAULT", "Batteries|Refining:0.3;Electric Vehicles|Refining:0.3;Wind|Refining:0.1;Batteries|Extraction:0.15;Electric Vehicles|Extraction:0.15",
  "strategic_stockpile", "in", "medium", "US-EXIM-VAULT", "Project Vault critical-minerals stockpile facility (2026); mineral mix assumed."],
 ["recipient", r"PERPETUA", "Critical minerals (other)|Extraction", "concessional_loan", "adjacent", "high", "", "Stibnite antimony-gold mine, Idaho (domestic)."],
 ["recipient", r"ANADARKO MOZAMBIQUE|REKO DIQ|BAPCO|PETROLEOS MEXICANOS|MINIST|SONANGOL", "Out of scope|All", "export_finance_promotion", "out", "high", "",
  "Export credit for projects abroad (finance for assets abroad is excluded, as in the policy-strength records)."],
 ["cfda", r"^31\.", "Out of scope|All", "export_finance_promotion", "out", "medium", "", "Ex-Im export credit for aircraft, working capital and other exports; energy exporters to be picked out by recipient if needed."],
]
