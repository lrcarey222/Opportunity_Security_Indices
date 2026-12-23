# Japan Atlas staging batch: r2_roles_programs

As of 2026-12-21; sources read 2026-12-21 and 2026-12-22. Descriptive only.

## What this batch adds

* Oversight and evaluator rows in institution_program_role.csv, each resting on a report, review sheet or article that covers the specific program or fund.
* Program JPN-JBIC-STRATEGIC-INVESTMENT-FACILITY with authority, instrument, account, appropriation, sector and role rows.
* Institution jp_mic, its 5G Promotion Act role and its two Diet committees.
* Nine arrangements with their institution rows.
* Offshore wind vision: source-checked coordinator rows for jp_meti and jp_mlit.

## FILP rows to move to the facility

These three rows sit under JPN-JBIC-NEXI-ENERGY-EXPORTS (legislation jp-fy2025-sa-supp1-2025). The FILP supplement names the facility as their purpose. They are repeated here under the new program id, so the originals must be deleted on merge or they will be counted twice.

| program_id | fiscal_year | account_id | amount_jpy |
|---|---|---|---|
| JPN-JBIC-NEXI-ENERGY-EXPORTS | 2025 | JP-FILP-LOAN-JBIC | 1940000000000 |
| JPN-JBIC-NEXI-ENERGY-EXPORTS | 2025 | JP-FILP-GUARANTEE-JBIC | 1875000000000 |
| JPN-JBIC-NEXI-ENERGY-EXPORTS | 2025 | JP-FILP-INVESTMENT-JBIC | 270000000000 |

These FY2026 initial rows cover JBIC as a whole, including the facility. The facility share is not stated, so they stay where they are.

| program_id | fiscal_year | account_id | amount_jpy |
|---|---|---|---|
| JPN-JBIC-NEXI-ENERGY-EXPORTS | 2026 | JP-FILP-LOAN-JBIC | 4252700000000 |
| JPN-JBIC-NEXI-ENERGY-EXPORTS | 2026 | JP-FILP-GUARANTEE-JBIC | 4165000000000 |
| JPN-JBIC-NEXI-ENERGY-EXPORTS | 2026 | JP-FILP-INVESTMENT-JBIC | 165000000000 |

## Offshore wind industry vision

The vision is a non-statutory document. Both editions (15 December 2020 and 8 August 2025) were issued by the Public-Private Council on Enhancement of Industrial Competitiveness for Offshore Wind Power Generation. The MLIT page says METI and MLIT set up the council. The second edition cites the 7th Strategic Energy Plan, the GX2040 Vision and the Offshore Renewable Energy Act as context; neither edition states a legal basis for the vision itself. The council has no institution id, so the two ministries are recorded as coordinators.

## Oversight roles not recorded, and why

* Board of Audit and JPN-JFC-SME-FINANCE: the December 2024 report covers COVID special loans, not the environment and energy loan windows.
* Board of Audit and JPN-RAPIDUS: the text of the funds report was searched for Rapidus without a hit. The post-5G fund is linked to JPN-SEMICONDUCTOR-FUNDS only.
* Board of Audit annual report items on small subsidies (fuel tanks, hydrogen stations, Fukushima renewables, regional solar): opened, but none is an Atlas program.
* CSTI: the K Program page names the Economic Security Promotion Council and the Integrated Innovation Strategy Promotion Council, not CSTI. Neither has an institution id.
* MOD and ATLA: no mention of the Defense Minister or Ministry in the current texts of the 20 Acts searched, which include ESPA, FEFTA, the 5G Act and the NEDO Act. The K Program page does not name them either.
* SME Agency: its finance pages returned 403.
* National Diet Library: publishes research on Rapidus and national funds, but no law or program document gives it a role.
* Administrative Reform Promotion Council: sets cross-cutting fund rules; no institution id and no program-specific document read.
* JFTC also has an opinion role on ESPA plans for natural gas and uranium (art. 29 is general to supply-assurance plans); it is recorded once, as consulted_party in institution_authority.csv.

## Sources that could not be read

* mofa.go.jp, METI press pages, iea.org, chusho.meti.go.jp: 403.
* EUR-Lex text of the Japan-EU EPA: empty response.
* The METI fund sheets linked from gyoukaku.go.jp (meti.go.jp, 403 per the evidence batch).

## Open questions

* P1: Move the three FY2025 FILP rows, the Gas and Oil Deployment sector rows and the NEXI bond funding line from JPN-JBIC-NEXI-ENERGY-EXPORTS to the facility?
* P1: What share of the FY2026 JBIC FILP lines is for the facility?
* P1: Has the METI Minister designated the Japan-US arrangement under NEXI Act art. 16-2, and have any government bonds been delivered to NEXI?
* P2: Mint an authority for the JBIC Act Enforcement Order (Cabinet Order No. 221 of 2011)? It sets the sectors JBIC may finance in developed regions.
* P2: Ministerial reports to the Diet are recorded as oversight_body for want of a closer value. Is that acceptable?
* P2: Read the Japan-EU EPA text, and the MOFA releases on Pax Silica and the IEA declaration.
* P2: Which ministry represents Japan in the CEM and IPHE? METI is inferred.
* P3: Confirm the entry-into-force days for the CPTPP, RCEP and the Japan-UK CEPA.
* P3: The two vision texts, the vision summary and the funds report text are listed in sources.csv for these notes only; no row cites them.

## Corrections for existing records

* JPN-JBIC-NEXI-ENERGY-EXPORTS: delete the three FY2025 FILP rows above after the merge. The Gas and Oil Deployment sector rows and award item (3) concern the facility. The NEXI bond line cites p. 7; the text was found on PDF pp. 3 and 9.
* USJ-SII: the FY2025 supplementary budget was enacted on 2025-12-16, so budget enactment is now checked. Later loan increases are listed in the facility record. The Cabinet Secretariat overview opens at the URL in sources.csv.
* JPN-OFFSHORE-WIND-INDUSTRY-VISION: replace the two ai_extracted coordinator rows with the rows here. Both editions have now been read. The 2020 edition gives government targets of 10 GW by 2030 and 30-45 GW by 2040; the 60% domestic procurement target is set by industry. For the second edition the full text gives 65% by 2040 and the summary gives 65% or more: flag the conflict.
* jp_mic_aeb: set parent_id to jp_mic.
* jp_meti_tesb and jp_nuro are used as actors in the merged role rows but are missing from the merged institution list; r2_inst_auth adds both.
* The evidence batch notes link the funds report to JPN-RAPIDUS and JPN-NEDO-RDD-GENERAL; no row was written for either.

## Verification

Adversarial pass, 2026-12-22. All 65 sources then listed in sources.csv were fetched again (HTTP 200) and the material claims compared with the text.

Confirmed: all 11 JBIC loan and amendment figures and dates; NEXI releases; FY2025 FILP supplement (1,940bn, 1,875bn, 270bn yen); Cabinet Order No. 339 of 2025 (promulgated 1 October, in force 2 October; old and new texts compared); NEXI Act arts 16-2, 20-2, 38-2 and the 3tn yen bond ceiling; 1.78tn yen FY2026 bond limit; JBIC Act art. 43-2; bill 221-15 dates and committees; ten Board of Audit fund numbers and balances; Board of Audit public-private fund list; ESPA arts 29, 34, 43; Industrial Competitiveness Enhancement Act art. 123; 5G Act art. 34; MIC staffing and mandate; House Rules items; both offshore wind visions; treaty articles for CPTPP, RCEP and the UK CEPA.

Changed:

* Removed three jp_jftc evaluator rows (JPN-ECONSEC-BATTERY, JPN-ECONSEC-MINERALS, JPN-BATTERY-COLLECTION). An optional opinion is not an evaluation. Replaced by two consulted_party rows in institution_authority.csv (ESPA art. 29; Resources Effective Use Act art. 56).
* Added an omitted enacted line: 100bn yen equity to NEXI, FY2025 supplementary budget (account JP-GA-METI-NEXI-EQUITY, new appropriations_accounts.yml).
* The 7.15tn and 14.35tn yen business scale is for the Japan-US initiative, not for the facility.
* The NEXI bond and equity articles are in the supplementary provisions of the Trade and Investment Insurance Act itself (arts 2-6), not of the amending Act No. 29 of 2026; citations corrected in four places.
* The 1.78tn yen is a delivery limit, not a planned delivery.
* METI role on NEXI now includes approval of each underwriting decision (art. 16-4).
* Next-generation reactor review sheet: date corrected from 2025-04-02 (record creation) to 2026-01-05 (publication).
* MIC FY2026 budget row read on the rendered page: source_checked.
* UK CEPA: notification is art. 12.5, not 12.6; the subsidy ban test is "have or could have a significant negative effect".
* CPTPP: UK entry into force given by month only, as in the source; unsourced sentence on suspended procurement provisions moved to limitations.
* RCEP: unsourced sentence on the absence of a subsidies chapter removed.
* Pax Silica: Japan's signature of the San Francisco Declaration (15 November 2026) confirmed on the State Department site; bilateral_mechanism_id USIN-M7 (the US-India row) removed.
* POWERR window: procurement for Japan may come from other regions.

Action for the merge: this batch was already merged at 12:51 on 2026-12-22, before these edits. The merged files need to be rebuilt from this folder, including deletion of the three jp_jftc evaluator rows. The three FY2025 FILP rows are already gone from JPN-JBIC-NEXI-ENERGY-EXPORTS in the merged file; its Gas and Oil Deployment rows and the 1.78tn yen funding entry still overlap with the facility.

Still open: Japan's participation in the IEA Critical Minerals Security Programme (CCRM-M5) is not confirmed by an official text naming Japan; lead ministries for Pax Silica, CEM and IPHE are inferred; the Pax Silica date of 12 December 2025 rests on a search summary.
