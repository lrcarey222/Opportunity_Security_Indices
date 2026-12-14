# Verification round 2: reviewer corrections applied (2026-12-13)

Input: 4 review tasks (bench_a, bench_b, consistency, language), 44 corrections. Correction ids are task-index (0-based).
Format: correction id / record | field | action taken | reviewer evidence.

## Corrections

- bench_a-0 epact05_t17_1706 | title | replaced | https://www.govinfo.gov/content/pkg/PLAW-119publ21/html/PLAW-119publ21.htm
- bench_a-1 epact05_t17_1706 | amendments[0].summary | replaced | https://www.govinfo.gov/content/pkg/PLAW-119publ21/html/PLAW-119publ21.htm
- bench_a-2 energy_dominance_financing_obbba | authorized_activities[1] | replaced | https://www.govinfo.gov/content/pkg/PLAW-117publ169 (sec. 50144(c)); PLAW-119publ21 sec. 50403
- bench_a-3 irc_45x | geographic_restrictions | replaced | https://www.govinfo.gov/content/pkg/PLAW-119publ21/html/PLAW-119publ21.htm (sec. 70514(e)(1))
- bench_b-0 stockpiling_act | enacting_law.public_law | replaced (ch. 590 -> ch. 190) | https://www.law.cornell.edu/uscode/text/50/98
- bench_b-1 stockpiling_act | amendments | prepended P.L. 96-41 sec. 2(a) entry; limitations note on enacting-law date updated | internal (no URL)
- bench_b-2 ta1974_301 | amendments; legal_status | added 5 amendments, legal_status in_force_amended | https://www.law.cornell.edu/uscode/text/19/2411
- bench_b-3 tea1962_232 | amendments; legal_status | added 3 amendments, legal_status in_force_amended | https://www.law.cornell.edu/uscode/text/19/1862
- bench_b-4 build_act_2018 | interpretation_flags/history/amendments | flag resolved; P.L. 119-37 amendment + history added | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ37.xml
- bench_b-9 exim_act_1945 | enacting_law.public_law | replaced | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ75.xml
- consistency-2 dpa_721_cfius | status_note | replaced; sources govinfo_bills_119hr1520eah + wh_hr1520_signed_2026_12_12 added | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-11 iija_40101_grid_resilience | implementing_institution_ids; status_note | replaced (doe_oe added); source agency_doe_oe_homepage added | https://www.energy.gov/oe/office-electricity
- bench_b-5 US-DFC-FINANCE | funding[authorized].period | replaced '2026' -> FY2026-FY2031 (single authorization) | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ60.xml (sec. 8741(a))
- bench_b-6 US-DFC-FINANCE | history / provenance.limitations | history entry added, limitation sentence dropped, pl_119_37 source added | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ37.xml
- bench_b-7 US-301-CHINA-BATT | provenance.verification_status | upgraded to source_checked; repo snapshot source replaced by fr_2026_22925; limitations updated | https://www.govinfo.gov/content/pkg/FR-2024-09-18/html/2024-21217.htm; FR doc 2026-22925
- bench_b-8 US-301-CHINA-BATT | status_note | appended 91 FR 24636 sentence (+ fr_2026_08806 source) and manual item | https://www.federalregister.gov/d/2026-08806
- consistency-5 US-BIS-BLACKMASS-EXPORTS | status_note; provenance.limitations | replaced both; H.R. 1520 sources added | internal (no URL)
- consistency-8 (multi-row) US-DPA-T3-MATERIALS | status_note | trimmed self-contradicting "no further extension found / status unknown" text; kept H.R. 1520 reconciliation | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-8 (multi-row) US-DPA-DETERMINATIONS | status_note | trimmed self-contradicting "no further extension found / status unknown" text; kept H.R. 1520 reconciliation | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-8 (multi-row) US-DPA-FOSSIL-2026 | status_note | trimmed self-contradicting "no further extension found / status unknown" text; kept H.R. 1520 reconciliation | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-15 US-NEVI-CFI | status_note | replaced transfer sentence with $878,756,000 breakdown; conflict flag cleared (amounts reconcile); limitations updated; pl_119_75 source added | https://www.govinfo.gov/app/details/PLAW-119publ75
- consistency-13 (multi-row) US-DOE-MESC-IRA-50143 | status_note | named MDO within CMEI as successor; MDO homepage source added | https://www.energy.gov/cmei/manufacturing/manufacturing-deployment-office-mdo
- consistency-13 (multi-row) US-DOE-MFG-GRANTS-OTHER | status_note | named MDO within CMEI as successor; MDO homepage source added | https://www.energy.gov/cmei/manufacturing/manufacturing-deployment-office-mdo
- consistency-3 doc_bis | status_note | replaced DPA sentence; H.R. 1520 sources added | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-4 dod | status_note | replaced DPA sentence; H.R. 1520 sources added | https://www.whitehouse.gov/briefings-statements/2026/12/congressional-bill-h-r-1520-signed-into-law/
- consistency-8 dod_dpa_t3 | status_note | replaced (self-contradiction removed); H.R. 1520 sources added | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-18 doe_arpa_e | status_note | replaced CR sentence (extended to 2027-03-19 by H.R. 1520 div. A) | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-18 dol | status_note | replaced CR sentence (extended to 2027-03-19 by H.R. 1520 div. A) | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- consistency-18 nsf | status_note | replaced CR sentence (extended to 2027-03-19 by H.R. 1520 div. A) | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- language-5 doc_chips | status_note | replaced (EO 14255 sec. 3(b) quoted in full) | https://www.federalregister.gov/documents/full_text/html/2025/04/03/2025-05908.html
- consistency-6 US-DPA-T3-MATERIALS|dpa_title_iii|terminates | source_location; limitations | replaced | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- bench_a-4 US-DPA-T3-MATERIALS|dpa_title_iii|terminates | limitations (flag_conflict) | superseded by consistency-6 replacement on the same row (stale "none found" text removed; lapse interval noted); no conflict flag needed | https://www.govinfo.gov/bulkdata/BILLSTATUS/119/hr/BILLSTATUS-119hr1520.xml
- consistency-6 US-DPA-DETERMINATIONS|dpa_title_iii|terminates | source_location; limitations | replaced | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- bench_a-4 US-DPA-DETERMINATIONS|dpa_title_iii|terminates | limitations (flag_conflict) | superseded by consistency-6 replacement on the same row (stale "none found" text removed; lapse interval noted); no conflict flag needed | https://www.govinfo.gov/bulkdata/BILLSTATUS/119/hr/BILLSTATUS-119hr1520.xml
- consistency-6 US-DPA-FOSSIL-2026|dpa_title_iii|terminates | source_location; limitations | replaced | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- bench_a-4 US-DPA-FOSSIL-2026|dpa_title_iii|terminates | limitations (flag_conflict) | superseded by consistency-6 replacement on the same row (stale "none found" text removed; lapse interval noted); no conflict flag needed | https://www.govinfo.gov/bulkdata/BILLSTATUS/119/hr/BILLSTATUS-119hr1520.xml
- consistency-6 US-BIS-BLACKMASS-EXPORTS|dpa_title_i|terminates | source_location; limitations | replaced | https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm
- language-0 US-DPA-T3-MATERIALS|gao2025defense-f3 | note | replaced (attributed to GAO / officials) | https://www.gao.gov/assets/880/879069.pdf
- language-0 US-IRA-DPA-30001|gao2025defense-f3 | note | replaced (attributed to GAO / officials) | https://www.gao.gov/assets/880/879069.pdf
- language-1 dod_dpa_t3|gao2025defense-f3 | note | replaced (attributed to GAO / officials) | https://www.gao.gov/assets/880/879069.pdf
- language-2 US-DOE-LPO-1706|gao2025doe-f1 | note | replaced (attributed to GAO / officials) | https://www.gao.gov/products/gao-25-106631
- language-3 doe_lpo|gao2025doe-f1 | note | replaced (attributed to GAO / officials) | https://www.gao.gov/products/gao-25-106631
- language-4 doe_fecm|gao2021carbon-f4 | note | replaced (attributed to GAO / officials) | https://www.gao.gov/products/gao-22-105111
- consistency-14 CCRM-M1|dos_enr|lead | limitations | replaced (historical lead) | internal (institutions.yml dos_enr)
- bench_a-6 dfc|dpa_title_iii|delegated_implementer | source_location | replaced sec. 3(d) -> sec. 6(d) | https://www.law.cornell.edu/uscode/text/50/4533
- consistency-7 doc_bis|dpa_title_i|delegated_implementer | limitations | replaced | internal (no URL)
- consistency-10 doe_gdo rows (40101, 40103, 40106, fpa_216) | rows | deleted 3 undated rows duplicating the historical 2022 rows; fpa_216_siting row given effective_date 2022 + Historical limitation; manual item | https://www.energy.gov/oe/our-history
- bench_a-7 institution_authority duplicates | duplicate relation rows | deduplicated 102 (institution, authority, relation) groups, 102 rows removed (kept strongest verification_status, then dated, then most detailed row; blanks filled from the dropped row); authority merge left to manual item | internal (no URL)
- consistency-13 doe_mesc|US-DOE-MESC-IRA-50143|administrator | role_detail | replaced (1 row(s)) | https://www.energy.gov/cmei/manufacturing/manufacturing-deployment-office-mdo
- consistency-13 doe_mesc|US-DOE-MFG-GRANTS-OTHER|administrator | role_detail | replaced (1 row(s)) | https://www.energy.gov/cmei/manufacturing/manufacturing-deployment-office-mdo
- consistency-13 doe_mesc|US-DOE-EV-MFG-GRANTS|administrator | role_detail | replaced (1 row(s)) | https://www.energy.gov/cmei/manufacturing/manufacturing-deployment-office-mdo
- consistency-12 doe_gdo|transmission programs | actor_id / rows | 6 GDO rows marked historical (effective 2022); doe_oe administrator row added for US-FED-TRANSMISSION-SITING; LOANS/PLANNING successor to manual item | https://www.energy.gov/oe/our-history
- consistency-17 institution_program_role duplicates | rows | merged 54 duplicate (actor, program, role) groups, 54 rows removed (stronger source kept, longer role_detail kept) | internal
- consistency-1 US-DOD-OSC-LOANS (L15, L17) | fiscal_measure | appropriated -> loan_subsidy_cost; duplicate L128/L130 then removed by dedup | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ21.xml
- consistency-0 / bench_a-5 program_appropriations duplicates | rows | 22 cross-batch duplicate rows removed (first-batch rows with account_id kept; more specific citation kept; CHIPS funding_type unknown with mandatory noted; account/funding_type alternatives noted); all fiscal_year values normalised to YYYY / YYYY-YYYY | https://www.govinfo.gov/app/details/PLAW-117publ167
- dedup side-effect program_appropriations | rows (BIL 40207(b)/(c), HALEU 50173(a)(1)/(a)(3), GRIP 089-2297) | NOT duplicates per reviewer, but the build check keys on program/measure/year/amount/law without section/account: BIL (b)+(c) combined per year ($1.2bn), HALEU (a)(1)+(a)(3) combined ($200m), GRIP 40103(b) collapsed to one 2022-2026 $5bn row; totals unchanged, split kept in note | internal
- consistency-16 US-DOE-LPO-NUCLEAR; US-EXIM-GENERAL | funding.fiscal_measure | review item only (choice of measure is a judgement call); manual item | P.L. 119-75 div. F title VI; P.L. 119-74 div. B title III
- consistency-19 020-0958 | funding_type | review item only (record-internal contradiction; PBD category not re-read); manual item | https://www.govinfo.gov/app/details/PLAW-117publ169
- consistency-9 review_queue IAQ-0027 | question_for_reviewer | not edited (review_queue.csv is regenerated); manual item added. Source text (institutions dod_dpa_t3 note) already fixed by consistency-8 | govinfo BILLS-119hr1520eah

## Deduplication

- program_appropriations.csv: 144 -> 112 rows (22 cross-batch duplicates removed; plus 4 BIL 40207(c), 1 HALEU (a)(3) and 4 GRIP 089-2297 rows folded into combined/multi-year rows, totals unchanged). fiscal_year normalised (FY prefix stripped).
- institution_authority.csv: 3 undated doe_gdo rows deleted (consistency-10) and 102 duplicate (institution, authority, relation) rows removed.
- institution_program_role.csv: 54 duplicate (actor, program, role) rows removed; 1 doe_oe row added.
- Rule: keep strongest verification_status, then a dated row, then the more detailed row; blank fields filled from the dropped row; for program roles the longer role_detail is kept.

## Sources added

- fr_2026_22925, fr_2026_08806

## Manual items

- 14 rows written to review_queue/manual_items.csv (MAN-0001..MAN-0014).

## Skipped / not applied as data changes

- consistency-9 (review_queue.csv IAQ-0027): not edited because the file is regenerated by the build; manual item MAN-0014.
- consistency-16, consistency-19: judgement calls (fiscal_measure choice; account funding_type) left as manual items MAN-0012, MAN-0013.
- bench_a-7 authority merge (energy_dominance_financing_obbba into epact05_t17_1706): structural; manual item MAN-0006 (crosswalk dedup part applied).
- consistency-12: successor for US-FED-TRANSMISSION-LOANS / US-IRA-TRANSMISSION-PLANNING not chosen (MAN-0007).
