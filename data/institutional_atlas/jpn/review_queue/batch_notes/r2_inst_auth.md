# r2_inst_auth: notes

## What was done

- 7 institutions, 23 authorities, 60 institution-authority rows, 50 authority-committee rows, 12 committee-institution rows.
- All statutes were read in the current text through the e-Gov Laws API v2 on 2026-12-22 (`law_data` and `law_revisions` for each law id). House Rules arts. 92 (HoR) and 74 (HoC) and the bill page for 211th Diet Cabinet bill No. 26 were fetched the same day. `as_of` stays 2026-12-21.
- English names of Acts, bureaus and divisions are Atlas renderings; no official translation was compared.
- `permitted_instruments` cannot be empty in the schema, so organisational Acts carry the closest vocabulary value and an interpretation flag saying the Act itself creates no program or funding.
- The Customs, Foreign Exchange and Other Transactions Council was created because its tariff and FEFTA roles are stated in law (MOF Establishment Act art. 8; FEFTA arts. 27-30; Council Order arts. 1, 6).

## Not fetched or not read

- meti.go.jp and enecho.meti.go.jp (403 to scripts, not retried). Bureau facts rest on the METI Organization Order.
- Enforcement Orders and Organization Orders other than METI's and the Customs Council Order: number and date confirmed on e-Gov, text not read.
- FILP plan lines for JICN: the three amounts come from the JICN company profile of November 2026, p. 2.
- Budgets and staff ceilings of the new institutions.

## Open questions

- P1: Who holds formal Diet jurisdiction over the Atomic Energy Basic Act, the Basic Act on Science, Technology and Innovation, and the Subsidies Act? None names a competent minister. Those six rows are `inferred` (as are the two audit and oversight rows for the Policy Evaluation Act) and belong in the review queue.
- P1: Should MIC itself (総務省) be an institution? It plans the local tax system, drafts the policy evaluation basic policy and oversees local autonomy; only its Administrative Evaluation Bureau exists.
- P2: MAFF has no committee row because the Agriculture, Forestry and Fisheries committees (HoR Rules art. 92 item 8; HoC Rules art. 74 item 8) are not in committees.yml. Add them?
- P2: Should the National Security Council be an institution separate from its secretariat (jp_nss)?
- P2: Should the Atomic Energy Commission Establishment Act (No. 188 of 1955) and the MAFF Establishment Act (No. 98 of 1999) become authorities?
- P2: NuRO is an authorised corporation (認可法人); the vocabulary has no such value and `government_corporation` was used.
- P3 (resolved): e-Gov revision metadata gives Act No. 100 of 2013 the title of the fire corps Act (No. 110 of 2013). Act No. 100 is the Antimonopoly Act amendment; the SME Agency record is corrected.
- P3 (resolved): 2001-01-06 for MAFF and the Customs Council is sourced to supplementary provisions (Council Order; MAFF Establishment Act para. 1).

## Corrections for existing records

- crosswalks/institution_authority.csv, `jp_meti_tesb, jp_fefta_1949, administrator` (source jp_fefta_text, ai_extracted, "none in text read"): replace with this batch's row, which cites METI Organization Order arts. 6, 53 and 55. Keeping both would state the relation twice.
- crosswalks/institution_authority.csv, `jp_meti` administrator rows for jp_fefta_1949, jp_resource_effective_use_act and jp_nedo_act_2002: the note "attached to jp_meti because the bureau has no master id" is out of date; bureau rows now exist.
- crosswalks/institution_program_role.csv, `jp_meti_tesb, JPN-FEFTA-EXPORT-CONTROLS`: role_detail says "Trade Control Department of the Trade Policy Bureau". It is the Trade Control Department of the Trade and Economic Security Bureau (METI Organization Order arts. 2(2), 6(2)); licensing is art. 55.
- authorities.yml, jp_fefta_1949: implementing_institution_ids lists jp_meti_tpb; the Organization Order gives FEFTA functions to jp_meti_tesb (art. 6). Add jp_customs_council as a consulted body.
- authorities.yml, jp_reprocessing_act_2016: add jp_nuro to implementing_institution_ids. jp_global_warming_act: add jp_jicn and jp_maff.
- crosswalks rows that map the Atomic Energy Commission to jp_cao (jp_gx_power_supply_act_2023, jp_final_disposal_act_2000, jp_jaea_act; relation consulted_party): the actor can now be jp_aec.
- crosswalks/program_authority.csv: limitations saying "Authority id not in the master list" for jp_subsidies_act_1955, jp_local_tax_act and jp_atomic_energy_basic_act are out of date. That the Subsidies Act governs JPN-CEV-SUBSIDY and JPN-EV-CHARGING is still an assumption: the Act covers State subsidies generally, but the programs' grant rules were not read.
- programs.yml, JPN-ECO-CAR-TAX: the annual-tax special rates it lists as not examined are in Local Tax Act Supplementary Provisions arts. 12-3 and 30; reduced rates cover electric vehicles first registered from 2025-04-01 to 2028-03-31.
- institutions.yml: limitations saying an authority id is missing (jp_aist, jp_jftc, jp_boa, jp_jst, jp_nra) and that JICN has no id (jp_moe) are out of date.

## mandate_authority_ids to add

| institution_id | authority_id |
|---|---|
| jp_sub_prefectures | jp_local_tax_act |
| jp_sub_municipalities | jp_local_tax_act |
| jp_nra | jp_atomic_energy_basic_act |
| jp_cao | jp_atomic_energy_basic_act |
| jp_mod | jp_defense_production_base_act_2023 |
| jp_atla | jp_defense_production_base_act_2023 |
| jp_nra | jp_nra_act_2012 |
| jp_aist | jp_aist_act_1999 |
| jp_jst | jp_jst_act_2002 |
| jp_mext | jp_jst_act_2002 |
| jp_jftc | jp_antimonopoly_act_1947 |
| jp_boa | jp_board_of_audit_act_1947 |
| jp_mic_aeb | jp_policy_evaluation_act_2001 |
| jp_sub_prefectures | jp_local_autonomy_act_1947 |
| jp_sub_municipalities | jp_local_autonomy_act_1947 |
| jp_csti | jp_sti_basic_act_1995 |
| jp_cao | jp_sti_basic_act_1995 |
| jp_cabinet | jp_cabinet_act_1947 |
| jp_cas | jp_cabinet_act_1947 |
| jp_nss | jp_cabinet_act_1947 |
| jp_cao | jp_cao_establishment_act_1999 |
| jp_cefp | jp_cao_establishment_act_1999 |
| jp_csti | jp_cao_establishment_act_1999 |
| jp_nss | jp_nsc_act_1986 |
| jp_meti | jp_meti_establishment_act_1999 |
| jp_meti_anre | jp_meti_establishment_act_1999 |
| jp_meti_sme | jp_meti_establishment_act_1999 |
| jp_mof | jp_mof_establishment_act_1999 |
| jp_meti_sme | jp_sme_agency_act_1948 |
| jp_moe | jp_moe_establishment_act_1999 |
| jp_mlit | jp_mlit_establishment_act_1999 |
| jp_mext | jp_mext_establishment_act_1999 |
| jp_mofa | jp_mofa_establishment_act_1999 |
| jp_mod | jp_mod_establishment_act_1954 |
| jp_atla | jp_mod_establishment_act_1954 |

## Verification

Adversarial check on 2026-12-22. All 33 laws and orders behind the batch were re-fetched from the e-Gov Laws API (`law_data`, `law_revisions`), plus the METI Organization Order as of 2024-06-30 and 2024-07-01, the House Rules, the page for 211th Diet Cabinet bill No. 26, and the NuRO, JICN (page and November 2026 PDF) and AEC pages.

Confirmed for all 23 authorities: Act number, promulgation date, current revision date and latest amending Act number and date (one amending Act title was wrong, below). The 16 implementing-order numbers match e-Gov. Cited articles were read against the Japanese text, including METI Organization Order arts. 2, 6, 7, 45, 52, 53, 55, 56 and 64-2, FEFTA arts. 27-30, and the three JICN amounts.

Corrected:
- jp_sme_agency_act_1948: Act No. 100 of 2013 is the Antimonopoly Act amendment, not the fire corps Act (No. 110 of 2013). The e-Gov metadata title is wrong; the Antimonopoly Act's supplementary provisions give the right one.
- jp_defense_production_base_act_2023: removed concessional_loan / direct_loan (art. 26 is only a duty of consideration on Japan Finance Corporation); added the art. 18 fund and State subsidy.
- jp_cao / jp_sti_basic_act_1995: now rests on Cabinet Office Establishment Act art. 4(3)(vii), which names the Basic Plan and the Basic Act; raised to source_checked.
- jp_local_autonomy_act_1947 committee rows: now cite MIC Establishment Act art. 4(1)(xvi), (xxv), (xl); raised to source_checked.
- jp_policy_evaluation_act_2001 with jp_hr_audit_oversight and jp_hc_oversight: formal_rule changed to inferred (the rules name evaluation results or administrative evaluation, not the Act).
- jp_jfc / jp_defense_production_base_act_2023: lowered to ai_extracted.
- jp_local_tax_act: expiry now separates the art. 12-3(3) commercial vehicles (registration to 2026-03-31).
- jp_nuro: "authorised corporation" marked as the Atlas description; establishment approval (art. 24) and appointments (art. 39) cited.
- jp_maff, jp_customs_council: valid_from sourced.

Deleted (institution_authority.csv):
- jp_moe / jp_nra_act_2012 / oversight_body: art. 2 only places the Authority under the ministry and art. 5 makes it independent. The link stays in parent_id. jp_moe was also removed from that Act's implementing institutions.
- jp_aec / jp_cao_establishment_act_1999 / consulted_party: art. 37(3) only lists the Commission and gives it no consultation role.

Merge action confirmed: replace the merged row jp_meti_tesb / jp_fefta_1949 / administrator (ai_extracted, "none in text read") with this batch's row. The merged jp_meti administrator rows for FEFTA, the Resource Effective Use Act and the NEDO Act describe the same bureau functions; keep them at ministry level or drop them, but do not count both.

Not checked: the content of amending Acts, implementing orders beyond number and title, and the FILP plan lines for JICN. The repository's R validation was not run.
