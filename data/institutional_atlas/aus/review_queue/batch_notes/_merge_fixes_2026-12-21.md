Removed empty-string fields (house_subcommittee_id) from 32 accounts: the House has no appropriations committee.
dropped duplicate row ('AUS-CRITICAL-MINERALS-GRANTS', 'budget_estimate', '2026-27', '0', 'au-appropriation-act-no-1-2026-27', 'AU-DISR-1.3')
AUS-ARENA-RDD 2025-26 AU-SPAPP-ARENA-ACT: authorized -> appropriated (special appropriation ceiling)
AUS-ARENA-RDD 2026-27 AU-SPAPP-ARENA-ACT: authorized -> appropriated (special appropriation ceiling)
AUS-ARENA-RDD 2026-27 AU-SPAPP-ARENA-ACT: authorized -> appropriated (special appropriation ceiling)
dropped duplicate row ('AUS-REWIRING-THE-NATION', 'budget_estimate', '2026-27', '52900000', '', 'AU-SA-RTN')
dropped duplicate row ('AUS-REWIRING-THE-NATION', 'budget_estimate', '2025-26', '212232000', '', 'AU-SA-RTN')
AUS-INDUSTRY-GROWTH-PROGRAM 2023-24 to 2026-27 forward_estimate: moved from program_appropriations to programs.yml funding (multi-year amount, not an appropriation line)
AUS-SUPPLY-CHAIN-RESILIENCE 2020-21 to 2023-24 forward_estimate: moved from program_appropriations to programs.yml funding (multi-year amount, not an appropriation line)
AUS-ALUMINIUM-SUPPORT 2021-22 to 2024-25 forward_estimate: moved from program_appropriations to programs.yml funding (multi-year amount, not an appropriation line)
AUS-PRECOMPETITIVE-GEOSCIENCE 2024-25 to 2033-34 score_estimate: moved from program_appropriations to programs.yml funding (multi-year amount, not an appropriation line)
AUS-NAIF-LOANS  AU-SPAPP-NAIF: authorized -> appropriated (special appropriation ceiling)
au-appropriation-fuel-security-response-act-no-1-2025-2026:s10: effect appropriates -> conditions (Advance to the Finance Minister mechanism; ceiling kept as authorized)
au-appropriation-fuel-security-response-act-no-2-2025-2026:s12: effect appropriates -> conditions (Advance to the Finance Minister mechanism; ceiling kept as authorized)
au-fuel-security-act-2021:s58: fiscal_measure authorized -> appropriated (CRF appropriated 'to the extent of' the amount)
au-national-reconstruction-fund-corporation-act-2023:s51: effect appropriates -> establishes (s 51 establishes the special account; crediting is s 52)
au-northern-australia-infrastructure-facility-amendment-miscellaneous-measures-act-2023:sch1-s41: fiscal_measure authorized -> appropriated (CRF appropriated 'to the extent of' the amount)
au-renewable-energy-electricity-amendment-cheaper-home-batteries-program-regulations-2025: public_law set to FRL id F2025L00765
au-renewable-energy-legislation-amendment-2026-measures-no-1-regulations-2026: public_law set to FRL id F2026L00093
Grid Reliability Fund Bill 2020 (lapsed) provision: effect amends -> proposed_amendment
Dropped 1 role row naming aus46_sen_econ_leg (46th Parliament is outside the 47th/48th committee registry); recorded as a manual review item.
('AUS-GAS-RESERVATION', '2026-27', 'score_estimate'): moved to programs.yml funding (costing or crediting commitment, not an appropriation line)
('AUS-FUEL-SECURITY-FACILITY', '2026-27', 'score_estimate'): moved to programs.yml funding (costing or crediting commitment, not an appropriation line)
('AUS-CEFC', '2022-23', 'authorized'): authorized -> appropriated
('AUS-NRFC', '2023-24 to 2029-30', 'authorized'): moved to programs.yml funding (costing or crediting commitment, not an appropriation line)
('AUS-REFINERY-PRODUCTION-PAYMENT', '2021-22', 'authorized'): authorized -> appropriated
au_abf: mandate_authority_ids += ('au_abf_act_2015',)
au_arc: mandate_authority_ids += ('au_arc_act_2001',)
au_pc: mandate_authority_ids += ('au_pc_act_1998',)
au_igt: mandate_authority_ids += ('au_igt_act_2003',)
au_anao: mandate_authority_ids += ('au_auditor_general_act_1997',)
au_pbo: mandate_authority_ids += ('au_parl_service_act_1999_pbo',)
au_jsa: mandate_authority_ids += ('au_jsa_act_2022',)
au_asa: mandate_authority_ids += ('au_asa_ps_order_2023',)
au_austrade: mandate_authority_ids += ('au_austrade_act_1985',)
au_ato: mandate_authority_ids += ('au_taa_1953',)
au_treasury: mandate_authority_ids += ('au_pc_act_1998', 'au_taa_1953', 'au_igt_act_2003', 'au_ffr_act_2009')
au_dcceew: mandate_authority_ids += ('au_nepa_act_2025', 'au_cfi_act_2011')
au_cer: mandate_authority_ids += ('au_cfi_act_2011',)
au_dewr: mandate_authority_ids += ('au_jsa_act_2022', 'au_free_tafe_act_2025')
au_disr: mandate_authority_ids += ('au_opggs_act_2006',)
au_aemo: mandate_authority_ids += ('au_ngl',)
au_aer: mandate_authority_ids += ('au_ngl',)
au_aemc: mandate_authority_ids += ('au_ngl',)
au_oir: mandate_authority_ids += ('au_opggs_act_2006',)
au_oir: renamed to NOPSEMA (also OIR), id kept
au_australian_jobs_act_2013: + au_aipa
au_epbc_act_1999: + au_nepa
au_dgr_act_2026: decision maker, AER, source_checked per r2_legislation
au_adgsm: repeal on 2028-01-01 by No. 121, 2026 noted
au_arpansa: parent au_health
AU-DISR-1.3 note: Strategic Reserve wording aligned
AU-DISR-1.1, AU-SA-OIR notes updated