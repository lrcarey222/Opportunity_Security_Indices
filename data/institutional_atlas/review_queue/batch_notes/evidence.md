# Evidence links batch (KEY = evidence), 2026-12-13

Files: `program_evidence.csv` (209 rows, 32 programs), `institution_evidence.csv` (206 rows, 31 institutions),
`sources.csv` (1 source: `evidence_base`, type repository). No web research; every `evidence_ref` was checked
literally against `data/evidence_base/studies/*.yml` finding ids or `INST-###` ids in
`data/evidence_base/curated/institutional_cases.yml`. All program and institution ids were checked against
`_staging/ids.yml` and `us_pilot/records.yml`.

Verification: 108 rows `source_checked` (the finding is `source_checked` in the Evidence Base), 307 `ai_extracted`
(draft_extraction, abstract_reviewed, or curated case). The link, `evidence_class` and `theme` on every row were
assigned by an AI agent and have not been reviewed. `effective_date` is left blank (not meaningful for a study link).

## Rules applied (for reviewers)

* Scope: 149 Evidence Base studies have USA as a country or US policy case (607 findings). Included: audits and
  oversight reports (GAO, DOE OIG, Commerce OIG, TIGTA, CRS, CBO, JCT) in full where institutionally relevant, plus
  quasi-experimental, modelled and qualitative findings that bear on a specific Atlas program or institution.
  Excluded: findings about outcomes with no Atlas program or institution (macro tariff welfare, nuclear cost
  histories, non-US cases), purely theoretical findings and authors' recommendations (e.g. deese2026concentrating-f5).
* One administering institution per finding; oversight bodies (GAO, OIGs, TIGTA, CRS, CBO, JCT) are not linked to
  their own reports.
* Package-level IRA tax-credit evidence is linked to the atlas umbrella ids (`US-IRC-45X`, `US-IRC-48E`,
  `US-IRC-30D`, `US-IRC-45W`, `US-IRC-30C`, `US-IRC-48D`, `US-IRC-6417-6418`), not to the technology-specific IPS
  records (`US-45X-BATT`, `US-45X-SOLAR`, `US-45X-WIND`, `US-48E45Y-SOLAR`, `US-48E-STORAGE` ...). The merge step may
  want to propagate umbrella links to child IPS records.
* Energy Community bonus evidence is linked to `US-IRC-48E` (the bonus also applies to sections 45/48/45Y).
* Predecessor programmes: rows whose note starts with a programme label (e.g. "Predecessor section 45 PTC ...",
  "Pre-IRA section 30D plug-in credit", "ARRA section 1603 ...") concern an earlier or related programme; the
  limitations column says so. Reviewers should decide whether these belong on the current Atlas record.
  Cases: barradale2010impact and gao2015electricity (pre-IRA 45/48 to `US-48E45Y-WIND` / `US-IRC-48E`); li2017market
  and xing2021what (pre-IRA 30D, same Code section, to `US-IRC-30D`); amiti2019impact, fajgelbaum2020return,
  flaaen2026disentangling (2018 tariff waves to `US-232-PROGRAM` / `US-201-SOLAR-SAFEGUARD`).
* evidence_class mapping: GAO/OIG/TIGTA/CRS -> descriptive_audit (modelled GAO simulations -> modelled_result);
  CBO/JCT scores -> modelled_result; causal_quasi_experimental / causal_structural / causal_experimental ->
  causal_research; modelled -> modelled_result; qualitative_mechanism / synthesis -> qualitative_institutional;
  statutory descriptions (buffie2025iraa/irab, irs2025certifications-f2) -> statutory_fact; curated INST cases ->
  qualitative_institutional.
* **Vocabulary gap:** the vocab has no class for non-audit descriptive statistics or associational (observational
  regression) findings. These rows (most of the 51 `administrative_record` rows; the rest are genuine agency
  records from bis2021effect, nguyen2022electric and irs2025certifications) (e.g. tavarez2026clean, seel2023generator, rand2026queued, johnston2026grid,
  kurban2022does-f3, goldstein2018simultaneous, duchin2012politics, gazmararian2026why) were coded
  `administrative_record` as the least-wrong value. Proposal: add `observational_association` (and possibly
  `descriptive_statistics`) to `evidence_classes`, then recode.
* **Theme gap:** the theme list has no "programme outcome" value. Outcome evidence (employment, investment, trade
  flows) is coded `program_implementation`; cost, inframarginality and cost-per-job evidence is coded
  `public_finance_performance`. Reviewers may prefer a new theme such as `program_outcomes`.

## Open questions

1. Should evidence on historical programmes (ARRA Smart Grid, Title XVII 1703/1705 portfolio, CCPI/FutureGen, TARP,
   SLFRF, Opportunity Zones, SBIR) attach only to institutions (current practice here) or also to new historical
   atlas program ids?
2. `gao2023federal` (Made in America Office waivers) is linked to `omb` and `US-BABA`; the waivers cover the Buy
   American Act generally. No atlas program exists for the economy-wide Buy American Act (bombardini2024increasing
   evidence was not linked for that reason; `US-BUY-AMERICAN-PV` is PV-specific). Proposed id: `US-BUY-AMERICAN-ACT`.
3. SBIR/STTR has no atlas program id; evidence (howell2017financing, howell2025opening, lerner1999government,
   wallsten2000effects, INST-003) is linked to `doe`, `dod`, `sba`. Proposed id: `US-SBIR-STTR`.
4. Generator interconnection evidence (seel2023generator, johnston2026grid, rand2026queued) is linked to `ferc` only;
   `US-FERC-INTERCONNECTION` covers small generators (up to 20 MW) and was not linked. A program id for FERC Order
   2023 large-generator interconnection may be needed.
5. Section 301 China tariffs (freund2024us, bown2020united) are linked to `ustr`; no atlas id for the general 301
   China action exists (only `US-301-CHINA-BATT`, `US-301-CHINA-EV-MAGNETS`).
6. Antidumping evidence (flaaen2020production-f1) is linked to `doc_ita`; `usitc` (injury determinations) has no
   evidence row.
7. Several findings report 2025-26 changes that the institution registries should reflect: OCED staff fell from 285
   to 42 and 35 projects (about $6.4bn) were named for termination (gao2026department-f1, f2); Commerce cancelled
   about $7.8bn of CHIPS R&D awards including Natcast (gao2026semiconductors-f4); EDA Tech Hubs implementation grants
   were not carried forward (crs2026tech-f2); NEVI/CFI disbursement pause and Joint Office staff cuts
   (gao2025electric-f5); OBBBA rescission of about $13.5bn unobligated DOE IRA authority, $9.7bn of it at the loan
   office (gao2026funding-f3). These are Evidence Base extractions, not primary-source checks of current status.

## Coverage gaps (no evidence row in this batch)

Missing evidence never means absence of activity or performance.

* Institutions: dfc, ustda, ffb, treasury_oia, treasury_otp, cfius, usitc, cbp, doc_ita (one row only), dod_osc,
  dod_ibp, doc_usia, doe_mesc, doe_eere, doe_ne, doe_sc, doe_ceser, doe_ia, doc_nist_mep, doc_mfg_usa, nsf, nsf_tip,
  dol, doi, usgs, dos, dos_enr, dot, dot_fta, dot_marad, epa, nrc, permitting_council, arc, dra, nbrc, nec, nsc, ostp,
  cea, ceq, nedc, state_energy_offices, state_utility_commissions; oversight bodies (gao, cbo, jct, crs, doe_oig,
  doc_oig, tigta, dod_oig) by design.
* Atlas programs: US-DFC-FINANCE, US-USTDA-GRANTS, US-EXIM-CTEP, US-DOD-OSC-LOANS, US-DOE-MESC-IRA-50143,
  US-DOE-OFFICE-CRITICAL-MINERALS, US-NIST-MEP, US-NIST-MFG-USA, US-NSF-ENGINES, US-CFIUS-REVIEW,
  US-OUTBOUND-INVESTMENT, US-IEEPA-TARIFFS, US-RUS-NEW-ERA. Linked atlas programs: US-IRC-45X, US-IRC-48E, US-IRC-30D,
  US-IRC-45W, US-IRC-30C, US-IRC-48D, US-IRC-6417-6418, US-DOE-LPO-1706, US-DOE-ATVM, US-NDS-ACQUISITIONS,
  US-EXIM-GENERAL, US-SBA-CAPITAL, US-CHIPS-MFG-INCENTIVES, US-CHIPS-RD, US-EDA-TECH-HUBS, US-BIS-EAR-CONTROLS,
  US-IRA-DPA-30001, US-201-SOLAR-SAFEGUARD, US-BABA, US-232-PROGRAM.
* IPS records with direct links (12): US-45Q, US-45U-NUCLEAR, US-45V, US-48C-ALLOCATIONS, US-48E45Y-WIND,
  US-ADCVD-SOLAR, US-DOD-MP-PRICE-FLOOR, US-DOMESTIC-CONTENT-BONUS, US-DPA-T3-MATERIALS, US-GRIP, US-H2HUBS,
  US-NEVI-CFI. The other 115 IPS records have no direct link, including all DOE loan and grant records by technology
  (US-DOE-LOANS-BATT, US-DOE-LOANS-EV, US-DOE-LPO-NUCLEAR, US-BIL-BATTERY-GRANTS ...), TFP, FERC Order 1920, permitting,
  nuclear (ARDP, HALEU, NRC reform), Section 232 copper/aluminium/polysilicon/autos, FEOC rules, UFLPA exclusions,
  EXIM Vault/SCRI/nuclear, LNG and fossil measures, state incentive packages (state-level deal evidence is linked to
  `state_economic_development_agencies` only).
* Evidence Base corpus gaps relevant to the Atlas: no US study on DFC, USTDA, EXIM after 2019, CFIUS or outbound
  investment rules, IEEPA tariffs, NIST MEP or Manufacturing USA, NSF Engines, DOE MESC, LPO nuclear, or NRC
  licensing reform.
