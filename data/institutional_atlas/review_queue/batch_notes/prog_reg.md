# prog_reg staging batch (P4): notes for reviewers

Scope: 48 IPS records not matched by the P1-P3 rules, plus atlas ids US-IEEPA-TARIFFS, US-201-SOLAR-SAFEGUARD, US-BABA
and US-232-PROGRAM (52 program records). Accessed 2026-12-13. Programs: 12 source_checked, 40 ai_extracted.
Generator scripts were run from the session scratchpad; nothing outside this folder was edited.

## Status changes found since 2025 (primary-source checked unless marked)
- IEEPA tariffs: Supreme Court, Learning Resources v. Trump (No. 24-1287 with No. 25-250, decided 2026-02-20), held
  IEEPA does not authorize tariffs. EO 14389 (2026-02-20, 91 FR 9437) ended the duties under nine EOs. A Section 122
  surcharge (Proclamation 11012) followed, and the repository snapshot says it expired 2026-07-23. Refund litigation
  (CIT order of 2026-03-04, CBP's CAPE refund system, government appeal) is reported only by secondary sources.
- Section 201 CSPV safeguard: ended 2026-02-06. USITC evaluation TA-201-075 (91 FR 12814).
- MERP / waste emissions charge: P.L. 119-21 sec. 60012 rescinded unobligated CAA sec. 136(a)-(b) balances and moved the
  charge start to calendar year 2034.
- OOOOb/OOOOc: deadlines extended (IFR 2025-07-31; final 2025-12-03), reconsideration final 2026-04-09, and a further
  proposal 2026-10-29.
- Fossil leasing: P.L. 119-21 secs. 50101-50105 and 50201-50204. Sec. 50302 adds renewable energy fees on federal land.
- NRC: EO 14300. NRC final rule on DOE/DoW-authorized designs (effective 2026-11-25) and a proposed licensing overhaul
  (2026-09-24).
- Bulk-power system EO: the Federal Register numbers it **EO 14421** (91 FR 55995). The IPS note and one secondary source
  say 14420.
- FCC Covered List: foreign-produced power inverters added 2026-07-28 (DA 26-786). DA 26-870 (2026-08-20) modified the
  entry; not read.
- Russian uranium: waivers end no later than 2028-01-01, and the prohibition ends 2040-12-31. IPS says "waivers end 2027";
  the 2027 import cap is the last one.
- NEVI: FHWA guidance revised 2025-08-13. The suspension litigation and the FY2026 transfer of unobligated NEVI funds come
  from secondary sources only. They report two amounts (503,756,000 vs 879,000,000 USD), so the record is conflict_flagged.
- RGGI: Virginia rejoined 2026-07-01, and Pennsylvania left in November 2025 (secondary).

## Open questions (legal / subject reviewers)
1. IEEPA refunds: current status of the Federal Circuit appeal of the CIT universal refund order. Do Brazil/India IEEPA
   duties fall within EO 14389?
2. US-FED-ENERGY-PERMITTING bundles several items with different statuses. Should it be split into IRA review funds
   (partly rescinded by P.L. 119-21 secs. 60014/60023), the 2022 MOU and BLM programmes?
3. FERC Order 1920: has the 4th Circuit ruled (Appalachian Voices v. FERC, No. 24-1650 et al.)? Confirm the effective date.
4. US-BPS-EQUIPMENT-EO: statutory basis (IEEPA/NEA?) and any DOE implementing order. It is set to status unknown.
5. US-SOLSMART, US-ARC-POWER, state incentive records, US-HEMLOCK-POLYSILICON: current status unknown.
6. AML amount (11,293,000,000 USD, IIJA sec. 40701) and the Low-No IIJA advance appropriation per year: verify against
   the statute.
7. Committee "authorizer" rows are inferred from rule text (ai_extracted). The committee batch should confirm the clauses.
   Exception: the uranium waiver-notification committees are statutory and source_checked.
8. 201 safeguard: confirm the Proclamation numbers (9693 and the 2022 extension) in the Federal Register.

## Proposed new ids (not used in crosswalks)
- institutions: `fcc` (Covered List), `dhs_fletf` (Forced Labor Enforcement Task Force), `dot_nhtsa`, `doi_blm`,
  `doi_boem`, `doi_osmre`, `usda_fs`, `president` or `eop` (Section 232/IEEPA/201 decision maker), `far_council`.
- authorities: `secure_networks_act_2019` (47 U.S.C. 1601-1609), `caa_136_merp`, `nga_7_certificates` (15 U.S.C. 717f),
  `smcra_aml`, `ocsla_12a_withdrawal`, `epca_32908_label`, `ta1974_122_surcharge`, `ta1974_204d_evaluation`,
  `arc_40usc14321`, `eo_14421_bps` (or IEEPA/NEA), `tariff_act_1930_338`.
- programs: US-122-SURCHARGE (Proclamation 11012, expired), US-301-FORCED-LABOUR-60 (91 FR 47318),
  US-232-WIND-TURBINES (Procl. 11074), US-232-CRITICAL-MINERALS (Procl. 11001), US-232-ROBOTICS (Procl. 11077),
  US-ADCVD-ACTIVE-ANODE (graphite, China; ITC 91 FR 16968), US-338-CANADA.

## Coverage gaps
- AD/CVD records cite only the repository order table: no case numbers, rates or sunset dates. Exceptions: solar,
  LPT Korea and wind towers, which have 2026 FR notices.
- Several programs have no program_authority row because their authority is not in ids.yml (FCC, MERP, NGA 7, AML, ARC,
  wind withdrawal, fuel-economy label, BPS EO, state measures).
- State and regional records are minimal (jurisdiction_level state/regional, IPS-sourced) and were not checked against
  state sources.
- program_sector_node rows come from IPS mappings (basis ips_mapping), except the 201 safeguard and the horizontal atlas
  programs.
- eCFR and govinfo pages need an API or curl (the eCFR website redirects to an unblock page). congress.gov returns 403.

## Verification

Skeptical fact-check pass, 2026-12-13. Primary sources: Federal Register API (federalregister.gov/api/v1), GPO enrolled
public laws (govinfo PLAW-117publ58, PLAW-118publ62, PLAW-119publ2, PLAW-119publ21), eCFR versioner API, the Supreme
Court slip opinion, and FCC docs.fcc.gov notices. The web-search budget was used up, so litigation status could not be
searched (see the last items below).

Structural checks: programs.yml parses (52 records, no duplicate ids); all 7 CSV headers match DATA_DICTIONARY section 3
plus the provenance columns; every enumerated value is in vocab.yml; every institution/authority/atlas-program id is in
ids.yml, every IPS id is in records.yml and every committee id is in committees_api.csv. **Corrected:** 7 source_ids used in
programs.yml had no row in sources.csv (procl_9693, procl_10339, procl_11045, procl_10962, fr_2024_10872, fr_2025_08688,
fr_2026_18370), so rows were added. Rows were also added for fr_2024_00366, procl_10779 and procl_10790.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | IEEPA: Learning Resources v. Trump decided 2026-02-20; 24-1287 vacated and remanded for lack of jurisdiction, 25-250 affirmed | confirmed | Slip opinion syllabus (supremecourt.gov 24-1287diff_3d9g.pdf) |
| 2 | EO 14389 signed 2026-02-20, 91 FR 9437; Proclamation 11012 signed 2026-02-20, 91 FR 9339 | confirmed. No later FR document extends the s.122 surcharge (FR search on "import surcharge" after 2026-02-26) | FR API docs 2026-03832, 2026-03824 |
| 3 | 201 safeguard: Proclamation 9693 (83 FR 3541, signed 2018-01-23) and Proclamation 10339 (87 FR 7357, signed 2022-02-04); TA-201-075 at 91 FR 12814 | confirmed. **Corrected:** history omitted Proclamations 10779 (89 FR 53333, 2024-06-21) and 10790 (89 FR 66181, 2024-08-12), now added. Their content summaries are from memory, not from the text | FR API |
| 4 | Russian uranium: caps of 464,183 kg (2026) and 459,083 kg (2027); waivers end no later than 2028-01-01; subsection ends 2040-12-31; 90-day start; notification to ENR/Finance/E&C/W&M in sec. 3112A(d)(2)(D)(ii) | confirmed | P.L. 118-62 sec. 2 (govinfo) |
| 5 | NEVI 5,000,000,000 (Div. J, title VIII, para. (2)); CFI 300m/400m/500m/600m/700m (sec. 11101(b)(1)(C)) | confirmed. **Corrected** program_appropriations.csv: source changed from repo_rmi_provisions to pl_117_58, rows raised to source_checked, NEVI funding_type mixed changed to discretionary, availability text fixed | P.L. 117-58 enrolled text |
| 6 | Low-No: 5,250,000,000 Div. J (1.05bn a year) and 49 USC 5338(a)(2)(N) amounts summing to 374,550,890 | confirmed. **Corrected:** fiscal_measure of the 5338 contract authority changed from authorized to appropriated, to match the batch's own CFI treatment. The two streams are additive, which the note now says | P.L. 117-58, 135 Stat. 913-914, 1437-1438 |
| 7 | AML 11,293,000,000 (sec. 40701(a) authorization; Div. J appropriation with 25m for 40701(g)) | confirmed | P.L. 117-58 |
| 8 | P.L. 119-21 sec. 60012 (MERP rescission; WEC moved to calendar year 2034), 60014, 60023, 60026, 50101 (quarterly lease sales), 50103, 50201-50204, 50302 | confirmed (sec. 60014 rescinds only IRA sec. 60115 "efficient, accurate and timely reviews" funds) | P.L. 119-21 (govinfo) |
| 9 | WEC rule 89 FR 91094 disapproved by H.J. Res. 35 = P.L. 119-2, signed 2025-03-14; CRA revocation 90 FR 21225 effective 2025-05-19 | confirmed | govinfo PLAW-119publ2; FR API 2025-08688 |
| 10 | OOOOb/OOOOc: 89 FR 16820 (effective 2024-05-07); IFR 90 FR 35966; final 90 FR 55671; reconsideration 91 FR 18056 (effective 2026-06-08); proposal 91 FR 68234 | confirmed. **Corrected:** the program_authority "establishes" row cited the 2025 deadline-extension IFR; it now cites the 2024 final rule and is source_checked | FR API |
| 11 | FERC Order 1920 (89 FR 49280, effective 2024-08-12), 1920-A (89 FR 97174, effective 2025-01-06), 91 FR 82226 | confirmed. **Corrected:** added the 1920-B citation (90 FR 17692); 91 FR 82226 is a PECO-specific extension notice, published 2026-12-14 | FR API |
| 12 | EO 14421 (91 FR 55995, signed 2026-08-26); fr_2026_18370 is a DOE RFI at 91 FR 57322 (2026-09-09) | confirmed. The IPS/secondary "14420" is wrong | FR API |
| 13 | FCC DA 26-786 (2026-07-28; interagency determination 2026-07-27) and DA 26-870 (2026-08-20; DoW determination 2026-08-19; 45X-eligible inverters, citing P.L. 119-21 sec. 70514) | confirmed. **Corrected:** the sources.csv note said DA 26-870 was "Not read" | docs.fcc.gov DA-26-786A1.txt, DA-26-870A1.pdf |
| 14 | FAR 25.101 domestic content: 60% baseline, 65% for 2024-2028, 75% from 2029 | confirmed, still current in eCFR as of 2026-12-01 | eCFR versioner API |
| 15 | Section 232 proclamations 10908, 10962, 10984, 11001, 11021, 11032, 11045, 11052, 11055, 11074 and 11077 (numbers, citations, signing dates) | confirmed (metadata only; rates not read) | FR API |
| 16 | EOs 14156 (90 FR 8433), 14241 (90 FR 13673), 14261, 14300 (90 FR 22587); wind memorandum 90 FR 8363; Order 2006 (70 FR 34190, effective 2005-08-12); NRC 91 FR 67195 (effective 2026-11-25) and 91 FR 60702 | confirmed. US-NRC-LICENSING-REFORM raised to source_checked (EO 14301 not checked) | FR API |
| 17 | IEEPA committee "authorizer" rows (W&M / Finance) | conflict (jurisdiction). IEEPA itself is usually referred to House Foreign Affairs and Senate Banking, so a caveat was added to the row limitations. No new rows were added; the committee batch should decide | House Rule X / Senate Rule XXV (not fetched) |
| 18 | NEVI FY2026 transfer (503,756,000 vs 879,000,000 USD) | unverifiable here; conflict_flagged kept | none (search budget exhausted) |
| 19 | IEEPA refund litigation (CIT order, CAPE, Federal Circuit appeal); FERC 1920 litigation in the 4th Circuit; Section 122 early end | unverifiable (search budget exhausted); left as stated with existing caveats | none |

Remaining concerns: vocab has no source_type for court decisions (scotus_24_1287 is filed as "statute"). AD/CVD
records still rest on the repository order table. State and regional records are unchecked. The "authorizer" committee
rows are still `inferred` from rule text that was not quoted.
