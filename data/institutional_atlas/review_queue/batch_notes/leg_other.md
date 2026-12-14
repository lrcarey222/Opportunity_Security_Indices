# leg_other staging batch: notes for reviewers (2026-12-13)

Scope: NDAAs FY2022-FY2026, appropriations acts FY2022-FY2026 (plus FY2027 DPA extenders), and 119th-Congress proposals.
Generator: scratch script (not in repo). The enrolled public-law HTML for 14 laws was downloaded from GovInfo and the cited
sections and account headings were read. BILLSTATUS XML for 18 bills from the 119th Congress was downloaded from GovInfo bulk data and parsed.
The web search budget for the session ran out before this batch began. Proposals were therefore found only from bill numbers
in other batches, related-bill links in BILLSTATUS, and the task brief. See "Coverage gaps".

Files: `legislation.yml` (24 legislation, 109 provisions), `provision_authority.csv` (104), `legislation_committee.csv` (81,
copied from the repository BILLSTATUS table for the 9 bills of this batch already there), `bills_additions.csv` (17), `sources.csv` (49).

## Status changes since 2025 recorded here
- **FY2026 NDAA = S. 1071, P.L. 119-60 (2025-12-18).** Sec. 842 adds 10 U.S.C. 4865 (FEOC battery sourcing; 2028/2029/2031 phase-in).
  Sec. 844 adds Mo/Ga/Ge to 4872. Sec. 847 is an FY2026 limit on DoD purchases of PV from FEOCs. Secs. 905-906 cover OSC (nuclear
  category, fees). Sec. 867 lists Industrial Base Fund uses. Sec. 8101 extends the DPA to 2026-09-30. Title LXXXV is the COINS Act: it adds DPA
  Title VIII outbound investment authority, sunsets 7 years after enactment and authorizes $150m a year for two years. Title LXXXVII
  (DFC): sunset to 2031-12-31, maximum contingent liability $205bn, and an Equity Investment Account.
- **DPA sunset chain:** 2025-09-30, then CR date 2026-01-30 (P.L. 119-37 sec. 130), then 2026-09-30 (P.L. 119-60), then 2026-12-11 (P.L. 119-103
  sec. 2004), then 2027-09-30 (H.R. 1520 div. E sec. 110). H.R. 1520 was signed 2026-12-12 according to the White House. No P.L. number has been published yet.
- **FY2026 appropriations enacted:** P.L. 119-37 (H.R. 5371, 2025-11-12; it ended the October-November lapse), P.L. 119-74
  (H.R. 6938, 2026-01-23: CJS, E&W, Interior) and P.L. 119-75 (H.R. 7148, 2026-02-03: Defense, Labor-HHS, THUD, FSGG, NSRP-State,
  with a Homeland CR to 2026-02-13). The text records a lapse from about 2026-01-31. No full-year FY2026 Homeland Security act was looked for (outside scope).
- **FY2026 DOE:** no OCED appropriation heading; EERE $3.1bn. Sec. 311 moves $5.165bn of unobligated IIJA DOE balances, including
  $3.1bn for SMR and ARDP awards, $375m for a transformer supply-chain program in GDO and $150m of LPO credit subsidy for advanced nuclear.
- **OSC credit program:** $49.2m (FY2024; up to $984m principal), $89.049m (FY2025 CR; $4bn), $97.77m (FY2026; $4.39bn).
- **EXIM:** the charter still ends 2026-12-31. H.R. 1520 (EAH text) has no EXIM extension. S. 3772 (to 2036) was introduced
  2026-02-04 and has not moved. A committee-minority release (2026-12-09, registered by another batch and not fetched here) says a 5-year
  extension is in the FY2027 NDAA agreement. H.R. 8800 passed the House 2026-07-22 and S. 4784 was reported. The final conference vehicle was not found.
  **Recheck after 2026-12-31.** The FY2026 EXIM program appropriation also keeps Export Enhancement Act sec. 117(a) in effect only to 2026-09-30.

## Open questions (legal / congressional / fiscal)
1. DPA lapse windows: (a) between 2025-09-30 and the enactment of P.L. 119-37 on 2025-11-12, and (b) between 2026-12-11 and 2026-12-12.
   Did any authorities lapse, and were the extensions retroactive? (legal)
2. H.R. 1520: confirm the P.L. number and the enrolled text when GovInfo posts them. BILLSTATUS (updated 2026-12-12) still says "Presented to
   President", so the record is flagged `conflict_flagged`.
3. P.L. 119-75 short title: sec. 1 reads "Consolidated Appropriations Act, 2026", but another batch calls it "Further Consolidated…". Harmonise sources.csv.
4. FY2026 sec. 311(d): which IIJA programs lost balances. The act cites IIJA sec. 40323, EPAct title IX subtitle J, sec. 969D and sec. 962(b)(2)(B)-(C).
   These are probably OCED demonstration lines, but this needs subject review. It is not a rescission. Should the Atlas add a `transfers` effect?
5. Provision ids for appropriations paragraphs use `<leg>:s<div>-<title>-<slug>` (e.g. `hr6938-119:sB-III-eere`). Numbered general
   provisions in multi-division acts use `<leg>:s<div>-<section>` (e.g. `hr7148-119:sA-8134`). Please confirm the convention. leg_major used `:sJ-VIII-nevi`.
6. DPA extensions are mapped to `dpa_title_i`, `dpa_title_iii` and `dpa_title_vii` (ai_extracted). Sec. 717(b)-(c) exceptions were not transcribed.
7. Loan principal caps (DFC program account, OSC) appear only in summaries, because a provision holds one `amount_usd`. Consider separate
   `loan_authority` rows in program_appropriations.csv.
8. The FY2023 div. N NIST ITS $27m paragraph: its placement in the disaster supplemental was inferred from text position. Check it.
9. The FY2024 GDO paragraph has further dollar figures ($1.685bn, $865m) that were not read in context and are not recorded.
10. bills_additions uses `not_enacted` (bills.csv vocabulary) for proposals; legislation.yml uses `category: proposal`.

## Proposed new ids (not used in crosswalks)
- authority `ndaa24_154_battery_entities` (FY2024 NDAA sec. 154; DoD ban on CATL/BYD/Envision/EVE/Gotion/Hithium batteries from 2027-10-01).
- authority `ndaa23_857_magnet_provenance` (10 U.S.C. 4811 note magnet provenance disclosure).
- authority `ndaa21_848_strategic_materials_preference` (FY2021 NDAA sec. 848, amended by FY2025 sec. 847).
- authority `dod_industrial_base_fund_10usc4817` (also proposed by leg_major).
- authority `ndaa26_847_pv_feoc` (annual PV/inverter FEOC limitation; may recur in later NDAAs or appropriations).

## Coverage gaps
- No web search was available. CHIPS reauthorisation proposals, industrial finance corporation or development bank bills, other critical
  minerals bills (beyond H.R. 7037), Section 122/232 reform bills and any House EXIM bill were **not identified**. Their absence here means
  nothing about whether they exist.
- Explanatory-statement tables (program-level splits, CHIPS allocations, EDA Tech Hubs in FY2026) were not fetched.
- FY2022 NDAA secs. 841-844 and the FY2023 NDAA DPA and industrial-base sections were not recorded. The FY2027 NDAA (H.R. 8800 / S. 4784) and the
  FY2026 committee versions (H.R. 3838, S. 2296) have no provisions recorded.
- For proposals, H.R. 7037, H.R. 4776, S. 1272 and H.R. 7688 were read only at the heading level, so those provisions are `ai_extracted`. H.R. 6562 text was not read.
- `legislation_committee.csv` covers only the 9 bills already in bill_committees.csv. For the 17 added bills, extend the BILLSTATUS pull
  using bills_additions.csv.

## Verification

Fact-check pass 2026-12-13 (skeptical reviewer). Primary sources were re-fetched from GovInfo: enrolled public-law HTML for P.L. 117-103, 117-263, 117-328, 118-31, 118-42, 118-47, 119-4, 119-37, 119-60, 119-74, 119-75 and 119-103; BILLSTATUS XML (bulk data) for H.R. 1520, S. 1071, S. 2296, H.R. 5371, 6500, 6938, 7148, 7037, 4776, 8800, 7688, 735, 6562 and S. 4784, 3772, 1272; the H.R. 1520 EAH text and the White House briefings index. The web-search budget was used up, so no secondary search was possible.

Structural checks: legislation.yml parses (24 legislation, 109 provisions). All CSV headers match the data dictionary and bills.csv. Every enumerated value (legislative_status, category, effect, financial_forms, fiscal_measure, verification_status, conflict, source_type) is in vocab.yml. Every institution and authority id is in ids.yml. Instruments, sectors and techs are in config. Every source_id resolves to sources.csv, and every legislation_committee committee_id is in committees_api.csv. The 81 legislation_committee rows all match sources/congress/bill_committees.csv; the only differences are in activity capitalisation. The only conflict_flagged records are hr1520-119 and hr1520-119:sE-110, and both are deliberate.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | FY2026 NDAA = S. 1071, P.L. 119-60, signed 2025-12-18. Senate passed 2025-08-01, House amendment 2025-12-10, Senate concurred 2025-12-17. | confirmed | PLAW-119publ60 header; BILLSTATUS s1071 |
| 2 | Sec. 842 adds 10 U.S.C. 4865, with phase-ins on 2028-01-01 (new programs), 2029-01-01 (standard batteries) and 2031-01-30 (existing programs), the >95% non-FEOC exception and one-year waivers | confirmed | P.L. 119-60 sec. 842, 139 Stat. 973-975 |
| 3 | Sec. 847: FY2026 FEOC PV/inverter limitation, waiver with 30-day certification, third-party financing excluded, one-year delay for combat-capability assets | confirmed | P.L. 119-60 sec. 847 |
| 4 | Sec. 8101 moves the DPA sec. 717(a) sunset from 2025-09-30 to 2026-09-30 | confirmed | P.L. 119-60 sec. 8101 |
| 5 | COINS Act: $150,000,000 authorized for each of the first two fiscal years (Treasury, transferable to Commerce); title terminates 7 years after enactment (2032-12-18 by calculation) | confirmed. "This Act" in sec. 8505 is the NDAA, so the date is computed from 2025-12-18 | P.L. 119-60 secs. 8503, 8505 |
| 6 | DFC: sunset 2031-12-31 (sec. 8744); maximum contingent liability $205,000,000,000 (sec. 8753) | confirmed | P.L. 119-60 secs. 8744, 8753 |
| 7 | DPA sunset chain: P.L. 119-37 sec. 130 (CR date 2026-01-30 via sec. 106(3)); P.L. 119-103 sec. 2004 (to 2026-12-11); H.R. 1520 div. E sec. 110 (to 2027-09-30) | confirmed. The P.L. 119-37 (2025-11-12) and P.L. 119-103 (2026-09-02, H.R. 6500) dates were also confirmed | P.L. 119-37; P.L. 119-103; BILLS-119hr1520eah |
| 8 | H.R. 1520 signed 2026-12-12 | conflict (kept as flagged). The White House index lists "Congressional Bill H.R. 1520 Signed into Law" on 2026-12-12, but BILLSTATUS (updateDate 2026-12-12T12:08Z) still shows the latest action as "Presented to President" on 2026-12-11 and no law number. The EAH text confirms the CR to 2027-03-19 and has no EXIM extension | whitehouse.gov briefings index; BILLSTATUS hr1520 |
| 9 | OSC credit program: FY2024 $49,200,000 (principal up to $984,000,000; available to 2026-09-30); FY2025 $89,049,000 (up to $7.9m admin; $4,000,000,000); FY2026 $97,770,000 (up to $2.5m admin; $4,390,000,000) | confirmed. loan_subsidy_cost is the right measure, and the principal caps are kept in the summaries only | P.L. 118-47 sec. 8140; P.L. 119-4 sec. 1420; P.L. 119-75 sec. 8134 |
| 10 | FY2026 DOE sec. 311: $5,165,000,000 of IIJA balances repurposed | **corrected**. The amount and the split were confirmed: source lines sum to $5,165,000,000; destinations are $3.1bn NE, $375m GDO and $1.69bn under 311(c). But `fiscal_measure: appropriated` with `amount_usd` would count a transfer of existing budget authority as new FY2026 appropriations. Part of it ($1.69bn) is also already inside the EERE and LPO heading amounts recorded in this batch. amount_usd and fiscal_measure were removed from hr6938-119:sB-311, and the sec. 311(d) source amounts and the reason were added to the summary | P.L. 119-74 sec. 311, 140 Stat. 87-89 |
| 11 | FY2026 EERE $3,100,000,000; LPO admin $35,000,000 (fees est. $240m, net $0); LPO advanced nuclear $150,000,000 credit subsidy | confirmed | P.L. 119-74 div. B title III |
| 12 | FY2023 NDAA sec. 1414: $1,003,500,000 authorized to the NDS Transaction Fund for FY2023-FY2032 purchases (NdPr/NdFeB, titanium, etc.) | confirmed. The measure is "authorized" | P.L. 117-263 sec. 1414 |
| 13 | FY2024 NDAA sec. 154: DoD battery ban on CATL, BYD, Envision, EVE, Gotion and Hithium (and successors) from 2027-10-01; sec. 903 adds 10 U.S.C. 149 (OSC) | confirmed | P.L. 118-31 secs. 154, 903 |
| 14 | EXIM program budget $5m (FY2022) and $20m (FY2026, available to 2029-09-30); FY2026 EXIM admin $125m with Export Enhancement Act sec. 117(a) kept to 2026-09-30; DFC CCA $983,250,000 (FY2026; $243m admin; $740.25m programs; net est. $547,450,000; principal cap $15bn); FY2022 DFC CCA $698m | confirmed | P.L. 117-103 div. K; P.L. 119-75 div. F |
| 15 | DPA Purchases: $388,327,000 (FY2022), $372,906,000 (FY2023), $587,905,000 (FY2024), $463,377,000 (FY2025 sec. 1403(17)), $321,923,000 (FY2026); NDS $93.5m (FY2023 sec. 8034) and $5.7m (FY2026) | confirmed | P.L. 117-103; 117-328; 118-47; 119-4; 119-75 |
| 16 | FY2022 OCED $20m; FY2024 OCED $50m and GDO $60m; FY2024 CHIPS allocation sec. 546 | confirmed | P.L. 117-103 div. D; P.L. 118-42 div. D and C |
| 17 | Proposal statuses: H.R. 7037 passed the House 2026-06-08; H.R. 4776 passed the House 221-196 on 2025-12-18; H.R. 8800 reported (H. Rept. 119-698) and passed 216-212 on 2026-07-22; S. 4784 reported 2026-06-15; H.R. 7688 reported 2026-04-15 (H. Rept. 119-611); S. 3772, H.R. 735, S. 1272 and H.R. 6562 introduced only; S. 2296 passed the Senate 2025-10-09 | confirmed (as of BILLSTATUS download 2026-12-13) | BILLSTATUS |

Open questions resolved by this pass:
- Q3: the sec. 1 short title of P.L. 119-75 is "Consolidated Appropriations Act, 2026", and the BILLSTATUS title agrees. Another batch's "Further Consolidated…" label comes from the long title, not the short title.
- Q8: the $27m NIST ITS paragraph in P.L. 117-328 sits inside div. N (Disaster Relief Supplemental Appropriations Act, 2023). The division is confirmed from the text offsets. The title number (II, used in the provision id) was not re-read.

Remaining concerns: the H.R. 1520 P.L. number and enrolled text are still pending (recheck GovInfo). The DPA lapse windows (Q1) remain a legal question. Proposals read at heading level stay ai_extracted. The EXIM 2026-12-31 charter expiry and the FY2027 NDAA EXIM extension were not re-checked (no search budget). No record was raised to source_checked in this pass, because the records were already marked source_checked by the batch and the re-check agrees with them.
