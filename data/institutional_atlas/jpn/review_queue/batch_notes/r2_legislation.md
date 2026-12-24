# r2_legislation: notes

as_of 2026-12-21; sources fetched 2026-12-22. All records are AI-provisional and descriptive.

## What was done

- 12 Acts with 41 provisions, 48 committee rows (referral and report in both Houses), 35 provision-authority links.
- 2 committees (Committee on Rules and Administration of each House) and 4 committee-institution rows for `jp_ndl`.
- None of the 13 listed Act numbers was already in the merged `legislation.yml`.

Commencement on 2026-12-21:

| Act | State |
| --- | --- |
| 29/2020 (DBJ) | in force 2020-05-22 |
| 70/2021 (ICE Act) | in force 2021-06-16 and 2021-08-02 |
| 54/2021 (Global Warming Act) | in force 2021-06-02 and 2022-04-01 |
| 60/2022 (Global Warming Act) | in force 2022-07-01 |
| 45/2024 (ICE Act) | in force 2024-06-07, 2024-09-02 and 2025-04-01 |
| 56/2024 (Global Warming Act) | in force 2024-06-19, 2025-04-01 and 2026-01-01 |
| 13/2025 (FY2025 tax) | recorded provisions in force 2025-04-01 |
| 12/2026 (FY2026 tax) | recorded provisions in force 2026-04-01, 2026-05-01 and 2026-07-31; priority technology credit (STMA art 42-5) pending, 2027-06-18 |
| 2/2026 (local tax) | recorded provisions in force 2026-04-01 |
| 41/2026 (Industrial Technology Enhancement Act; NEDO Act) | pending, 2027-06-18 |
| 43/2026 (Waste Management Act; Resource Effective Use Act) | selected provisions in force 2026-06-19 and 2026-09-16; both recorded provisions pending, 2028-12-18 |
| 92/2026 (designated waterways; JOGMEC Act) | only supplementary provisions art 7 in force on promulgation 2026-12-09; main provisions pending, 2027-06-08; collection of contributions pending, 2028-04-01 |

Pending dates are the dates shown by e-Gov. For Acts 41, 43 and 92 of 2026 (main provisions) they equal the last day the Act allows; no commencement Cabinet Order was read, so commencement may be earlier. 2028-04-01 is fixed in Act 92/2026.

## Act skipped

- Act No. 57 of 2026 (Cabinet bill 221-53). Its substance is digital administration and businesses that use government data. Its art 2 changes the IPA Act only to accompany that: directors from two to three (art 42(2)) and duties under the digital administration Act (art 47(1)(xxii)). It is treated as consequential for this Atlas. Pending; e-Gov shows 2028-01-16, the last day the Act allows.

## Member bills without a referral row

The sangiin.go.jp pages of the nine House of Councillors member bills (208-5, 210-2, 210-3, 211-4, 212-1, 212-6, 213-3, 213-5, 222-14) were fetched again. The referral date and committee fields are blank on all nine. No rows were written. The pages show no referral; this does not say why.

## What could not be read

- Commencement Cabinet Orders; dates come from e-Gov revision data.
- What the House of Representatives amended in the Act 13/2025 bill. The recorded STMA changes are in the promulgated text (checked in verification).
- Act 70/2021: articles amending Acts other than the ICE Act, read at caption level only.

## Ids used that are not in the merged master files

- None. `jp_local_tax_act` and `jp_jicn` came from the `r2_inst_auth` batch and are now in the merged files.

No link was written where no authority id exists: the Industrial Technology Enhancement Act (Act No. 44 of 2000), the Designated Waterways Act (Act No. 92 of 2026) and the Waste Management Act (Act No. 137 of 1970). The National Center for Industrial Property Information and Training has no institution id.

## Open questions

- P1: Should the two new credits (STMA art 42-12-7, in force 2026-07-31; STMA art 42-5, pending) have program records? None exists. They are linked to `jp_stma_other`.
- P1: Should authority records be added for the Designated Waterways Act and the Industrial Technology Enhancement Act? Suggested ids: `jp_designated_waterways_act_2026`, `jp_industrial_technology_act_2000`.
- P3: What did the House of Representatives amend in the Act 13/2025 bill? It did not remove the STMA changes recorded here.

## Corrections for existing records

- `jp_stma_strategic_production_credit`: from 2026-04-01 the credit is withheld if either the wage or the investment condition is unmet (before: only if both were unmet), and the wage growth threshold rises from 1 to 2 per cent (Act 12/2026, STMA art 42-12-6(14)).
- `jp_stma_other`: Act 13/2025 renumbered the carbon neutrality tax from art 42-12-7 to 42-12-6 and ended the digital transformation and 5G equipment credits. Act 12/2026 moved the window to 2028-03-31 and changed the rates (special depreciation 50 to 30 per cent; highest credit 14 to 10 per cent). It also set the eco-car tonnage tax window at 2026-05-01 to 2028-04-30.
- `jp-fy2024-tax-reform-act-2024:stma-cn-amend` and `jp-fy2021-tax-reform-act-2021:stma-42-12-7-cn`: the limitations say that the Act behind the 2028-03-31 window was not traced. It is Act No. 12 of 2026.
- `JPN-ECO-CAR-TAX`: no correction needed; it already shows the 2026-04-01 abolition of the environmental performance levy and the 2028-04-30 window.
- `jp_jic_act`: the 2050-03-31 date in ICE Act art 110(2)-(3) comes from Act 45/2024; it was 2034-03-31.
- `jp_ice_act`: Act 45/2024 added base strengthening products (art 2(14)) and the related tax reference (art 21-35(2)), and renumbered arts 21-13 to 21-28 as 21-20 to 21-35.
- `jp_nedo_act_2002`: Act 45/2024 added art 15(iii-2) and (viii-2). Act 41/2026 is the Industrial Technology Enhancement Act amendment; it changes art 15(viii) and is not in force.
- `jp_jogmec_act_2002`: Act 92/2026 adds art 11(1)(xxix) and a separate account; not in force (2027-06-08 at the latest, and 2028-04-01). Act 94/2026 (jp-jogmec-amendment-act-2026) is a separate amendment.
- `jp_ipa_act`: the content of Act 57/2026 is given under "Act skipped" above.
- `jp_dbj_act`: Act 29/2020 moved the deadlines to 2026-03-31 (decisions) and 2031-03-31 (completion). Act 36/2025 (jp-dbj-act-amendment-2025) moved them again.
- `jp_global_warming_act`: the local decarbonisation project system comes from Act 54/2021, in force 2022-04-01.

## Verification

Adversarial check on 2026-12-22. All 44 cited sources were fetched again (HTTP 200).

Confirmed:

- For all 12 Acts, compared by script with the bill progress pages: bill number, title, Act number, promulgation date, receipt and passage dates, and the 48 committee dates. No differences.
- e-Gov revision dates and status for every Act.
- STMA rates, windows, caps and thresholds, read in the consolidated revisions of 2025-04-01, 2026-04-01, 2026-06-25, 2026-07-31, 2027-06-18 and the current text.
- Article content of the bill texts for the recorded provisions; both committee jurisdictions and chairs.
- Blank referral fields on the nine House of Councillors member bill pages.
- Act 57/2026: art 2 makes only the two IPA Act changes described above. The skip stands.

Corrected:

- Pending dates were called scheduled dates. They are the last day the Acts allow (Acts 41, 43 and 92 of 2026).
- Act 70/2021: the business adaptation provisions are in art 2 of the amending Act, not art 1 (3 provisions, 3 crosswalk rows).
- Act 92/2026: art 11 is not among the provisions starting on 2028-04-01; the art 14(1) borrowing change starts on that date, not with the main provisions; the art 13 exemption was missing; only supplementary provisions art 7 is in force now.
- Act 41/2026: the patent rule (art 32) applies to State-commissioned research on priority technologies, not only to certified institutions.
- Act 12/2026: added the income exception to the production credit condition, the small-firm exception for art 42-12-7, the carry-forward condition for art 42-5, and the next-inspection exemption for battery electric vehicles.
- Act 45/2024: unsupported `hydrogen` sector tag removed; the products are set by Cabinet Order; medium-sized firms are defined in art 2(24); the NEDO items start on 2024-09-02.
- Act 54/2021: emissions reporting articles read in the bill text; raised to `source_checked` with specific content.
- Act 13/2025: provisions confirmed in the promulgated text; new source `jp_shugiin_housei_217_13_text`.
- Review clauses: "after N years" changed to "about N years after commencement".
- Closed questions: Act 29/2026 and Act 36/2025 are already in the merged `legislation.yml`.

Not checked: Cabinet Orders; the special rules under each Act named in Act 54/2021 beyond the bill text; articles of Act 70/2021 that amend other Acts.

Merge note: the merged `legislation.yml` was rewritten during this check (2026-12-22 12:51) and already holds these 12 Acts and 41 provisions in their form before verification. This batch must be merged again for the corrections to take effect.
