# Staging batch prog_transport_fuel: notes

As of 2026-12-20. Scope: programs.yml records for AUS-NVES, AUS-EV-FBT-EXEMPTION, AUS-DRIVING-THE-NATION, AUS-CLEAN-ENERGY-WORKFORCE, AUS-KURRI-KURRI, AUS-REFINERY-PRODUCTION-PAYMENT, AUS-FUEL-SECURITY-FACILITY, AUS-GAS-SUPPLY-INTERVENTIONS and AUS-GAS-RESERVATION, plus crosswalk fragments (program_instrument, program_authority, institution_program_role, program_budget_account, program_appropriations, program_sector_node, ips_mapping_review) and sources.csv.

## What was done

- Federal Register of Legislation: the website text pages do not render for fetch tools, but the public API works. Title metadata came from `api.prod.legislation.gov.au/v1/titles` (ids, assent dates, bill ids, status). Full text came from `v1/documents/find(titleId=...,asAtSpecification='Latest',type='Primary',format='Word',...)`; large compilations need `volumeNumber=1`, e.g. FBTAA. Texts read: NVES Act 2024 and its determinations; Electric Car Discount Act 2022; FBTAA s 8A (compilation 2026-07-01); Fuel Security Act 2021 (compilation 2025-12-05); FSSP Rule (compilation 2026-03-21); Appropriation (Fuel Security Response) Acts No. 1 and No. 2 2025-26; Appropriation Act (No. 1) 2026-27; EFIC Amendment (Strategic Reserve) Act 2026; Free TAFE Act 2025; Gas Market Code Regulations 2023; Customs (Prohibited Exports) Regulations Div 6 (ADGSM); ADGSM Guidelines 2023; Domestic Gas Reservation Act, Levy Act and Consequential Amendments Act 2026 and the Commencement Proclamation; FF(SP) Regulations 1997 (Schedule 1AB searched).
- Budget Paper No. 2 for October 2022-23 and for 2021-22: PDFs were downloaded through WebFetch and converted with pdftotext. Budget 2026-27 fuel overview page (budget.gov.au).
- Agency pages: EFA Strategic Reserve page, ARENA Driving the Nation page, Snowy Hydro project page and news listing.
- NEIS subsidy ledger: rows read by record_id for observed use.

## Key findings that change IPS records

1. **AUS-GAS-RESERVATION is no longer proposed.** The Domestic Gas Reservation Act 2026 (No. 119), the Levy Act (No. 120) and the Consequential Amendments Act (No. 121) were all assented on 2026-12-02. Sections 3-110 commence on 2027-01-01 under the Proclamation of 2026-12-10. LNG export licences and the 20% domestic supply obligation apply from 2028-01-01, and the AER is the Regulator. The Atlas status is funded_not_launched (legislated, commencing on a future date). The IPS record (status proposed, pilot_unreviewed) is outdated.
2. **AUS-FUEL-SECURITY-FACILITY** rests on a new statute: the EFIC Act Strategic Reserve function, inserted by Act No. 21, 2026 (assent 2026-04-01, Sch 1 in force from 2026-04-02). That function also underpins the Critical Minerals Strategic Reserve (au_crit_min_reserve_authority). The facility secures imported diesel and jet fuel, not domestic refining, so the IPS Oil|Refining cell is marked unsupported. NEIS ledger rows tagged AUS-FUEL-SECURITY-FACILITY are 2021-22 "Boosting Australia's Diesel Storage Program" grants, which belong to an earlier, separate program.
3. **AUS-REFINERY-PRODUCTION-PAYMENT**: the IPS fact-check of the March 2026 extension relied on Argus Media. It is now confirmed from the FSSP Rule compilation of 2026-03-21 (F2026L00308): commitment periods can run to 2030-06-30. Fuel Security Act s 58 is a special appropriation of $2,047m for quarters ending by 2030-06-30.
4. **AUS-EV-FBT-EXEMPTION**: plug-in hybrids were removed from 2025-04-01. A statutory review of the first 3 years is due within 18 months after 2025-12-31, that is by mid-2027.
5. **AUS-NVES**: the Act commenced 2025-01-01, but vehicles count only if entered on the RAV from 2025-07-01. Under s 93, a review must commence before 2026-12-31.

## Could not fetch

- dcceew.gov.au, dewr.gov.au, industry.gov.au (including PBS PDFs and the Hunter Power Project AIP plan summary), jobsandskills.gov.au and aph.gov.au/ParlInfo all returned 403 to WebFetch. Curl timed out on dewr and dcceew.
- No Portfolio Budget Statements program numbers were established. program_budget_account holds only the Fuel Security Act s 58 special appropriation (AU-SPAPP-FUEL-SECURITY-ACT-S58).

## Open questions for a human reviewer

- [P1] Kurri Kurri: neither the Commonwealth equity commitment (amount, date, instrument) nor the decision date has been verified. BP2 2021-22 has no Hunter Power Project measure. Cost figures conflict: $950m in 2023 and about $1.3bn from 2024, both kept with conflict_flagged. The commercial operation date as at December 2026 is unconfirmed (a 2026-07-06 Snowy update was seen only as a search lead).
- [P1] AUS-GAS-RESERVATION: confirm that the IPS record should be updated to enacted. Also add authority id au_dgr_act_2026 and legislation id au-domestic-gas-reservation-act-2026 (plus the Levy and Consequential Acts) to the master lists.
- [P1] Fuel and Fertiliser Security Facility: find the Part 5 Ministerial approval or direction that created it. Check whether the Advances to the Finance Minister ($800m, $1,200m, $2,000m for fuel security) were drawn for EFA, the Fuel Security Reserve or other measures. The program_appropriations rows link these to the facility only provisionally (ai_extracted).
- [P2] New Energy Apprenticeships: check the occupation list, the legal basis (presumed FF(SP) Sch 1AB item 554, Australian Apprenticeships Incentive System) and status after 2025-07-01. The Solar/Wind Deployment indirect cells depend on the occupation list.
- [P2] Driving the Nation: the legal basis for DCCEEW grants (NRMA, Hydrogen Highways) was not found, as no FF(SP) item names them. The NRMA grant ($43.23m in the ledger) exceeds the $39.8m Budget line. Hydrogen Highways delivery is unchecked.
- [P2] Committee referrals: the Electric Car Discount Bill (47th Parliament) and the Fuel Security Bill (46th Parliament, aus46_sen_econ_leg, which is not in the parliament batch) were recorded as authorizer from general knowledge. The NVES and DGR bill referrals are unknown. Portfolio estimates committees follow the parliament batch ids but were not checked against the allocation resolution.
- [P2] Administering department for the Fuel Security Act (taken as DCCEEW from IPS) and the Minister administering the EFIC Act (taken as the DFAT portfolio): neither was checked against an Administrative Arrangements Order.
- [P3] The Budget 2026-27 announced MSO expansion (an extra 10 days) and the $3.2bn Australian Fuel Security Reserve. Their legal form was not checked, and they may need their own program records.
- [P3] Clean energy workforce state items (IEA PAMS 8254, 8259: training towers, the Victorian Clean Energy Workforce initiative) and NSW Tallawarra B in AUS-KURRI-KURRI were not reviewed.
- [P3] The NEIS ledger tags unrelated rows to AUS-DRIVING-THE-NATION: 178 DRIVEN charger rebates, ARENA solar R&D, community batteries and CRC projects. Only the NRMA grant and ARENA "Driving the Nation Program" rows were used as observed use.

## Ids referenced but not in the master list

- Authorities: au_dgr_act_2026.
- Committee: aus46_sen_econ_leg.
- Account: AU-SPAPP-FUEL-SECURITY-ACT-S58.
- Legislation: au-fuel-security-act-2021, au-appropriation-fuel-security-response-act-no-1-2025-26, au-appropriation-fuel-security-response-act-no-2-2025-26 (au-appropriation-act-no-1-2026-27 exists in leg_major).
- Not referenced in rows but relevant: Free TAFE Act 2025, Federal Financial Relations Act 2009, Jobs and Skills Australia Act 2022, and EFIC Amendment (Strategic Reserve) Act 2026 as legislation.

## Verification

Adversarial verifier pass, 2026-12-20 (resumed 2026-12-21). The verifier fetched these primary sources again: Federal Register of Legislation title metadata (api.prod.legislation.gov.au, 29 titles) and full Word texts for 18 Acts and instruments; BP2 October 2022-23 and BP2 2021-22 (PDF); the Budget 2026-27 fuel page; the EFA Strategic Reserve page; the ARENA Driving the Nation page; the Snowy Hydro project page and news listing; the Snowy Hydro Annual Report FY26 (PDF); and NEIS ledger rows by record_id.

**Confirmed (about 40 claims).**
- Act numbers, assent dates and bill ids:
  - NVES No. 34/2024, 2024-05-31, r7182
  - ECD No. 86/2022, 2022-12-12, r6876
  - Fuel Security No. 65/2021, 2021-06-29, r6716
  - EFIC SR No. 21/2026, 2026-04-01, r7472
  - FSR No. 1 and No. 2: Nos 23/24, 2026, 2026-04-01
  - Appropriation (No. 1) 2026-27: No. 54/2026, 2026-06-30
  - DGR Nos 119-121/2026, 2026-12-02, r7559-r7561
  - Free TAFE No. 26/2025, 2025-03-27, r7271
- DGR Proclamation: signed 2026-12-10; ss 3-110 commence 2027-01-01. DGR Act terms: the 20% DSO, regulated periods and export licences from 2028-01-01, the AER as Regulator, and the definitions of Energy Minister and Industry Minister. The Levy Act commences 2028-01-01.
- NVES:
  - s 12 covers RAV entries from 2025-07-01.
  - Under s 17(2), the first reconciliation is on 2028-02-01.
  - s 22 sets limits of 141/210 falling to 58/110.
  - s 52 provides for CER assistance.
  - Under s 93, the review must start before 2026-12-31.
  - Commencement was 2025-01-01.
  - The 2024 and 2026 determinations were made by the Infrastructure Minister; the 2026 determination commences 2027-01-01.
- ECD: s 8A was inserted, applying from 2022-07-01; Sch 1 commenced 2023-01-01; PHEVs were removed from 2025-04-01 with grandfathering; the item 8 review applies.
- Fuel Security Act:
  - s 58 appropriates $2,047m for quarters ending on or before 2030-06-30.
  - The rate cap is 1.8 c/L.
  - Under s 41(1)(b), a commitment period cannot end before 2027-06-30.
- FSSP Rule compilation 2026-03-21: commitment periods can run to 2030-06-30.
- Fuel security Advances to the Finance Minister: $800m, $1,200m and $2,000m.
- EFIC SR amendments:
  - definition of strategic material
  - s 7(1)(dh)
  - s 23BA
  - s 66AA
  - Sch 1 in force from 2026-04-02
- EFA page:
  - April 2026 request
  - 795 ML diesel, 155 ML jet fuel, 19 shipments, 340,000 t urea
- Budget 2026-27: facility of $7.5bn (USD 5bn).
- BP2 amounts:
  - Electric Car Discount: -$410m receipts and -$65m payments
  - Driving the Nation: $275.4m, with $146.1m, $89.5m, $39.8m and $14.0m lines
  - New Energy Apprenticeships: $95.6m
  - New Energy Skills Program: $9.6m
  - Gas: $58.6m, including $38.7m
  - Oil stocks: $50.7m, with the payment marked nfp
- FF(SP) Sch 1AB item 554. No item names Driving the Nation, fuel security or gas supply.
- Gas Market Code: s 29 sets $12/GJ; commenced 2023-07-11.
- ADGSM regs 13GB-13GH; in effect from 2017-07-01.
- All ledger amounts: $43.23m, $83.493m, $28.6m and $29,583,710.20.
- ARENA Driving the Nation focus areas and the 2025-10-15 start date.

**Corrected.**
1. *AUS-GAS-SUPPLY-INTERVENTIONS (material).* The ADGSM end date was wrong. The researcher used the reg 13GH sunset of 2030-01-01 from the 2026-11-30 compilation. Domestic Gas Reservation (Consequential Amendments) Act 2026 Sch 3 item 1 repeals Division 6 on 2028-01-01 (s 2 table item 5). Updated: objective, status_note, history, the 2026 snapshot, provenance, the program_sector_node valid_to (2030-01-01 to 2028-01-01) and the ips note. Added a program_authority row: AUS-GAS-RESERVATION terminates au_adgsm.
2. *AUS-GAS-RESERVATION.* Added the Consequential Act schedules: Sch 2 Pt 2 from 2027-07-01; Sch 3 ADGSM repeal from 2028-01-01. Noted that the Budget 2026-27 announcement gave 2027-07-01 as the start; the enacted dates govern.
3. *AUS-FUEL-SECURITY-FACILITY.* Changed the $7.5bn fiscal_measure from loan_authority to forward_estimate, because it is an announced size, not a statutory authority. **Deleted** three program_appropriations rows ($800m, $1,200m, $2,000m Advances) and the au_finance 'financier' role, because no source links the Advances to this facility. They are kept as context in history and provenance only. Corrected the FSR No. 2 Advance section to s 12(4). Added an au_dcceew coordinator role (from the EFA FAQ, source_checked).
4. *AUS-EV-FBT-EXEMPTION.* The Budget 2026-27 page says the statutory review has reported, and announces a PROPOSED move to a 25% FBT discount for cars over $75,000 from 2027-04-01 and for all eligible cars from 2029-04-01. Recorded as proposed in status_note. Not enacted as far as checked.
5. *AUS-REFINERY-PRODUCTION-PAYMENT.*
   - The 2030-06-30 upper bound now comes from the Rule, not the Act; the Act sets only the 2027-06-30 floor.
   - F2026L00308 was made 2026-03-16, registered and in force 2026-03-20, and automatically repealed 2026-07-02.
   - DCCEEW role rows now take effect from 2022-07-01, not 2021-06-30: the measure sat with DISER in 2021-22.
   - The $3.2bn Fuel Security Reserve is now recorded as proposed.
6. *AUS-KURRI-KURRI.*
   - "Gas testing complete" (2025-08-21) is reworded to the company's words.
   - Annual Report FY26 facts added: gas commissioning completed March 2026; diesel commissioning paused April 2026 and resumed July 2026; commercial availability expected towards the end of 2026 (PDF pp. 6, 48).
   - Shareholder Ministers (Finance; Climate Change and Energy, p. 11) now support the au_finance and au_dcceew rows.
   - The Snowy administrator role, the sector row and the IPS review row are upgraded to source_checked.
   - The program stays ai_extracted and conflict_flagged.
7. *AUS-DRIVING-THE-NATION.* The NRMA grant's ledger program is 'Transforming Public Electric Vehicle Charging', not Driving the Nation; noted. DCCEEW allocator upgraded to source_checked (ledger agency field).
8. *AUS-CLEAN-ENERGY-WORKFORCE.* Solar/Wind ips_mapping_review verdict changed from confirmed to not_reviewed, because the occupation list was not checked.
9. *AUS-NVES.* Snapshot note wording corrected.
10. Ledger fiscal-year labels flagged as approximate (award years).

**Not resolved / residual (for the human reviewer).**
- [P1] Kurri Kurri: the Commonwealth decision and equity remain unsourced. financial_forms: equity and instrument public_equity rest on that.
- [P1] The Part 5 approval or direction behind the Fuel and Fertiliser Security Facility was not found. Funding route unknown.
- [P2] Snowy Hydro estimates committee: fpa_leg (this batch) vs ec_leg (parliament batch's inference for the Snowy Act).
- [P2] Bill referrals (aus47_sen_econ_leg for ECD; aus46_sen_econ_leg for Fuel Security) remain ai_extracted; aph.gov.au not reachable.
- [P2] Proposed EV FBT change and $3.2bn Fuel Security Reserve: check for bills or instruments and decide whether to add separate proposed records.
- [P3] Gas Market Code amendments by Act No. 121, 2026 Sch 2 not read.
- IDs still missing from master: au_dgr_act_2026, aus46_sen_econ_leg, AU-SPAPP-FUEL-SECURITY-ACT-S58, au-fuel-security-act-2021. The two FSR Appropriation Act legislation ids are no longer referenced (rows deleted).

YAML and all CSVs re-parsed. Vocabulary, source ids, program ids, institution ids and snapshot dates all checked with a script; no errors.
