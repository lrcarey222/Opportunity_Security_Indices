# Batch inst_energy: institutions for climate, energy, market bodies and nuclear

As of 2026-12-20. Files: `institutions.yml` (17 records), `institution_authority.csv` (38 rows) and `sources.csv` (30 sources).
All files are UTF-8 and were checked by loading them with `yaml.safe_load` and the `csv` module. Every enumerated field was checked against `config/institutional_atlas/aus/vocab.yml`.

## What I did

- **Commonwealth Acts.** Read the latest compilations of these Acts from legislation.gov.au, using the epub text behind each `latest/text` page:
  - CEFC Act
  - ARENA Act
  - CER Act
  - CCA Act
  - Climate Change Act 2022
  - Australian Energy Market Act 2004
  - Snowy Hydro Corporatisation Act 1997
  - OEI Act 2021
  - ANSTO Act
  - ARPANS Act
  - ANNPS Act 2024
  - Competition and Consumer Act 2010, Part IIIAA

  I also read the AAOs of 1 June 2022 and 13 May 2025 (as amended 1 July 2025), and the order establishing the Australian Submarine Agency (ASA) under Public Service Act s 65.
- **South Australian laws.** Read the authorised PDFs of the AEMC Establishment Act 2004 (SA) and of the National Electricity (South Australia) Act 1996, including the NEL Schedule.
- **Agency documents.** Read these documents:
  - the AEMO Constitution (2 July 2021)
  - AEMO's notice of 12 Aug 2024 delegating its CIS WEM functions to ASL
  - the NSW Government page on ASL tenders
  - the CEFC Annual Report 2025-26 (PDF and web summary)
  - the ARENA Annual Report 2025-26
  - the Snowy Hydro Annual Report FY26
  - the CER About page
  - the federation.gov.au page on Ministerial Councils
- **Financial positions.** Recorded these:
  - **ARENA:** the full s 64(1) special-appropriation schedule for 2025-26 to 2036-37, the $3.98bn cap on amounts prescribable by regulation, and these AR 2025-26 figures (p. 45): cash, undrawn 2025-26 s 64 funding, future s 64 funding, contracted commitments, and approved but uncontracted amounts.
  - **CEFC:** the s 46 credits ($10bn and $11.5bn), $33.15bn of appropriations credited in total, the $33.15bn drawing rights, $7.79bn of net equity drawn, $27.1bn of lifetime commitments and $9.1bn of commitments in 2025-26. Also the Rewiring the Nation Fund (RTNF) figure of $19.65bn appropriated to the Special Account and the capacities of the General Portfolio and specialised funds.
  - **Snowy Hydro:** issued ordinary capital of $5,396.1m (of which $975m was issued to the Commonwealth in FY26) and preference shares of $1,400m.

  None of these measures are added together.

## Could not fetch

The following returned 403 or timed out, using both curl and WebFetch:

- aemo.com.au pages (only the Constitution PDF and the WEM notice loaded)
- asl.org.au
- aemc.gov.au
- aer.gov.au
- aeic.gov.au (including its annual report)
- energy.gov.au (ECMC page)
- dcceew.gov.au (CIS pages)
- climatechangeauthority.gov.au
- arpansa.gov.au
- asa.gov.au
- annpsr.gov.au
- nopsema.gov.au
- directory.gov.au
- legislation.nsw.gov.au (Electricity Infrastructure Investment Act 2020)

Transparency-portal pages are rendered by JavaScript and were not read.

## Open questions for a human reviewer

1. **(Priority 1) ASL name and ownership.** Search summaries say AEMO Services Limited was renamed **AusEnergy Services Limited**, and that AEMO and the NSW Government are both members. Neither point was confirmed from a fetched source. Should `au_asl` be renamed, and is `intergovernmental_body` the right type? The vocabulary has no type for a company limited by guarantee that is not Commonwealth-owned.
2. **(Priority 1) Who delivers CIS tenders now.** Search results point to a DCCEEW page on "changes to future tender process" (2025) and a consultation on a "proposed NEL amendment to allow AEMO to administer the CIS". Is ASL still the tender delivery partner for NEM CIS tenders? Has the legal basis of the CIS changed? This affects `au_cis_authority`, which another batch owns.
3. **(Priority 1) AEIC basis.** No statute or instrument was found on the Register. The record is `ai_extracted` from search summaries: established in 2015 as National Wind Farm Commissioner, renamed and expanded on 2021-03-26, Tony Mahar Commissioner from Dec 2024. Please confirm the parent department, the instrument of appointment and any remit changes in 2025-26.
4. **(Priority 2) ECMC and the MCE.** The NEL and AEMO Constitution give roles to the "MCE" or "Ministerial Council on Energy". That the ECMC is the body now acting in that capacity is inferred. The ECMC terms of reference and membership, including New Zealand's status, were not read.
5. **(Priority 2) Missing account id.** `AU-SPAPP-ARENA` is used as the `account_id` for ARENA's s 64 special appropriation. It must be matched to, or created by, the accounts batch.
6. **(Priority 2) Missing institution and authority ids.** No authority id exists for the ASA establishment order (Public Service Act s 65 Executive Agency order, C2023G00621), so `mandate_authority_ids` for `au_asa` is empty. NOPSEMA, which acts as the Offshore Infrastructure Regulator, is not in the master list.
7. **(Priority 2) CEFC funding sources.** RTNF and Household Energy Upgrades Fund money was credited under s 46(2). The Appropriation Act items behind those credits were not identified. CEFC also reports that $0.65bn appropriated in 2024-25 for the RTNF is not yet reflected in the Investment Mandate.
8. **(Priority 2) Stale compilations.** The latest compilations served for some Acts are old: CEFC Act 2023, Snowy Act 2014, ANSTO Act 2017 and CCA Act 2022. Please check for uncompiled amendments.
9. **(Priority 3) Snowy Hydro equity.** Budget-announced Commonwealth equity commitments to Snowy 2.0 were not checked, and the holder of the $1.4bn preference shares is not stated in the passage read. The 2018 Commonwealth buy-out of the NSW and Victorian shares is not recorded.
10. **(Priority 3) CER and the NVES Act.** The CER Act's definition of climate change law lists the NVES Act. Does the CER have any NVES function? The IPS record attributes NVES to DITRDCA.
11. **(Priority 3) Missing details.** Staff, budgets and appropriations were not recorded for DCCEEW, CER, CCA, AER, AEMC, ARPANSA, ASA, ANNPSR or OIR. ARENA's non-ongoing headcount for 2025-26 could not be read reliably from the PDF table.

## Verification

The adversarial verifier ran on 2026-12-21 and re-fetched the primary sources independently. Acts were read from the Federal Register of Legislation API: the `/v1/titles` and `/v1/versions` metadata, and the epub of the latest compilation of each Act.

### Confirmed (about 60 claims)

**Commonwealth Acts.** For each Act below, the Act number, Royal Assent date and commencement in the institutions.yml status notes match the endnotes:

- CEFC Act: No. 104, 2012; assent 22 Jul 2012; ss 3-82 commenced 3 Aug 2012
- ARENA Act: No. 151, 2011; assent 4 Dec 2011; commenced 1 Jul 2012
- CER Act: No. 163, 2011; ss 3-57 commenced 2 Apr 2012
- CCA Act: No. 143, 2011; ss 3 and 10-60 commenced 1 Jul 2012
- Australian Energy Market Act: No. 99, 2004; assent 30 Jun 2004
- Snowy Act: No. 176, 1997; assent 21 Nov 1997
- OEI Act: No. 120, 2021; assent 2 Dec 2021; commenced 2 Jun 2022
- ANSTO Act: No. 3, 1987; assent 13 Mar 1987; commenced 27 Apr 1987
- ARPANS Act: No. 133, 1998; assent 24 Dec 1998; commenced 5 Feb 1999
- ANNPS Act: No. 91, 2024; assent 24 Oct 2024; commenced 1 Nov 2025
- FMIA (Omnibus Amendments No. 1) Act 2024: No. 120, 2024; Sch 2 commenced 11 Dec 2024

**Sections re-read verbatim:**

- **CEFC Act:** ss 15, 46(1)(a)-(ea) and (2), 47, 58(3), 62, 64 and 65.
- **ARENA Act:** ss 8, 12, 29, the s 64(1) table (all 12 amounts), s 64(3) ($3.98bn cap) and ss 65-66.
- **CER Act:** ss 4 (climate change law, paras (ia), (j), (k) and (na)), 11, 12, 17, 18 and 41.
- **CCA Act:** ss 11, 17, 18(5), 41 and 59.
- **Climate Change Act 2022:** ss 14(1A), (3A), (6) and (7), and s 15.
- **OEI Act:** ss 175-177 and 182.
- **ANSTO Act:** ss 4 and 9.
- **ARPANS Act:** ss 10 and 14A.
- **ANNPS Act:** ss 100-102, 104 and 109. The Regulations F2025L01226 were made 2 Oct 2025.
- **Competition and Consumer Act 2010:** ss 44AAC, 44AE(1A) and (3), 44AG, 44AH and 44AI. Compilation No. 168 (C2026C00486) is current.
- **Snowy Act:** ss 7-10 and Sch 1 cl 9.
- **AEM Act:** headings of ss 9, 10, 11C, 11D, 11V and 11W.

**Other instruments and legal documents:**

- **AAOs.** AAO 13 May 2025 (compiled register id C2025Q00005), Part 3 matters and legislation list. The AAO of 1 June 2022 commenced on 1 July 2022.
- **ASA establishment order (C2023G00621).** Read in full: dated 27 Apr 2023, commencing 1 Jul 2023, functions as recorded.
- **AEMC Establishment Act (SA).** Version 15.4.2021: ss 5, 9 and 12, and the legislative history (Act 24 of 2004, commenced 22.7.2004).
- **NEL.** Version 18.12.2025: the MCE definition and s 49. AEMO is NEMMCO renamed, without a change of corporate identity.
- **AEMO Constitution.** Version of 2 Jul 2021: arts 4.9, 6.11, 7.1 and 7.3.
- **WEM CIS delegation notice.** Dated 12 Aug 2024.

**Annual reports:**

- **CEFC AR 2025-26:**
  - Note 4.1 figures: $33.15bn credited in total; $2,000m, $930m and $650m credited in 2024-25; closing net equity drawn of $7,791m; $150m drawn and $450m returned in 2025-26.
  - Figure 18: RTNF $19.65bn.
  - The note that $0.65bn has not yet been reflected in the Investment Mandate.
  - $27.1bn lifetime commitments, $9.1bn in 2025-26, 181 employees, drawing rights of $33.15bn, and the CEO handover to Paul McCartney (September 2026).
  - The CEFC web capital-capacity table and the $3.8bn Marinus Link commitment.
- **ARENA AR 2025-26:**
  - p. 45 figures: $618.6m cash, $666.2m of undrawn s 64 funding, $7.5bn of future s 64 funding, $16.3m of liabilities, $2.5bn contracted and $0.8bn approved but uncontracted. No s 64 funding was drawn.
  - Table 6: 113 ongoing employees, with 96 staff converted.
  - Marianna O'Gorman Chair from 18 Jul 2026.
- **Snowy Hydro AR FY26:**
  - Note 17 issued capital: $5,396.1m, with $975m and $1,625m issued.
  - Note 18 preference shares: $1,400m.
  - The Shareholder Ministers, and directors appointed by them.
- **Websites.** The ARENA About page (850 projects, $5bn), the CER About page and scheme menu (last updated 16 Nov 2026), and federation.gov.au (an Energy and Climate Change council with a reporting line to National Cabinet).
- **Stale-compilation question (Q8): resolved.** The Register API reports `hasUnincorporatedAmendments=false` and `hasCommencedUnincorporatedAmendments=false` for the latest compilations of the CEFC, Snowy, ANSTO, CCA and AEM Acts. These compilations are therefore current.

### Corrected

1. **`au_asl` name.**
   - The ABN Lookup historical details show the entity name changed from AEMO SERVICES LIMITED to AUSENERGY SERVICES LIMITED on 11 Jul 2025, and the NSW page says "ASL (formerly AEMO Services)". Q1 is resolved for the name.
   - `name` is now AusEnergy Services Limited, with `former_names` AEMO Services Limited, `valid_to` 2025-07-11.
   - New source `au_abr_asl`. References in au_dcceew, au_aemo and the crosswalk were updated.
2. **`au_asl` parent.** `parent_id` changed from au_aemo to null. The subsidiary claim, and AEMO/NSW membership, rest only on search summaries. Ownership remains open (P1).
3. **`au_asl` Tender Round 10.** It seeks "an indicative 2.5 GW of generation projects", not "firming capacity".
4. **`au_arena` budget_resources.**
   - `account_id` changed from AU-SPAPP-ARENA to **AU-SPAPP-ARENA-ACT**, the id the accounts_budget batch created. Q5 is resolved.
   - `fiscal_measure` changed from `authorized` to `appropriated`. ARENA Act s 66 is a standing special appropriation of the CRF, capped by the s 64 yearly amount; it is not an authorisation of later appropriations.
   - The record still says the money was not drawn in 2025-26.
5. **`au_cca`.** NDC advice under Climate Change Act s 15 is given only "if requested to do so by the Minister". The wording is corrected.
6. **`au_aemo` former name** corrected to "National Electricity Market Management Company Limited".
7. **`au_snowy` issued capital.** The label "held by the Commonwealth" was removed from the Note 17 measure, because Note 17 does not say who holds the shares. The Directors' report attribution of the $975m issue to the Commonwealth is kept in the note.
8. **institution_authority au_aemo / au_cis_authority.** `relation` changed from `administrator` to `delegated_implementer`. WEM Rules cl 1.64 gives AEMO a function to assist CIS implementation in the WEM; it does not administer the Commonwealth CIS legal basis.
9. **institution_authority au_dcceew / au_cis_authority.** A limitation was added. AAO 2025 Part 11 assigns the Industry Research and Development Act 1986, under s 33 of which the CIS program is prescribed, to the Industry portfolio. The AAO therefore does not evidence DCCEEW's CIS role, which stays an ai_extracted inference.
10. **sources.csv.** The NSW ASL URL is updated to the redirect target. The AAO compiled register id and the API method are noted.

### Not changed but still open

- **AEIC.** aeic.gov.au still returns 403. The record stays `ai_extracted`; `parent_id` au_dcceew is an inference (P1).
- **ECMC as the MCE.** That the ECMC is the body acting as the MCE is still an inference (P2). The NEL definition of the MCE was confirmed.
- **NEM CIS tender delivery.** Whether ASL still delivers NEM CIS tenders, and whether a NEL amendment moves CIS administration to AEMO, remain unverified (P1; dcceew.gov.au timed out).
- **Geography labels.** Some records use 'Australia (Commonwealth and states, intergovernmental)' or 'Australia (Commonwealth and New South Wales)'. These are outside the three labels in the brief, so the merge step should decide whether to normalise them (P3).
- **Records deleted:** none. No invented records or rows were found.
- **Checks re-run:** YAML and CSV were reloaded. All enumerated values were checked against `vocab.yml`, and all institution, authority and source ids against the master list and sources.csv.
