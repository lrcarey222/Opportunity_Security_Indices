# Batch intl_evidence: notes (2026-12-20)

Generator: a scratch Python script outside the repo wrote all files in this folder. The YAML parses with `yaml.safe_load`. The CSVs use the Python csv module (QUOTE_MINIMAL). Every enumerated value, institution id and source id was checked against `config/institutional_atlas/aus/vocab.yml`, the master id list and `sources.csv`.

## What is here

| File | Rows | Content |
|---|---|---|
| international_arrangements.yml | 27 | 10 arrangements that reuse US Atlas ids (USAU-M2, USAU-M3, USAU-M7, CCRM-M1, CSOL-M1, IA-IPEF-SUPPLY-CHAIN, QUAD-M3, QUAD-M6, QUAD-M7, plus **CCRM-M4** for the G7 Critical Minerals Action Plan, which is the US Atlas id for the same arrangement) and 17 new AUS-ARR-* records |
| arrangement_institution.csv | 49 | Australian institutions' roles (lead / participant / financier) |
| program_evidence.csv | 5 | AUS-CEFC (3), AUS-FIRB-SCREENING (2) |
| institution_evidence.csv | 5 | au_cefc (3), au_firb (2) |
| sources.csv | 27 | 21 external sources (one of them a placeholder for web-search leads) and 6 repository sources |

New arrangement ids:
- AUS-ARR-EU-CRITMIN: bilateral_mechanism_id is EU-CRM-AUS-2024.
- AUS-ARR-GBR-CRITMIN
- AUS-ARR-KOR-CLEANTECH-CRITMIN
- AUS-ARR-KOR-EFA-KEXIM
- AUS-ARR-IND-CMIP
- AUS-ARR-IND-REP
- AUS-ARR-JPN-CRITMIN
- AUS-ARR-JPN-STRATFIN-MOC
- AUS-ARR-JPN-ECONSEC
- AUS-ARR-JPN-DECARB-TECH
- AUS-ARR-DEU-HYDROGEN (Hydrogen Accord and HyGATE)
- AUS-ARR-SGP-GEA
- AUS-ARR-AUKUS-NNPA (treaty)
- AUS-ARR-AUKUS (Pillars I and II)
- AUS-ARR-AIFFP
- AUS-ARR-SEAIFF
- AUS-ARR-IDN-EV

Field conventions:
- Schema conventions follow the US file. `partners` leaves out AUS and includes USA.
- `external_refs` holds repository agreement ids. US-CRM-AUS-2025 is on USAU-M2 and QUAD-CRM-2026 is on QUAD-M7.
- AIFFP and SEAIFF are Australian facilities that finance foreign projects, not negotiated agreements. They are recorded as `legal_form: statutory_program` with partner groups ("Pacific Island Forum countries", "ASEAN members", TLS). Their program records (AUS-AIFFP, AUS-SEA-IFF) belong to another batch.

## Sources fetched (primary or official) and verification

**source_checked:**
- USAU-M3: PM joint statement. It confirms DCCEEW leads the forum and DISR co-leads the critical minerals taskforce, each with the US NSC.
- CSOL-M1: business.gov.au. DCCEEW is the policy department and DISR's Business Grants Hub delivers the program.
- QUAD-M3: EXIM joint statement. EFA signed through its Chief Risk Officer.
- CCRM-M4: the Prime Minister of Canada's statement says the leaders of Australia, India and Korea endorsed the plan.
- AUS-ARR-EU-CRITMIN: Commission IP/24/2904. Signed by King and Farrell, with a roadmap due within six months.
- AUS-ARR-JPN-STRATFIN-MOC: MoC text from Japan's Ministry of Finance (encrypted PDF read with pdftotext). Finance and DFAT represent Australia. EFA, ARENA, AIFFP and NRFC are listed as strategic financing agencies. The MoC is linked to EFA's National Interest Account, is non-binding, and can be ended on six months' notice.
- AUS-ARR-DEU-HYDROGEN: ARENA release of 27 Jan 2023 with the HyGATE amounts and four projects.
- AUS-ARR-AUKUS-NNPA: UK Treaty Series No. 36 (2026). Signed 5 Aug 2024, in force 17 Jan 2025 until 31 Dec 2075, supersedes ENNPIA.
- AUS-ARR-SEAIFF: PM release of 5 Mar 2024 and EFA release of 3 Dec 2024 (FAST-P equity of A$75m).

**Partly checked, kept ai_extracted:**
- USAU-M2: PM release checked (US$200m concessional equity in Alcoa-Sojitz gallium with offtake; US$100m equity in Arafura Nolans; Response Group). The framework text and EFA's delivery role were not checked.
- AUS-ARR-KOR-CLEANTECH-CRITMIN: the PM Transcripts release confirms the A$50m initial commitment, Korea's match "subject to domestic processes" and the up-to-A$100m aim. The agencies are inferred.
- AUS-ARR-IND-CMIP: the GA-GSI MoU was checked. The KABIL MoU (pib.gov.in returned 403) was not.
- AUS-ARR-IND-REP: PM releases checked; the lead agency is inferred.
- AUS-ARR-SGP-GEA: PM release checked (A$19.6m over four years); the legal form is unknown.
- AUS-ARR-IDN-EV: embassy release on the 2nd Senior Officials Meeting (19 May 2026), co-chaired by DISR.
- AUS-ARR-JPN-CRITMIN: the 2026 joint statement was read only in the worldjpn academic reproduction.

**Not reachable (HTTP 403, 404, DNS failure or timeout):**
- industry.gov.au and minister.industry.gov.au
- dfat.gov.au, including the SAGEA text and the AIFFP page
- aiffp.gov.au
- pib.gov.in
- minister.dcceew.gov.au
- asa.gov.au
- anao.gov.au (403 to WebFetch, curl timeout)
- the arena.gov.au HyGATE funding page (404)
- the EFA Strategic Reserve page (404)

**Lead-only facts:** source `au_websearch_leads_2026_12_20` marks facts that come only from web-search summaries:
- the UK Joint Statement of Intent details;
- the SAGEA signatories;
- the Indonesia MoU signing in July 2023;
- the Geelong treaty date;
- the 2024 amendment to the Defence Trade Controls Act (DTCA) for AUKUS licence-free trade, which is from general knowledge and not sourced in this session.

Conflicts flagged:
- USAU-M2 signing date. The PM release is dated 21 Oct 2025 (Australian time) and the US Atlas has 2025-10-21. The repository agreement row and the brief give 2025-10-20 (the Washington signing day). This file records 2025-10-20 and keeps both dates in the limitations.
- AUS-ARR-SEAIFF FAST-P amount: A$75m (EFA) against A$77m (DFAT, from search summaries). The EFA figure is kept.

## Part B: Evidence Base links (what was linked and why)

Linked: only findings or cases where an Australian institution or program is a named case, or where Australia is one unit of the treated sample.
- **geddes2018multiple-f4** (CEFC policy case pc1) goes to AUS-CEFC and au_cefc, theme program_implementation. It is an interview-based mismatch finding: CEFC debt did not address technology or revenue risk, and the CEFC later introduced equity.
- **geddes2018multiple-f1** goes to AUS-CEFC and au_cefc, theme administrative_capacity. It is pooled across three banks; the Evidence Base attaches it to the GIB case pc2.
- **INST-043** (green investment banks: KfW, GIB, CEFC) goes to AUS-CEFC and au_cefc.
- **eichenauer2024mild-f1 and -f3** go to AUS-FIRB-SCREENING and au_firb, classed causal_research. They are pooled 43-country estimates with no Australia-specific estimate, and the paper is a working paper.

Considered but not linked (reviewers may disagree):
- geddes2018multiple-f2, -f3 and -f5 are about KfW and the GIB, not the CEFC.
- deleidi2020neither has Australia in a 17-country panel for 2004-2014. The public-investment series is pooled, and the CEFC only began investing in 2013. Linking it would imply CEFC-specific evidence. The US Atlas did not link it to LPO either.
- brander2015effects has Australia in a 25-country government-VC sample, but no master program is a government VC program.
- lewis2007fostering lists Australia as one of 12 countries; no finding is specific to Australian policy.
- brown2018simulating models Mount Weld (Lynas) as a follower to Chinese rare-earth policy. It is about the market, not an Australian program.
- mancheri2019effect-f1 covers mine openings in Australia after the 2010-11 price spike. It is market context, not program evidence. Australia's third-party status in the WTO rare-earths dispute (DS431) was not checked.
- gao2025defense-f5 says DPA Title III domestic-source eligibility includes Australian firms; 5 of at least 182 recipients were foreign, all Canadian. This is US program evidence, and it may be worth a note on AUS-ARR-AUKUS.
- crosignani2026securing finds no friendshoring gain to allied Asia including Australia. It is US export-control evidence.

There are no Australian audit or ANAO studies in the Evidence Base.

## Candidate evidence (NOT in the Evidence Base; do not add to the evidence crosswalks)

ANAO performance audits found in search-engine results only, because anao.gov.au was unreachable. Check report numbers and years on anao.gov.au before use:
- Auditor-General Report No. 49 2024-25, *Design and Establishment of the National Reconstruction Fund Corporation*. The snippet says design was largely effective and establishment partly effective. Relevant to au_nrfc and AUS-NRFC.
- Report No. 26 2020-21 (pdf named 2020-21_26a), *Investments by the Clean Energy Finance Corporation*. Relevant to au_cefc and AUS-CEFC.
- *Grant Program Management by the Australian Renewable Energy Agency*. A search summary gave the number as No. 29 2020-21, which is unconfirmed. Relevant to au_arena and AUS-ARENA-RDD.
- Report No. 24 2023-24, *Clean Energy Regulator* (ACCU issuing, compliance and contracting). Relevant to au_cer; indirectly to AUS-SAFEGUARD-MECHANISM through ACCUs.
- Report No. 14 2016-17, *Abatement Crediting and Purchasing under the Emissions Reduction Fund*. A listing page also shows "39 of 2022-23", which conflicts. Relevant to au_cer.
- Report No. 33 2021-22, *Snowy 2.0 Governance of Early Implementation*, and Report No. 39 2025-26, *Delivery of Snowy 2.0* (published 18 Jun 2026). Relevant to au_snowy and AUS-SNOWY-2-EQUITY.
- Report No. 35 2019-20 also came up in the search; its subject was not identified.
- The search also mentioned an audit of funding under the Supporting Reliable Energy Infrastructure program.
- No audits were found on: the Safeguard Mechanism, Powering the Regions, Export Finance Australia, the Modern Manufacturing Initiative or the Critical Minerals programs.

## Open questions for a human reviewer

1. **(P1)** USAU-M2: which Australian vehicles deliver the US$200m gallium equity and the US$100m Arafura equity (EFA National Interest Account, the Critical Minerals Facility, or the Strategic Reserve)? What does the framework text say, and what is its legal status (repository quote: non-binding)? Settle the signing date (20 Oct Washington vs 21 Oct AEDT).
2. **(P1)** IA-IPEF-SUPPLY-CHAIN: when did the Supply Chain Agreement enter into force for Australia (treaty action, JSCOT report), and who is Australia's Supply Chain Council representative? Is legal_form `executive_agreement` right for the Australian side, or should it be `treaty`?
3. **(P1)** AUS-ARR-AIFFP: launch date, grant and loan ceilings, and the legal basis of EFA's role (EFIC Act Part 5 National Interest Account or other). Every field beyond the MoC listing is unchecked.
4. **(P1)** AUS-ARR-AUKUS: the leaders' statement, the Pillar I industrial-base contribution amounts (repository row USAU-21), and the 2024 Defence Trade Controls Act amendment (Act number, assent, licence-free environment). Confirm the Geelong treaty date (19 Dec 2025).
5. **(P2)** AUS-ARR-SGP-GEA: the legal form (treaty-status or not) and the date it took effect. The DFAT text (singapore-australia-gea-official-text-signed.pdf) returned 403.
6. **(P2)** AUS-ARR-EU-CRITMIN: was the six-month roadmap adopted? Is there an Australia-EU working group, and who leads it?
7. **(P2)** AUS-ARR-GBR-CRITMIN and AUS-ARR-IDN-EV: check the statement and MoU texts (signatories, dates) on industry.gov.au.
8. **(P2)** AUS-ARR-KOR-CLEANTECH-CRITMIN: did Korea match the A$50m, and what has been spent? Does the Critical Minerals Working Group still meet? Confirm the 2023 EFA-KEXIM MoU date (only a secondary source; recorded as 2023-09).
9. **(P2)** AUS-ARR-IND-CMIP: the 2022 KABIL MoU text and amounts (repository: about US$6m, 50:50) and the 2023 target list.
10. **(P2)** Australian lead agencies are inferred for USAU-M7, CCRM-M1, QUAD-M6, QUAD-M7, AUS-ARR-IND-REP, AUS-ARR-JPN-ECONSEC and AUS-ARR-JPN-DECARB-TECH.
11. **(P2)** Evidence links: do reviewers accept the pooled eichenauer findings for AUS-FIRB-SCREENING? Is Australia in the coded screening sample, and does it contribute variation?
12. **(P3)** CSOL-M1: the FF(SP) Regulations Schedule 1AB item for the Diversification Program, and the Round 1 awards (repository: A$24.3m to 12 projects).
13. **(P3)** AUS-ARR-DEU-HYDROGEN: the Accord's signing instrument and date (only "announced June 2021"), and other strands such as the H2Global joint window.
14. **(P3)** Merge note: CCRM-M4 is reused from the US Atlas but is not in the batch master list. Confirm the merger accepts it.

## Verification

Adversarial verifier pass, 2026-12-20/21. All edits were made in place in this folder. The YAML was re-dumped with `yaml.safe_dump` and the header comment kept. YAML and CSVs re-parse, every source_id resolves, and arrangement_institution rows match `institution_ids`.

### Primary sources re-fetched (all confirmed unless noted)
- **USAU-M2** PM release (dated Tue 21 Oct 2025, "signed today"): US$1bn each, US$8.5bn pipeline over six months, up to US$200m concessional equity for gallium with offtake, US$100m equity in Arafura, and Response Group leads. No Australian agency or vehicle is named, so the EFA row stays ai_extracted. The date conflict stays flagged.
- **USAU-M3** compact: DCCEEW leads the forum, DISR the taskforce, and an action plan is due by end-2023.
- **QUAD-M3** EXIM release: 23 Apr 2024, Oslo; EFA signed through its Chief Risk Officer (Manny Arabatzis); annual meeting of agency heads.
- **CCRM-M4** PM Canada: the endorsement sentence on Australia, India and Korea.
- **AUS-ARR-EU-CRITMIN** IP/24/2904: signed by King and Farrell (EU side: Dombrovskis and Breton), three areas, roadmap within six months.
- **CSOL-M1** business.gov.au: DCCEEW policy lead, DISR/Business Grants Hub delivery, A$100k-2.5m grants, up to 95% of eligible expenditure, closed 10 Feb 2025. The A$50m commitment and the round of up to A$25m are stated in the information-session transcript on the page. Status note updated.
- **AUS-ARR-JPN-STRATFIN-MOC** MoF PDF (pdftotext): participants, footnote-1 agencies, the National Interest Account administered by EFA, non-binding, six months' notice, signed at the Australian Embassy, Tokyo on 2 Oct 2026. The preamble cites the Joint Declaration on Economic Security Cooperation.
- **AUS-ARR-AUKUS-NNPA** UK TS No. 36 (2026): Washington, 5 Aug 2024; in force 17 Jan 2025; supersedes ENNPIA (in force 8 Feb 2022); in force until 31 Dec 2075.
- **AUS-ARR-DEU-HYDROGEN** ARENA release, 27 Jan 2023: HyGATE opened Mar 2022; A$50m and EUR 50m committed; four projects with the stated amounts; Accord announced June 2021.
- **AUS-ARR-SEAIFF**: PM release, 5 Mar 2024 (A$2bn, managed by EFA, loans/guarantees/equity/insurance) and EFA release, 3 Dec 2024 (A$75m / US$50m equity in FAST-P; ministers Farrell and Wong). Neither page mentions the National Interest Account.
- **AUS-ARR-KOR-CLEANTECH-CRITMIN** PM Transcripts, 13 Dec 2021: A$50m, Korea to match subject to domestic processes, up to A$100m, three focus areas. No agencies named.
- **AUS-ARR-SGP-GEA** PM release, 18 Oct 2022: A$19.6m over four years, three areas. Signatories, place and legal status are not stated, so it stays ai_extracted.
- **AUS-ARR-IND-REP / IND-CMIP**: Rio release, 20 Nov 2024 (2,000 technicians); 9 Jul 2026 release (refreshed GA-GSI MoU; no KABIL); joint statement paras 11 and 13 (no KABIL or GA-GSI in the joint statement itself).
- **AUS-ARR-JPN-CRITMIN** 2026 statement (World and Japan reproduction of the MOFA text): six projects, up to A$1.3bn, about A$370m from JOGMEC, Strategic Reserve information sharing.
- **AUS-ARR-IDN-EV** Embassy MR26_030: second SOM on 19 May 2026, co-chaired by Coordinating Ministry for Economic Affairs and DISR ISNS Division.

### Corrections made
1. **AUS-ARR-IDN-EV signing date was wrong.** The draft had 2023-07, "following the July 2023 leaders' meeting" (search lead). Embassy release MR24_070 (fetched) says the MoU was signed in 2023 by Ed Husic and Erick Thohir (Acting Coordinating Minister for Maritime and Investment Affairs). ASEAN Briefing (secondary) gives Jakarta, 23 Nov 2023. signed_date and effective_date are now 2023-11-23. foreign_counterparts now separates the 2023 signatory ministry from the 2026 co-chair ministry. The first SOM (Canberra, 9 Aug 2024) was added. The record stays ai_extracted because the exact day comes from a secondary source.
2. **AUS-ARR-KOR-EFA-KEXIM upgraded to source_checked.** EFA release of 7 Sep 2023 (fetched): MoU signed by John Hopkins and Hee-Sung Yoon, covering supply chain resilience, critical minerals and renewable energy. The draft's "co-financing of critical minerals projects" framing and the `batteries` sector were not supported and were removed. The arrangement row was upgraded too.
3. **AUS-ARR-GBR-CRITMIN.** The GOV.UK release (fetched) confirms 4 Apr 2023, Perth, King (Minister for Resources) and Trevelyan (Minister for the Indo-Pacific). au_disr was added as lead (source_checked). au_disr_cmo was moved from lead to participant (ai_extracted): its working-group role comes only from search summaries. The record stays ai_extracted.
4. **AUS-ARR-JPN-CRITMIN.** The 2022 partnership was confirmed on the PM release of 22 Oct 2022: signed by King and METI Vice-Minister Hirohide Hirai during PM Kishida's visit. That release was added as a source and the DISR row upgraded to source_checked. Project names were corrected to "Tivan Speewah fluorite" and "RZ Resources Copi mineral sands". The record stays ai_extracted because the 2026 text is a reproduction.
5. **AUS-ARR-AUKUS.** The "general knowledge" DTCA claim was replaced with sourced facts. Defence Trade Controls Amendment Act 2024 is **No. 21, 2024** (register id C2024A00021, register date 8 Apr 2024). Compilation C2024C00355 applies from 1 Sep 2024 (FRL version list). The Geelong Treaty (Nuclear-Powered Submarine Partnership and Collaboration Agreement) was done at Geelong on 26 Jul 2025 and entered into force on 19 Dec 2025 (UK TS No. 7 (2026) cover page, fetched). The web-search lead source was removed from this record, and the au_defence_dec row was re-sourced to FRL (role still inferred). The record stays ai_extracted: leaders' statement and Pillar I amounts not checked.
6. **AUS-ARR-AIFFP.** EFA release, 1 Jul 2019 (fetched): the A$2bn facility opened for Pacific island countries and Timor-Leste, and EFA received A$1bn of extra callable capital and new powers to finance overseas infrastructure. The record and EFA row stay ai_extracted because EFA's loan role and its legal basis are not checked.
7. **IA-IPEF-SUPPLY-CHAIN.** Leads were added to status_note only: ratified 12 Sep 2024 after JSCOT review; Australian signature reported as 16 Nov 2023 against 14 Nov 2023 in the US record. dfat.gov.au, aph.gov.au and the NZ MFAT treaty database could not be reached. legal_form was **not** changed.
8. **Count discrepancy in the researcher summary.** The summary said 24 of 49 arrangement_institution rows were source_checked; the file had 19. After verification there are 50 rows and 22 are source_checked. Arrangements: 10 of 27 are source_checked (KOR-EFA-KEXIM added).

Nothing was deleted: no record was found to be invented.

### Checks that passed
- All `institution_ids` are in the master list.
- `international_functions` values, sector ids (`sectors.csv`), source_types, verification statuses, evidence classes and themes are all in the vocabulary.
- Evidence refs geddes2018multiple-f1/-f4, eichenauer2024mild-f1/-f3 and INST-043 exist with the quoted statuses (draft_extraction; source_checked).
- eichenauer2024mild lists AUS in its `countries` field.

### Residual items for reviewers
- **P1** IPEF: Australian entry-into-force date, Australian signature date (14 vs 16 Nov 2023), and whether legal_form should be `treaty` for Australia.
- **P1** USAU-M2: which vehicle delivers the gallium and Arafura equity.
- **P1** AIFFP: EFA's loan role and its legal basis.
- **P2** QUAD-M7: status `signed` matches the US Atlas, but repository row QUAD-M7 records `announced` and the framework uses "intend". Consider `announced`.
- **P2** AUS-ARR-SEAIFF and AUS-ARR-AIFFP: `legal_form: statutory_program`. Neither facility has a facility-specific statute; the EFIC Act link is unverified.
- **P2** AUS-ARR-JPN-CRITMIN: legal_form `joint_statement` vs a signed non-binding partnership (mou-type).
- **P3** CCRM-M1, AUS-ARR-IND-CMIP, AUS-ARR-JPN-CRITMIN carry `history`, and AUS-ARR-AUKUS-NNPA carries `valid_from`/`valid_to`. The US arrangement schema has none of these fields. ia_compile does not reject extra fields, but the merger should decide whether to keep them.
- **P3** CCRM-M4 is reused from the US Atlas, outside the master list. It is the same arrangement.
- Not re-fetched (repository-only, ai_extracted, unchanged): USAU-M7, CCRM-M1, QUAD-M6, QUAD-M7, JPN-ECONSEC, JPN-DECARB-TECH.
