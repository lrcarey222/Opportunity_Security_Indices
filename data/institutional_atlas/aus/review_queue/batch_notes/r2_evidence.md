# r2_evidence: Evidence Base links for the Australian Atlas (staging notes, 2026-12-20)

## What this batch adds

- `program_evidence.csv`: 42 new rows across 11 programs: AUS-RDTI, AUS-CEFC, AUS-NRFC, AUS-EFA-NATIONAL-INTEREST,
  AUS-HYDROGEN-PTI, AUS-CRITICAL-MINERALS-PTI, AUS-CIS, AUS-ADCVD-SILICON-METAL, AUS-ADCVD-CABLES, AUS-FIRB-SCREENING
  and AUS-CRITICAL-MINERALS-RESERVE.
- `institution_evidence.csv`: 18 new rows for au_cefc, au_nrfc, au_efa, au_firb, au_adc and au_ato.
- `sources.csv`: header only. Every row cites the existing `evidence_base` source (canonical sources.csv).
- No registry YAML records. No existing (id, evidence_ref_type, evidence_ref) triple is repeated: the script checked
  against canonical program_evidence.csv and institution_evidence.csv.

Every row is `ai_extracted`. No Evidence Base study was re-read against its original PDF in this session. Each row's
limitations repeats the Evidence Base finding status (draft_extraction or source_checked by the AI second pass).

### Kind (a) vs kind (b)

- **Kind (a), about Australia.** The Evidence Base has no new Australia-specific finding beyond the rows already linked
  (geddes2018multiple-f1/f4 for the CEFC; eichenauer2024mild-f1/f3 for FIRB). This batch adds one kind (a) row,
  eichenauer2024mild-f2 to AUS-FIRB-SCREENING and au_firb, because Australia is in the pooled 43-country panel. That row
  copies the style of the existing f1 row.
- **Australia mentioned but not about an Atlas program.** Other findings mention Australia only in passing and were not
  linked: mancheri2019effect-f1 (2010-11 price spike and Australian mine restarts), brown2018simulating (Mount Weld as a
  modelled follower), gao2025defense (Australian firms eligible for DPA Title III), crosignani2026securing (allied Asia
  incl. Australia) and lewis2007fostering (Australia "catching up" in wind).
- **Kind (b), comparable instrument outside Australia.** All other rows are kind (b). Each note starts "Comparable
  instrument outside Australia (<country>):". Each limitations field says the finding is not evidence about the
  Australian program.

Instrument matches used:

| Instrument type | Comparable evidence | Atlas program |
|---|---|---|
| R&D tax incentives | bloom2013identifying-f3; guerzoni2015demandside-f3; INST-028 | AUS-RDTI |
| Green investment banks | geddes2018multiple-f2/f3 (KfW) | AUS-CEFC |
| Public equity / development funds | lazzarini2015state-f2/f3/f4 (BNDES); INST-010 | AUS-NRFC |
| Export credit | kurban2022does-f1/f3 (US ExIm); heiland2021export-f2/f4 (Hermes); INST-036 | AUS-EFA-NATIONAL-INTEREST |
| Production tax credits, hydrogen | ricks2023minimizing-f1/f4 and jct2025estimated-f3 (45V); INST-028 | AUS-HYDROGEN-PTI |
| Production tax credits, critical minerals | crs2026section-f3/f4/f5 and tigta2024review-f1 (45X); INST-044; INST-028 | AUS-CRITICAL-MINERALS-PTI |
| CfD / revenue-support auctions | jansen2020offshore-f1/f3; nao2017hinkley-f1; fleck2023achieving-f1 | AUS-CIS |
| Trade remedies | wang2026incidence-f2/f4; irwin1996trade-f3 | AUS-ADCVD-SILICON-METAL, AUS-ADCVD-CABLES |
| Investment screening | eichenauer2024mild-f2 (pooled, incl. AUS) and f4 (EU/EFTA) | AUS-FIRB-SCREENING |
| Stockpiles and offtake / price support | gao2024national-f1/f2/f3; INST-009; deese2026concentrating-f4; INST-046 | AUS-CRITICAL-MINERALS-RESERVE |

### Evidence classes and themes

- Audits (GAO, NAO, TIGTA, CRS) and descriptive academic analyses are coded `descriptive_audit`. They are descriptive,
  not causal.
- JCT scores and Ricks et al. are coded `modelled_result`.
- Quasi-experimental and structural estimates are coded `causal_research`.
- Interview, case and argument findings are coded `qualitative_institutional`.
- crs2026section-f4 is coded `statutory_fact` because it describes US law changes.

## Open questions

- **P1. Canonical programs.yml does not parse.** Read at 2026-12-21 08:37, programs.yml fails yaml.safe_load at line
  1481, col 49. The cause is an unquoted ": " in the AUS-CRITICAL-MINERALS-FINANCE limitations text "Harmonised
  2026-12-21 (h_registries): facility size ...", added by another batch. Quote or rephrase that scalar. This batch
  validated program ids by regex instead.
- **P2. No associational evidence class.** The vocabulary has no class for associational (non-causal regression)
  findings. Following the US Atlas coding of kurban2022does-f3, this batch used `administrative_record` for
  guerzoni2015demandside-f3, lazzarini2015state-f2/f3/f4, kurban2022does-f3 and heiland2021export-f2, and says so in
  each row's limitations. Consider adding an `associational_research` class.
- **P2. AUS-RDTI is coded `rd_grant_mission` in program_instrument.csv.** It is a tax offset, and the Evidence Base codes
  comparable programs as `rd_tax_incentive`. The kind (b) link assumes the RDTI is an R&D tax incentive. Check whether
  the instrument vocabulary has a better tax-offset code.
- **P2. AUS-CIS links are thin on direct comparators.** The CIS underwrites revenue through competitive tenders
  (floor/ceiling). Comparators are CfD/premium auctions in Europe and one bilateral CfD (Hinkley, NAO). Its limitations
  note says the Hinkley contract was negotiated bilaterally, not tendered. No evidence was linked for
  AUS-STATE-RENEWABLE-AUCTIONS (NSW LTESAs), although the same comparators apply. The task listed AUS-CIS only; decide
  whether to extend them.
- **P2. No institution row for the Critical Minerals Strategic Reserve.** The administering entity and funding route are
  still open (critic.md P1.3), so the GAO stockpile evidence is linked to the program only.
- **P3. Not linked because the instrument type did not match closely.**
  - Development-finance findings (dreher2021aid, Chinese OOF) could apply to AUS-AIFFP.
  - Government VC findings (brander2010government, brander2015effects, munari2015assessing) could apply to NRFC venture
    activity.
  - The 45X and 45V cost and design evidence could apply to AUS-HYDROGEN-HEADSTART (a production payment rather than a
    tax offset).
- **P3. Kind (b) geography.** Kind (b) rows use geography 'Australia (Commonwealth)', meaning the geography of the
  Australian program being linked. The comparator country appears only in the note. Confirm this convention.

## Corrections for existing records

| id | field | old | new | source |
|---|---|---|---|---|
| AUS-CRITICAL-MINERALS-FINANCE (programs.yml line ~1481) | provenance limitations (YAML scalar) | unquoted text containing "(h_registries): facility" | the same text, quoted or with the colon removed, so the file parses | yaml.safe_load error in this session |

## Candidates for Evidence Base extraction (not crosswalk rows)

Access in this session:

- anao.gov.au timed out on its listing page and returned 403 on the audit pages.
- pc.gov.au returned only navigation pages.
- climatechangeauthority.gov.au returned 403.

Titles and URLs below come from one web search per site plus one entity statement. Report numbers are given only where a
URL or page stated them. Everything else must be confirmed before extraction.

### ANAO performance audits

1. *Investments by the Clean Energy Finance Corporation*.
   - Auditor-General Report No. 26 2020-21.
   - Tabled December 2020. CEFC statement with Chair's response letter dated 2020-12-11.
   - https://www.anao.gov.au/work/performance-audit/investments-by-the-clean-energy-finance-corporation
   - Report number from the PDF file name Auditor-General_Report_2020-21_26a and a search snippet. Not opened.
   - Relevant to AUS-CEFC and au_cefc.
2. *Grant Program Management by the Australian Renewable Energy Agency*.
   - Auditor-General Report No. 35 2019-20, dated 2020-04-30 per search snippet.
   - https://anao.gov.au/work/performance-audit/grant-program-management-the-australian-renewable-energy-agency
   - Relevant to AUS-ARENA-RDD, AUS-ARENA-STORAGE and au_arena.
3. *Governance and Integrity of the Northern Australia Infrastructure Facility*.
   - Report number and year not confirmed.
   - https://www.anao.gov.au/work/performance-audit/governance-and-integrity-the-northern-australia-infrastructure-facility
   - Relevant to AUS-NAIF-LOANS. Also covers Efic as service provider (au_efa).
4. *Management of Rewiring the Nation Investments*.
   - Report number and year not confirmed; page returned 403.
   - https://www.anao.gov.au/work/performance-audit/management-of-rewiring-the-nation-investments
   - Relevant to AUS-REWIRING-THE-NATION and au_cefc.
5. ANAO audit of the administration of the R&D Tax Incentive.
   - Title, number and year not confirmed. DISR news item at
     https://www.industry.gov.au/news/anao-report-administration-rd-tax-incentive (403) says ANAO found administration
     "largely effective".
   - Relevant to AUS-RDTI, au_disr and au_ato.
6. Auditor-General Report No. 17 2025-26.
   - A search snippet links it to the CEFC; topic not confirmed.
   - https://www.anao.gov.au/sites/default/files/2025-12/Auditor-General_Report_2025-26_17b.pdf
   - P2: check the topic.
7. Not located in this session; check directly:
   - EFA or National Interest Account
   - Modern Manufacturing Initiative
   - Hydrogen Headstart
   - Capacity Investment Scheme
   - Anti-Dumping Commission
   - FIRB / Treasury foreign investment compliance
   - Critical Minerals Facility

### Productivity Commission

1. *Australia's Anti-dumping and Countervailing System*. Inquiry report, title from a third-party reference list.
   Number, year and URL not confirmed. Relevant to AUS-ADCVD-* and
   au_adc.
2. *5-year Productivity Inquiry: Advancing Prosperity* (2023).
   - Volume 3 is "A competitive, dynamic and sustainable future":
     https://assets.pc.gov.au/inquiries/completed/productivity/report/productivity-volume3-future.pdf
   - Inquiry page: https://www.pc.gov.au/inquiries/completed/productivity
   - Relevant in general to industry-assistance instruments.
3. *Five pillars of productivity inquiries*. Final reports posted 2025-26 per search snippet; one pillar covers the net
   zero transition and energy. Titles and numbers not confirmed.
   https://www.pc.gov.au/inquiries-and-research/five-productivity-inquiries
4. Annual *Trade and Assistance Review*. Recurring PC series that reports Commonwealth industry assistance, including
   RDTI and tariff concessions. Volumes and URLs not retrieved.
5. Completed-inquiries index for follow-up: https://pc.gov.au/inquiries/completed

### Climate Change Authority

1. *2023 Annual Progress Report*. https://www.climatechangeauthority.gov.au/2023-annual-progress-report (recommendations
   PDF in documents/2023-11). Relevant to AUS-RET, AUS-SAFEGUARD-MECHANISM and AUS-CIS.
2. *2024 Annual Progress Report*. https://www.climatechangeauthority.gov.au/2024-annual-progress-report. Search snippet:
   renewables deployed at about half the annual rate needed for the 82% target. Relevant to AUS-RET and AUS-CIS.
3. *Annual Progress Report 2025*. Policy focus on the Capacity Investment Scheme and Safeguard Mechanism per search
   snippet.
   https://www.climatechangeauthority.gov.au/sites/default/files/documents/2025-11/Climate%20Change%20Authority%20-%20Annual%20Progress%20Report%202025%20FA.pdf
   Relevant to AUS-CIS and AUS-SAFEGUARD-MECHANISM.
4. *2026 Annual Progress Advice*. Consultation June-August 2026; a site page says it is published; feeds the 2026-27
   Safeguard Mechanism review. https://www.climatechangeauthority.gov.au/reviews/2026-annual-progress-advice. Status to
   confirm.
5. Earlier statutory reviews were not located in this session: the Renewable Energy Target reviews (2012, 2014) and the
   ERF/ACCU and Safeguard reviews. Check directly.

## Verification

Adversarial verifier, 2026-12-21 (as_of 2026-12-20). Verdict: **pass, with corrections to evidence_class**.

Rule checks:
- **'Comparable instrument outside Australia'.** All 58 kind (b) rows start their note with the phrase and name the comparator country. Their limitations say the finding is not evidence about the Australian program.
- **eichenauer2024mild-f2 (the only kind (a) link).** The Evidence Base study file lists AUS in `countries` and describes the 43 OECD and European country panel, so this link is appropriate.
- **Instrument pairings.** Each pairing matches like with like: R&D tax incentives with RDTI, green investment banks with CEFC, development banks with NRFC, export credit with EFA, production tax credits with the PTIs, CfD auctions with CIS, AD/CVD with ADC, screening with FIRB, and stockpiles with the Reserve.
- **References.** All ids resolve, every row uses the source `evidence_base`, and geography is 'Australia (Commonwealth)' on every row.

Corrections: 9 rows were changed for consistency with the US Atlas coding of the same Evidence Base items. A sentence was appended to each row's limitations.

| Item | Rows | Batch coding | Changed to | Note |
|---|---|---|---|---|
| INST-044 | AUS-CRITICAL-MINERALS-PTI, au_ato | descriptive_audit | qualitative_institutional | Every institutional_case row in the US and AU Atlases uses qualitative_institutional |
| INST-009 | AUS-CRITICAL-MINERALS-RESERVE | descriptive_audit | qualitative_institutional | Same convention |
| INST-046 | AUS-CRITICAL-MINERALS-RESERVE | modelled_result | qualitative_institutional | Same convention |
| crs2026section-f3 | AUS-CRITICAL-MINERALS-PTI | qualitative_institutional | descriptive_audit | US coding |
| crs2026section-f4 | AUS-CRITICAL-MINERALS-PTI | statutory_fact | descriptive_audit | US coding; a CRS report, not the statute |
| irwin1996trade-f3 | AUS-ADCVD-SILICON-METAL, AUS-ADCVD-CABLES, au_adc | qualitative_institutional | administrative_record | US coding |

Resolved since the batch ran:
- **programs.yml parse failure (P1).** programs.yml now parses with yaml.safe_load, as do all canonical YAML files.

Not verified:
- **ANAO, PC and CCA report numbers in the extraction-candidate list.** These were not re-fetched; anao.gov.au and pc.gov.au remain unreliable. They are leads only and must not be cited as source_checked.
