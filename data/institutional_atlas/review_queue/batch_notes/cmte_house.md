# cmte_house staging batch: notes for reviewers (2026-12-13)

Scope: House committees of the 119th Congress (16 full/select committees, 12 Appropriations subcommittees,
11 authorizing subcommittees), `committee_institution.csv` and `authority_committee.csv`. AI-provisional.

## Sources fetched this session
- Rules of the House, 119th Congress (Clerk, rev. 2025-01-16), Rule X cl. 1-5, 11.
- H.Res. 5 (119th): adopted 2025-01-03. It carried over the 118th rules with amendments. Two committees were
  renamed: Oversight and Government Reform (sec. 2(d)) and Education and Workforce (sec. 2(e)). The CCP Select
  Committee was continued (sec. 4(a)). No change to the substantive Rule X cl. 1 subject lists was seen in sec. 2.
- H.Res. 11 (118th): the CCP Select Committee has no legislative jurisdiction (sec. 1(b)(1)).
- HAC subcommittee jurisdiction document (approved 2025-01-23). There are 12 subcommittees. hsap04 is now
  "National Security, Department of State, and Related Programs" (formerly State-Foreign Operations). It funds
  EXIM, DFC, USTDA, MCC and USAID.
- E&C subcommittee resolution (2025-01-15), Science Committee rules (119th), the W&M subcommittee page, the HFSC
  oversight plan (2025-01-22), the T&I subcommittee pages, the Natural Resources EMR page, and P.L. 117-58 Div. J.

## Status changes and dates to watch
- All records are 119th Congress (valid 2025-01-03 to 2027-01-03). The 120th Congress adopts new rules on or
  after 2027-01-03, so every record needs re-checking then.
- CCP Select Committee: its reports and recommendations were due by 2026-12-31 (H.Res. 5 sec. 4(a)(1)). Whether
  it continues in the 120th Congress is unknown.
- hsgo16 "Delivering on Government Efficiency" is a new 119th OGR subcommittee. The API types it as "Standing"
  rather than "Subcommittee". No record was made for it.
- The appropriations committee website shows "Transportation, Housing and Universal Development" in one place.
  This looks like a typo; the jurisdiction PDF says "Housing and Urban Development".

## Open questions (congressional / legal reviewers)
1. **EXIM (exim_act_1945 -> hsba00).** Recorded as `rule_interpretation`. Rule X does not name EXIM. The basis
   is cl. 1(h)(3)/(5) plus the HFSC oversight plan. The workflow brief suggested `formal_rule`; please confirm
   the basis, preferably from a referral precedent such as the EXIM reauthorization bill referral.
2. **hsba10 subcommittee jurisdiction.** No text was retrieved, so the record is ai_extracted. Which HFSC
   subcommittee holds DPA and EXIM? Secondary leads point to hsba10 for DPA (a June 2025 hearing).
3. **IEEPA tariffs.** Recorded as `inferred` for both Foreign Affairs (cl. 1(i)) and Ways and Means (cl. 1(t)).
   The Supreme Court ruling of 2026-02-20 was recorded by prog_reg, not re-checked here.
4. **Trade statutes 201/232/301/AD-CVD -> hswm00.** Recorded as `formal_rule` via cl. 1(t)(1)-(3), where tariffs
   count as customs revenue. The statutes are named only in the W&M Trade Subcommittee statement. Confirm the
   basis label.
5. **DOE credit authorities** (Title XVII, ATVM, OBBBA Energy Dominance Financing) and the IIJA/IRA DOE
   programs -> E&C. Recorded as `inferred`. Science (cl. 1(p)(1),(6)) may share jurisdiction.
6. **FCRA.** hsap00 is mapped by cl. 1(b)(5), which explicitly names section 504(b). hsbu00 is inferred
   (cl. 1(d)(2)).
7. **Not mapped:** `fast41`, where the committee of jurisdiction is uncertain (T&I, Natural Resources and OGR
   are all possible). `irc_tribal_energy_loan_guarantee` is also unmapped: the id suggests an IRC provision, but
   the Tribal Energy Loan Guarantee Program is not in the IRC. Please check the id.
8. **NBRC.** The T&I subcommittee page lists "Northeast Regional Commission" rather than the Northern Border
   Regional Commission, so no T&I-NBRC row was made. The HAC E&W list does name NBRC.
9. **TVA authorizing committee.** Not recorded; T&I is likely but unconfirmed.
10. **Component inheritance.** Appropriations rows map DOE, DoD, DOC and Treasury sub-offices to their
    department's subcommittee. DOE offices that were reorganised in 2025 (OCED, MESC, GDO, LPO) are kept by id;
    check their current status against the institutions batch.
11. **doc_chips -> hsap19.** CHIPS money came mainly from the P.L. 117-167 Div. A direct appropriation; the
    row reflects only that CJS covers Commerce in general.

## Coverage gaps
- No subcommittee rows for Armed Services, Foreign Affairs, Agriculture, Homeland Security, OGR or Small
  Business, because their jurisdiction texts were not retrieved.
- Referral, markup and hearing evidence (`referral`, `reported_or_markup`) is not used here; it belongs in
  legislation_committee from BILLSTATUS.
- Senate committees are out of scope.

## Source ids minted here
These have no canonical pattern, so the names are proposals: `govinfo_bills_119hres5eh`,
`govinfo_bills_118hres11eh`, `house_hsap00_subcommittee_jurisdiction_119`,
`house_hsif00_subcommittee_resolution_119`, `house_hssy00_rules_119`, `house_hswm00_subcommittees_web`,
`house_hsba00_oversight_plan_119`, `house_hspw12_jurisdiction_web`, `house_hspw13_jurisdiction_web`,
`house_hsii06_jurisdiction_web`, `congress_api_committees_119`. `house_rule_x_119` and `pl_117_58` follow the
canonical patterns.

## Verification

Fact-check pass, 2026-12-13. Each source below was re-fetched this pass. The web search budget ran out during
the pass, so claims that needed a search (rather than a known URL) are marked unverifiable.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | W&M Rule X cl. 1(t)(1)-(9) text, and the IRC credits and trade statutes mapped via cl. 1(t)(1)-(3) | confirmed (text). Labelling the trade statutes `formal_rule` is still an interpretation (open question 4). | house_rule_x_119 |
| 2 | E&C cl. 1(f)(5),(6),(9),(10),(11),(13) and special oversight cl. 3(e) | confirmed | house_rule_x_119 |
| 3 | Science cl. 1(p)(1),(4),(6),(7),(10),(14) and cl. 3(k) | confirmed | house_rule_x_119 |
| 4 | Financial Services cl. 1(h)(2),(3),(5),(7) (DPA titles, DPA sec. 721 via "defense production") | confirmed | house_rule_x_119 |
| 5 | Armed Services cl. 1(c)(4),(9),(11),(15) (stockpile, DoD, MARAD national-security aspects, DARPA) | confirmed | house_rule_x_119 |
| 6 | Foreign Affairs cl. 1(i)(4) export controls (ECRA formal_rule), (11),(12),(16) | confirmed | house_rule_x_119 |
| 7 | FCRA -> hsap00 via cl. 1(b)(5), naming CBA sec. 504(b) | confirmed: (5) is the right item; (4) is entitlement authority | house_rule_x_119 |
| 8 | Other clause cites: OGR cl. 1(n)(6) and cl. 3(i) (EOP); Budget cl. 4(b)(1) (CBO); Homeland cl. 1(j)(3)(B); Agriculture cl. 1(a)(18); Small Business cl. 1(q)(1); Natural Resources cl. 1(m)(4),(12); T&I cl. 1(r)(10),(12),(19),(20); Education and Workforce cl. 1(e)(15) | confirmed | house_rule_x_119 |
| 9 | H.Res. 5 (119th): renames in sec. 2(d) and 2(e); CCP Select Committee continued by sec. 4(a); reports due by 2026-12-31 | confirmed | govinfo_bills_119hres5eh |
| 10 | CCP Select Committee has no legislative jurisdiction (H.Res. 11, 118th, sec. 1(b)(1)) | confirmed | govinfo_bills_118hres11eh |
| 11 | HAC subcommittee jurisdiction document. Checked: approved 2025-01-23; 12 subcommittees; page cites (Ag p.1, CJS p.2, Def p.3, E&W p.4, FSGG p.5, HS p.6, Interior p.7, LHHS p.8, Leg p.9, NSRP p.11, THUD p.12); EXIM, DFC, USTDA and Treasury international programs in NSRP; OSTP, USTR and USITC in CJS; ARC, DRA, NBRC, TVA and NRC in E&W; EOP (except OSTP, USTR, CEQ, Space Council), Permitting Council and SBA in FSGG; CEQ in Interior | confirmed | house_hsap00_subcommittee_jurisdiction_119 |
| 12 | hsap04 lists USAID | confirmed as the document's text. Limitation added: USAID functions moved to State from 2025-07-01 (current account placement not re-checked) | same; USAID status from general knowledge (unverifiable this pass) |
| 13 | E&C subcommittee resolution: "National Semiconductor Technology Center" is in the CMT subcommittee; Clean Air Act and EPA are in Environment; the Energy subcommittee quotes | confirmed | house_hsif00_subcommittee_resolution_119 |
| 14 | W&M Trade Subcommittee quotes (sec. 201/232/301/AD-CVD wording; budget authorizations for CBP customs revenue functions, USITC and USTR) | confirmed | house_hswm00_subcommittees_web |
| 15 | HFSC oversight plan page cites | **corrected**: the CFIUS, EXIM and DPA items are all on p. 5 (of 7). The hsba00-cfius oversight row said p. 4; the sources.csv note was updated to match. | house_hsba00_oversight_plan_119 |
| 16 | P.L. 117-58 Div. J titles. Checked: 40207(b) ($3.0bn), 40209 ($750m), 40101 ($5.0bn), 40103(b) ($5.0bn) and 40314 are in Title III (E&W); NEVI ($5.0bn) and 5339(c) are in Title VIII (THUD) | confirmed. The low-no row's location now gives the amount: $5.25bn, advance appropriation, FY2022-26. Div. C Mass Transit Account contract authority also funds 5339 and is not covered. | pl_117_58 |
| 17 | Science Committee Rules VI(b)(1) Energy and VI(b)(3) R&T quotes (OSTP, NSF, NIST, semiconductors) | confirmed | house_hssy00_rules_119 |
| 18 | T&I hspw13 page: EDA, ARC, DRA, Denali; the page says "Northeast Regional Commission" | confirmed as written on the page. It is probably an error for the Northern Border Regional Commission, so no T&I-NBRC row was added (open question 8). | house_hspw13_jurisdiction_web |
| 19 | Natural Resources EMR page: fossil fuel leasing quote; USGS (except the Water Resources and Ecosystem mission areas) | confirmed | house_hsii06_jurisdiction_web |
| 20 | hsgo16 is typed "Standing" in the API; hsba10 name and parent | confirmed | congress_api_committees_119 |
| 21 | hsba10 holds DPA and EXIM | unverifiable: the HFSC subcommittee page returned no content and the search budget was exhausted. Stays ai_extracted. | - |

Structural checks: committees.yml parses (39 records). The CSV headers match DATA_DICTIONARY sec. 3 plus the
provenance columns in sec. 1.2. Every committee_kind, jurisdiction_basis, verification_status, conflict and
source_type value is in vocab.yml. Every institution_id and authority_id is in ids.yml. Every committee_id is in
committees_api.csv, with parent codes matching. Every source_id is in sources.csv. No conflicts were flagged.

Remaining concerns:
- The EXIM charter (P.L. 116-94) runs to 2026-12-31. The institutions batch should record its status after that date.
- The DOE offices reorganised in 2025 still need checking against the institutions batch (open question 10).
