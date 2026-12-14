# Institutional Atlas: coverage and limitations

> **v0.2 update (2026-12-14).** Sector coverage no longer relies on IPS analyst mappings: all 151 programs were re-mapped
> from independent sources (618 rows, 391 source-checked), with IPS mappings kept only for comparison. 25 programs remain
> of unknown status (down from 46). Financial positions are recorded for six finance institutions. Of the 78 inferred
> committee links, 30 now rest on stronger evidence and 23 are recorded as contested. See IMPLEMENTATION_REPORT.md, v0.2.
> Limitation 3 below is superseded; the rest still applies.

## v0.1 baseline (2026-12-13)

## 1. Coverage achieved

| Registry | Records | Source-checked | AI-extracted | Conflicts flagged |
|---|---|---|---|---|
| Institutions | 82 (79 federal + 3 state categories) | 63 | 19 | 6 |
| Statutory authorities | 86 | 67 | 19 | 0 |
| Programs | 151 (118 IPS records, 2 IPS packages, 31 Atlas-minted) | 74 | 77 | 6 |
| Committees (119th Congress) | 91 (House 39, Senate 52 incl. JCT/JEC; all 24 appropriations subcommittees) | 77 | 14 | 0 |
| Legislation / provisions | 38 bills / 259 provisions | 35 / 195 | 3 / 64 | 1 / 1 |
| Appropriations accounts | 98 | 96 | 2 | 3 |
| International arrangements | 44 | 19 | 25 | 1 |

Crosswalks: 3,152 rows; 1,422 source-checked. Every BILLSTATUS-derived row (`legislation_committee`, 235) and every
appropriation row (`program_appropriations`, 112) is source-checked; most program-instrument, budget-account and
role rows are AI-extracted (they follow from the program record but were not each re-fetched). Sources: 563, of which
13 are secondary.

* **Program universe:** all 127 US IPS records are covered. 62 programs have tracker-attributed fiscal data.
* **Authorities:** in force 40, in force as amended 25, phasing out 11, terminated 5, expired 4, litigated 1.
* **Programs:** active 88, legacy only 9, terminated 4, expired 2, proposed 2, **unknown 46** (mostly IPS records whose
  current status could not be confirmed: state measures, individual awards, DOE grants after the 2025 terminations).
* **Sector coverage** (programs per sector; IPS-mapping share in brackets): critical minerals 47 (40), EVs 39 (35),
  batteries 32 (28), grid equipment 31 (28), solar 27 (23), wind 24 (22), nuclear 15 (13). Cross-cutting:
  power electronics 17, industrial infrastructure 11, semiconductors 6, capital mobilization 5, advanced
  manufacturing 2, research and testing 2, clusters 2, **workforce 0**.
* **Congress:** 244 authority-committee links (96 formal rule, 45 rule interpretation, 25 appropriations allocation,
  **78 inferred**, all queued for review); 440 committee-institution links; 40 bills tracked in BILLSTATUS.
* **Evidence:** 415 links to 287 distinct Evidence Base records across 61 programs and institutions.

## 2. Limitations

1. **Nothing is researcher-verified.** Source-checked means an agent fetched the primary source; a named reviewer has
   not confirmed it. Benchmark records are priority 1 in the review queue.
2. **Time-sensitive statuses.** The as-of date is 2026-12-13. Three items will change within weeks: the DPA (H.R. 1520
   signed 2026-12-12 per the White House, no public law number; possible lapse after the 2026-12-11 sunset), the EXIM
   charter (ends 2026-12-31; no extension found), and FY2027 appropriations (continuing resolution). The 120th Congress
   (from 2027-01-03) will adopt new rules and committee rosters; the 119th records are a baseline, not a forecast.
3. **Sector coverage leans on IPS analyst mappings** (pilot_unreviewed) for IPS-derived programs; formal-eligibility rows
   were researched only for Atlas-minted programs. Broad eligibility is never shown as use, but eligibility coverage
   for IPS programs is therefore a judgement layer.
4. **Observed use is limited to what the federal spending tracker links**: account lines for 11 agencies (not DFC, NSF,
   NASA, DHS, TVA, ARC), award pulls for DOE loans, EXIM, USDA, FHWA, FTA and EPA, and Treasury tax expenditures.
   Cell shares often rest on program_map assumptions. Programs absent from the tracker show no observed use; that is
   not evidence of no use.
5. **Workforce, advanced manufacturing and research programs are thin.** DOL/WIOA, Manufacturing USA institutes,
   national laboratory user facilities and NSF programs are recorded at institution level but few have program rows or
   sector coverage.
6. **Staffing** is recorded for 3 institutions only; no official current headcounts were found for most offices.
7. **Inferred committee jurisdiction** (78 links) and contested cases (IEEPA: Ways and Means/Finance vs Foreign
   Affairs/Banking; CHIPS: Commerce vs Banking; DOE credit: Energy vs Banking) need congressional review.
8. **Evidence links**: 307 of 415 rest on draft or abstract-only Evidence Base findings; there is no evidence for DFC,
   USTDA, CFIUS, outbound investment, MEP, Manufacturing USA, NSF Engines or NRC.
9. **State institutions** are three generic categories; state programs from IPS appear with jurisdiction_level state.
10. **Legal text access**: uscode.house.gov section views and congress.gov refused automated access during research;
    statute text came from GovInfo (2024 Code edition plus enrolled public laws) and the LII mirror. Amendments enacted
    in late 2026 that are not yet on GovInfo may be missed.

## 3. How to read the data

Use `verification_status`, `basis` and `conflict` on every row. Never add fiscal measures across types or sum
programs flagged `shared`. Treat `unknown` as unknown. Inferred congressional links and IPS mappings are leads, not
facts.
