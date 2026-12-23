# Australian Institutional Atlas: coverage and limitations (v0.1, as of 2026-12-20)

All records are AI-provisional. "Source-checked" means an AI agent fetched the cited official source and it confirmed
the recorded value; it is not researcher verification. Nothing is researcher-verified yet.

## Coverage achieved

| Registry | Records | Source-checked | AI-extracted | Conflicts kept |
|---|---|---|---|---|
| Institutions (Commonwealth, plus 3 state and territory categories) | 68 | 50 | 18 | 2 |
| Statutory authorities | 65 | 64 | 1 | 0 |
| Programs (46 IPS Australia records + 28 Atlas-minted) | 74 | 56 | 18 | 8 |
| Parliamentary committees (46th, 47th and 48th Parliaments) | 71 | 8 | 63 | 0 |
| Acts, bills and instruments | 91 | 88 | 3 | 0 |
| Mapped provisions | 157 | 156 | 1 | 0 |
| Budget programs, special accounts and special appropriations | 34 | 34 | 0 | 2 |
| International arrangements | 37 | 17 | 20 | 2 |
| Crosswalk rows (15 crosswalks) | 1,978 | 1,032 | 946 | |

Programs by implementation status: 56 active, 6 closed to new awards, 4 funded but not launched (incl. the hydrogen
and critical minerals production tax incentives, entitlement from 1 July 2027, and the domestic gas reservation scheme),
3 administering past awards only, 1 terminated, 4 unknown.

Independently sourced sector coverage of the priority sectors (programs per basis group; a program can appear in several):

| Sector | Formal eligibility or explicit targeting | Observed use | Indirect or potential |
|---|---|---|---|
| Critical minerals and rare earths | 12 | 11 | 2 |
| Batteries and energy storage | 17 | 17 | 2 |
| Electric vehicles | 4 | 5 | 0 |
| Grid equipment and electrical infrastructure | 8 | 5 | 5 |
| Nuclear energy | 2 | 0 | 1 |
| Solar | 12 | 8 | 6 |
| Wind | 8 | 5 | 5 |

Of 108 inherited IPS mappings, 73 are independently supported, 11 only as indirect or potential support and 24 have no
independent evidence (verdicts: 74 confirmed, 18 reclassified, 12 unsupported, 4 not reviewed). Recommended IPS
corrections: `IPS_CORRECTIONS_RECOMMENDED.md` (not applied).

Fiscal attribution from the NEIS Commonwealth subsidy ledger covers 15 programs (awards carrying an IPS policy id):
A$4.2bn of grant and funding commitments, A$14.2bn loan principal, A$0.3bn equity and A$3.6bn concessional cost
(2018-2026 award years; different measures, never added).

## Known gaps and limitations

* **Parliament.** aph.gov.au and ParlInfo refused automated access, so committee records, referrals and reports are
  mostly AI-extracted from secondary sources (63 of 71 committee records). 122 of 128 authority-committee links are
  inferred from subject matter, not from the allocation resolutions, and are queued for parliamentary review. The
  46th-Parliament committees list only the referrals found; their portfolio allocations were not read.
* **Agency sites.** industry.gov.au, dcceew.gov.au, pmc.gov.au, finance.gov.au, anao.gov.au and directory.gov.au were
  blocked or timed out. DISR sub-offices (AusIndustry, Critical Minerals Office, Office of Supply Chain Resilience),
  Cabinet committees and some Defence offices are AI-extracted.
* **Evidence.** The Evidence Base holds few Australia-specific studies. 36 of 42 linked records concern a comparable
  instrument outside Australia and are labelled as such wherever quoted; they are not evidence about the Australian
  program. ANAO, Productivity Commission and Climate Change Authority reports are listed as extraction candidates
  (`review_queue/batch_notes/r2_evidence.md`) but are not linked.
* **Fiscal.** The ledger attributes only awards that carry an IPS policy id, so observed use is a floor. No tax
  expenditures are in the ledger; tax offsets are recorded as statutory facts and Budget estimates only. Forward
  estimates and costings are kept apart from appropriations.
* **Open legal readings.** The legal basis of the Capacity Investment Scheme and of the Critical Minerals Strategic
  Reserve, several grant programs' FF(SP) Regulations items, and EPBC decision-making after the 2025-26 reforms are
  recorded as found and flagged for legal review.
* **State and territory.** Recorded only as three general categories and the state programs already in the IPS set.
* **No comparison with the United States** is made or implied; the two Atlases share a schema, not a judgement.
