# Korean Institutional Atlas: coverage and limitations (v0.1, as of 2026-12-22)

All records are AI-provisional. "Source-checked" means an AI agent fetched the cited official source and it confirmed
the recorded value; it is not researcher verification. Nothing is researcher-verified yet.

## Coverage achieved

| Registry | Records | Source-checked | AI-extracted | Conflicts kept |
|---|---|---|---|---|
| Institutions (75 national, plus 2 provincial and municipal categories) | 77 | 75 | 2 | 1 |
| Statutory authorities | 78 | 78 | 0 | 0 |
| Programs (37 IPS Korea records + 19 Atlas-minted) | 56 | 55 | 1 | 13 |
| National Assembly committees (22nd National Assembly) | 16 | 15 | 1 | 2 |
| Acts, bills and budgets | 89 | 89 | 0 | 0 |
| Mapped provisions | 173 | 172 | 1 | 0 |
| Budget accounts and public funds | 23 | 23 | 0 | 0 |
| International arrangements | 42 | 37 | 5 | 2 |
| Crosswalk rows (15 crosswalks) | 2,074 | 1,669 | 405 | |

Programs by implementation status: 54 active, 1 enacted but not yet launched (the domestic production tax credit), 1
unknown (policy bank finance for a cable maker). "Active" describes the program as recorded, not its pace or results.

Sector coverage from sources other than the IPS records (programs per basis group; a program can appear in several):

| Sector | Formal eligibility or explicit targeting | Observed use | Indirect or potential |
|---|---|---|---|
| Critical minerals and rare earths | 9 | 2 | 2 |
| Batteries and energy storage | 17 | 7 | 1 |
| Electric vehicles | 12 | 3 | 2 |
| Grid equipment and electrical infrastructure | 4 | 2 | 4 |
| Nuclear energy | 9 | 1 | 2 |
| Solar | 10 | 1 | 2 |
| Wind | 9 | 3 | 3 |
| Power electronics and semiconductors | 7 | 3 | 0 |

Of 97 inherited IPS mappings, 72 are independently supported, 6 only as indirect or potential support and 19 have no
independent evidence (verdicts: 57 confirmed, 9 reclassified, 8 too broad, 7 outdated, 16 unsupported). Suggested IPS
corrections: `IPS_CORRECTIONS_RECOMMENDED.md` (not applied).

Fiscal attribution from the NEIS Korea subsidy ledger covers 7 programs (42 of 63 ledger records carry an IPS policy id;
award years 2021-2026): ₩116bn of grant commitments, ₩9.42tn loan principal, ₩6.54tn guarantees and insurance and ₩100bn
equity. These are different measures and are never added.

## Known gaps and limitations

* **Ledger.** Most Korean support is lending and insurance by policy banks, and few individual awards are published.
  Observed use is therefore a floor. The ledger holds no payments data for these programs.
* **Who provided the money.** Where the ledger names the lender or insurer, money is shown under that body only.
  Otherwise the program total appears under each institution that finances, administers or allocates it. Nuclear
  supply-chain loans passed through eight banks; the ledger does not say which.
* **Budget lines.** Amounts come from the government's open fiscal data as confirmed by the National Assembly. The data
  show earlier years under current ministry names. Ministry totals include funds and special accounts and overlap.
* **Tax.** Revenue forgone is published for the whole integrated investment credit, not for national strategic
  technologies. It is a tax expenditure and never counted as an appropriation.
* **New law.** The domestic production tax credit was promulgated on 22 December 2026 and applies from 1 January 2027;
  the decree with eligible items and amounts was not found. Two authorities are enacted but not yet in force. Several
  other changes take effect on 1 January 2027, including the renewable supply obligation and the energy special account.
* **Committees.** Formal jurisdiction is read from article 37 of the National Assembly Act. Where the article does not
  name a body, the link is inferred from its parent ministry and marked as inferred. Only the 22nd National Assembly is
  recorded.
* **Law and names.** The Atlas works from Korean texts on law.go.kr; English summaries, and some names, are AI translations.
* **Stages.** Cathode materials are filed at Refining (following the ledger) and power cables at Components. The IPS
  records use Components and Assembly.
* **Evidence.** Few Evidence Base studies cover current Korean programs. Many linked findings are historical, concern a
  comparable instrument elsewhere or pool many countries; each is labelled. Board of Audit and Inspection reports are not
  yet in the Evidence Base.
* **Press-only facts.** A few facts rest on press reports and are listed in `review_queue/manual_items.csv`.
* **Scope.** Provinces and municipalities are two general categories.
* **No comparison** with the United States, Australia or Japan is made or implied. The Atlases share a schema, not a
  judgement.
