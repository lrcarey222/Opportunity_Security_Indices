# Japanese Institutional Atlas: coverage and limitations (v0.1, as of 2026-12-21)

All records are AI-provisional. "Source-checked" means an AI agent fetched the cited official source and it confirmed
the recorded value; it is not researcher verification. Nothing is researcher-verified yet.

## Coverage achieved

| Registry | Records | Source-checked | AI-extracted | Conflicts kept |
|---|---|---|---|---|
| Institutions (national, plus 2 prefectural and municipal categories) | 59 | 55 | 4 | 0 |
| Statutory authorities | 61 | 61 | 0 | 0 |
| Programs (41 IPS Japan records + 15 Atlas-minted) | 56 | 47 | 9 | 5 |
| Diet committees (222nd session) | 34 | 34 | 0 | 0 |
| Acts, bills and budgets | 98 | 98 | 0 | 0 |
| Mapped provisions | 172 | 164 | 8 | 0 |
| Budget items, special accounts, FILP lines and funds | 26 | 25 | 1 | 0 |
| International arrangements | 49 | 22 | 27 | 0 |
| Crosswalk rows (15 crosswalks) | 2,301 | 1,613 | 688 | |

Programs by implementation status: 54 active, 2 closed to new awards. "Active" describes the program as recorded, not
its pace or results.

Sector coverage from sources other than the IPS records (programs per basis group; a program can appear in several):

| Sector | Formal eligibility or explicit targeting | Observed use | Indirect or potential |
|---|---|---|---|
| Critical minerals and rare earths | 5 | 3 | 1 |
| Batteries and energy storage | 6 | 12 | 0 |
| Electric vehicles | 7 | 4 | 3 |
| Grid equipment and electrical infrastructure | 5 | 1 | 0 |
| Nuclear energy | 8 | 7 | 3 |
| Solar | 6 | 4 | 1 |
| Wind | 9 | 5 | 1 |
| Power electronics and semiconductors | 5 | 4 | 1 |

Of 100 inherited IPS mappings, 79 are independently supported, 10 only as indirect or potential support and 11 have no
independent evidence (verdicts: 78 confirmed, 9 reclassified, 1 too broad, 11 unsupported, 1 not reviewed). Suggested
IPS corrections: `IPS_CORRECTIONS_RECOMMENDED.md` (not applied).

Fiscal attribution from the NEIS Japan subsidy ledger covers 15 programs (awards carrying an IPS policy id, award years
2018-2026): ¥1,313bn of grant commitments, ¥3,295bn loan principal, ¥392bn equity, ¥219bn guarantees and ¥1,081bn of
Green Innovation Fund project ceilings. These are different measures and are never added.

## Known gaps and limitations

* **METI sites.** meti.go.jp and enecho.meti.go.jp refused automated access. Facts that appear only there (most
  semiconductor and battery plan certifications, strategic buffer LNG, the coal efficiency benchmark, the perovskite
  strategy) rest on other official pages, the NEIS ledger or the IPS records.
* **Overlapping budget lines.** Several enacted lines cover a whole budget item, fund or agency (the GX item, the Green
  Innovation Fund, and JBIC, JFC, JOGMEC and NEDO lines). They contain project lines recorded elsewhere, say so in
  `limitations`, and must not be added to them. The share used by one program is usually not published.
* **Ledger.** Only awards with an IPS policy id are attributed, so observed use is a floor. The Atlas re-files 73 ledger
  records (`ledger_overrides.csv`); the ledger itself is unchanged.
* **Diet.** Committees are recorded for the 222nd session only; earlier bills link to those records. Formal
  jurisdiction is read from the House Rules. Fourteen authority-committee links are inferred and queued for review.
* **Law.** The Atlas works from the Japanese text on e-Gov Laws; English summaries are AI translations. Three points
  are inferred: the legal basis of the Green Innovation Fund (NEDO Act art. 16-3), the basis of the capacity market and
  decarbonisation auction, and the current gateway to the strategic production tax credit. Several 2026 Acts are
  enacted but not yet fully in force; their dates are those listed on e-Gov.
* **Dates.** Some establishment dates come from general knowledge and are marked in `limitations`.
* **Evidence.** The Evidence Base holds few studies of current Japanese programs, and several linked findings concern
  comparable instruments in other countries or pool many countries. Each is labelled. Board of Audit reports are not
  yet in the Evidence Base; candidates are listed in `review_queue/batch_notes/`.
* **Scope.** Fuel and electricity price relief is recorded as budget provisions, not as a program. Prefectures and
  municipalities are two general categories.
* **No comparison** with the United States or Australia is made or implied. The Atlases share a schema, not a judgement.
