# Briefs and memos on the shipped posture and AIB bundles (2026-12-10)

QC reconciliation of 2026-12-10, issue 1 (`docs/QC_RECONCILIATION_2026-12-10.md` on the QC branch): the country
briefs and the partnership, compact and group memos predated the 2 December posture rebuild (PRs #381, #382-#385),
so their stated decisions and values disagreed with the Explorer. This note records the rebuild, the checks that
now guard it, and what remains.

## What was rebuilt

| Output | Built on | Script |
|---|---|---|
| Development partnerships (209 `devpart-*.json`) | posture bundle 0c79f765, AIB bundle 583bd65a, the 2 Dec run's processed tables | `scripts/93` |
| 9 country briefs (AUS CAN DEU FRA GBR IND JPN KOR USA) | the same bundles, the rebuilt development files | `scripts/92` |
| 10 pair memos, 3 tables-only Quad pairs | the 2 Dec posture run (`osi-worktrees/rebuild/data/rb/processed`), the 64-economy AIB run behind the AIB bundle (`outputs/aib_current64`) | `scripts/34` |
| 3 compact memos (SC-SOLAR, SC-BATTERIES, SC-CRITMIN) | as above | `scripts/35` |
| Quad group memo | as above, after the briefs (it reads the members' briefs) | `scripts/36` |

The USA brief was current on the posture bundle but read development files built before it; its development rows
changed order, so its prose was updated too.

**Brief prose.** Choices changed in seven briefs (battery materials refining became Secure in CAN, FRA, GBR, JPN and
KOR, with its lithium and graphite layers Secure and its cathode layer Catch Up; grid components moved in CAN, DEU,
FRA, GBR and JPN; battery cells moved in GBR and JPN; battery components moved in CAN and IND or became review cases
in DEU and FRA). The development rows changed order in every brief, which broke sentences that addressed rows by
position. All of these were rewritten, linted (0 errors), checked by three independent verifiers (one per group of
three briefs) on the changed sentences and the whole main text, fixed, and re-signed. Values (Strategic Industrial
Value is now the score-scale prize) come from the facts, so the pre-1-December percentile values are gone.

## The basis checks

- `scripts/utils/partnership_memo_print.R` (scripts 34-36) refuses to publish a memo unless the strategic-position
  table it read gives the same choice in every cell as the shipped posture bundle (`pm_posture_basis()`), and the
  AIB compact roles it read equal the shipped AIB bundle's (`pm_aib_basis()`), both in `R/partnerships/pm_basis.R`.
  `--allow-posture-mismatch` builds a draft, stamped `posture_commit: null`. Each manifest entry and memo document
  records `posture_commit`, `posture_created` and `aib_commit`; the memo label prints "posture run <commit>".
- `scripts/92` records `posture_commit` and `posture_created` in each brief's manifest entry and document and prints
  the commit in the label.
- `dashboard/scripts/check-memo-basis.mjs` (`npm run check:memos`) checks every current brief and memo against the
  shipped bundles: the recorded posture commit, each stated decision, the Figure 1 counts, the Quad family lists and
  the pair-memo need codes. It exits 1 on any disagreement.

The reconciliation's `check_recs.mjs` counted a not-assessed cell (posture `N`) as Watch whenever it carried a
position or value score. The Explorer shows every `N` cell as not assessed (`dashboard/src/posture/grammar.ts`), as
the briefs do, so `check-memo-basis.mjs` follows the Explorer. That alone explained the Watch/n.a. split it
reported for all nine briefs, USA included.

## SC-CRITMIN and SC-SOLAR membership

- **SC-CRITMIN is not an AIB strategic compact.** It is a cross-cutting compact of the memo series
  (`config/partnership_memos.yml compacts.SC-CRITMIN`: 16 mineral nodes of the battery, magnet, grid, semiconductor
  and industry compacts). The Explorer's `strategic.compacts` lists the AIB's ten compacts, so it never has an
  SC-CRITMIN entry. The memo now says so, gives each member's role in its most relevant source compact, and its
  manifest entry carries `aib_compact: false` and `source_compacts`.
- **Compact memo members are wider than the AIB role list.** A memo member is any allied economy with a presence or
  material demand at a compact node (`pm_compact_members()`); the AIB lists only role holders above its relevance
  cut. The 18 November memos also read a 61-economy AIB run, not the 64-economy run behind the bundle, so some
  roles differed too. The rebuilt memos read the bundle's run (checked by `pm_aib_basis()`). Each memo states how many
  members hold an AIB role and that the rest join on presence or demand ("-" in the role column). The manifest entry
  lists them in `members_with_aib_role`.

## The October legacy briefs: withdrawn

23 country memos (AUT BEL BGR HRV CZE DNK FIN GRC HUN IRL ISR ITA LUX NLD NZL NOR POL PRT ROU SVK ESP SWE UKR) were
schema-1 memos of 14 October on the three-stage sheets, flagged `stale: true`. The Explorer hid them, but their files
(about 3.9 MB) shipped in the public data, where a reviewer could reach them by URL. None read the current method.

They are **withdrawn** (2026-12-11, the user's decision): their 92 files are removed from
`dashboard/public/data/country`, their manifest `memo` entries are null, and `counts.memos` is 9. scripts/88 carries
a legacy memo forward only while its JSON file exists, so they stay out on later runs. Their sources stay in
`dashboard/country-memos/<ISO>/` and in git history.

To bring one back, write a brief with `scripts/92` (the writer, lint, verifier and publish loop), only for economies
NEIS puts in a reviewer's scope. Each brief adds about 1.05 MB, so more than a few need a higher Country-data budget
(28 MB).
