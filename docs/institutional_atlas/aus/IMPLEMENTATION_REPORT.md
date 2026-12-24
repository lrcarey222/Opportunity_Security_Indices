# Australian Institutional Atlas: implementation report (2026-12-21)

## What was built

The US Institutional Atlas brief was applied to Australia (Commonwealth) with the same engine.

* **Engine v0.3 (country layer).** Scripts 71-74 take `--country aus` (or `OPSI_IA_COUNTRY`). Per-country config
  (`config/institutional_atlas/aus/vocab.yml` with a `country:` block: labels, currency, benchmarks, Handbook text,
  wording tables), data (`data/institutional_atlas/aus/`) and outputs (`outputs/institutional_atlas/aus/`).
  Engine changes, all backward compatible with the US Atlas:
  * one `amount` column read from `amount_usd` or `amount_aud`; `ia_amt()` for record-level amounts;
  * one `citation` column (U.S. Code citation, Australian Act citation or other citation);
  * `ia_fiscal_ledger()` attributes the NEIS subsidy-value ledger by instrument (grants = commitments; loans = principal
    plus concessional cost; equity and guarantees = exposure; paid production payments = outlaid); no name matching;
  * country benchmarks, country wording for charts, profiles, chapters and the explorer, chamber letters from the
    committee record, parliamentary relationship types mapped onto the formal, appropriations and oversight layers;
  * validation accepts Australian financial years (`2025-26`), scalar expiration fields and media releases or
    project pages as award evidence for observed use.
  US outputs were rebuilt: the only differences are the renamed `amount` column, the added `citation` column (which
  fills citations for authorities with no U.S. Code section) and 25 fewer validation warnings from the broader
  award-evidence pattern. US tests: 66 pass.
* **Research.** Round 1: 15 research batches, each followed by an adversarial verifier, plus a completeness critic
  (31 agents). Round 2: 6 gap batches and 2 harmonisers, verified in 3 batches (11 agents). Batch notes, the critic
  report and the merge fixes are in `data/institutional_atlas/aus/review_queue/batch_notes/`.
* **Outputs.** Tables, matrices and long views, 8 preset queries, 68 institution, 6 sector and parliamentary
  committee profiles, PAM and Sector Roadmap exports, 17 NEIS-style exhibits (PNG + SVG with data), the companion
  chapters (`HANDBOOK_PART_III_DRAFT.md`, chapters 1-4 plus appendices A-F) and an offline `explorer.html` (2.6 MB).
* **Tests.** `tests/testthat/test-institutional-atlas-aus.R` (49 expectations): taxonomy copies, country block,
  paths, ledger adapter, wording, and the real Australian dataset validating with no errors.

Build: 0 validation errors, 31 warnings; review queue 254 items (52 priority 1, including 10 manual items).

## Corrections made at merge (logged in `_merge_fixes_2026-12-21.md`)

* Forecasts, costings and multi-year amounts recorded as appropriation lines were moved to program funding entries;
  special appropriations "to the extent of" an amount (ARENA Act s 64, NAIF Act s 41, Fuel Security Act s 58, CEFC
  special account credits) recorded as appropriated; the NRFC further A$10bn crediting kept as authorized.
* A lapsed bill's provision recorded as `proposed_amendment` (new Australian provision effect), never as an amendment.
* Authority records created for Customs Act Part XVA (tariff concessions) and the Domestic Gas Reservation Act 2026.
* Fourteen source ids that equalled entity ids were renamed (`*_text`).
* NOPSEMA recorded under the existing `au_oir` id (it is the Offshore Infrastructure Regulator).

## What can be used now

Institution, authority and legislation registries (largely source-checked against the Federal Register of
Legislation and Budget papers), the program inventory with status and snapshots, the fiscal attribution, and the
companion chapters as a factual draft, with the verification labels shown.

## Highest-priority review (see `review_queue/review_queue.csv`, 52 priority-1 items, and `manual_items.csv`)

1. Parliamentary layer: confirm allocations, referrals and the 122 inferred authority-committee links from an
   unblocked network.
2. Ten benchmark authorities and programs for researcher verification.
3. Fourteen records with conflicting sources and twelve open statutory interpretations (CIS and Strategic Reserve
   legal basis, EPBC decision-making after NEPA, production tax incentive commencement, gas reservation decision makers).
4. Cabinet committee membership (ERC chair), DISR sub-office records, Kurri Kurri and Snowy 2.0 funding routes.
5. Australian audit evidence: extract the candidate ANAO, Productivity Commission and Climate Change Authority
   reports into the Evidence Base.
