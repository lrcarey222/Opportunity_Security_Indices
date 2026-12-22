# Expert review memos: production report

Eleven memos built from the Allied Industrial Base Explorer's shipped data (data release rel-9872ea79c1a0, posture run
e1df2b32 of 16 December 2026, AIB model run df7e93be of 15 December 2026). Every memo renders to PDF, Word, HTML and
Markdown with no failed and no warned check. The per-memo figures (words, pages, exhibits, references, facts, versions)
are in `outputs/expert_review_memos/manifest.csv`; reviewer outreach is in the private
`outputs/expert_review_memos/outreach_manifest.csv`.

| ID | Title | Substantive pages | Exhibits | Facts quoted |
|---|---|---|---|---|
| S01 | Global Batteries and Battery Materials | 6 | 5 | 119 |
| S02 | Electric Vehicles and Automotive Industrial Capabilities | 6 | 5 | 152 |
| S03 | Critical Minerals and Rare-Earth Supply Chains | 6 | 4 | 138 |
| S04 | Grid Equipment and Advanced Grid Technologies | 6 | 4 | 112 |
| S05 | Nuclear Energy and Advanced Reactor Supply Chains | 5 | 4 | 126 |
| S06 | Solar PV Manufacturing | 6 | 5 | 136 |
| C01 | United States | 6 | 4 | 112 |
| C02 | European Union | 5 | 4 | 97 |
| C03 | Japan | 5 | 4 | 81 |
| C04 | South Korea | 6 | 5 | 109 |
| C05 | India | 6 | 5 | 107 |

S01 and C03 were the pilots. They set the templates; the other nine follow them.

## 1. Material analytical gaps found during production

**Evidence the Explorer does not have.** These limit what any memo can conclude.
- **Production costs.** No comparable cost series exists for cells, materials, modules, magnets, grid equipment or
  enrichment. The memos cannot quantify the cost premium of trusted production, which experts will ask about first.
  The Test 5 cost premium uses ETP 2024 costs, and Wind and Green Hydrogen Assembly sit near its bar.
- **Ownership.** The Sector page's capacity and trade shares count location, not owner. The posture's supply-control
  measure re-attributes capacity to majority owners only where a curated register has sourced entries (mainly battery
  cells in foreign-built hosts). Korean and Japanese plants abroad, Chinese-invested Indonesian nickel and the
  ownership of mines and refineries are therefore only partly visible. This is the largest gap for C03, C04, S01 and
  S03.
- **Plant-level capacity outside CIM technologies.** There is none for enrichment, conversion, rare-earth separation,
  magnets, transformers or grid equipment. Those steps are read from trade in HS6 baskets.
- **Technology mix.** The Explorer has no shares for LFP versus NMC chemistries, no advanced-reactor design
  inventory and no HALEU demand, so these topics appear only as layers.
- **Investment detail.** The Clean Investment Monitor does not split cells from components, or EV assembly from
  components. Grid equipment has no investment or capacity series, and battery storage deployment investment looks
  under-covered in India.

**Method issues the memos disclose.** NEIS should decide these before or during the review.
- **HS 850790.** The battery-parts basket underpins the US Components Preserve call and the US share of about 30% of
  world component supply (open decision S05).
- **HS 2812.90.** This code, mostly NF3, sits in the Solar, Wind and Grid Refining baskets and inflates South Korea's
  refining exports (S11).
- **Chip trade codes.** Japan's and South Korea's wafer and cell positions rest on codes shared with chips (HS 3818,
  8486).
- **Basket scope.** Several baskets are broader than their technology. EV assembly includes non-plug-in hybrids.
  Rare-earth refining trade is led by Myanmar concentrates, because HS 2846.90 is read at the refining step. The
  transformers step spans switchgear, cables and parts.
- **Inconsistent measures across steps.**
  - At extraction, the control measure and the trade and production shares disagree.
  - The allied division table's world shares (`allied_world_share`, `coercive_world_share`, and in places
    `leader_share`) do not match the steps' own shares. The memos avoid quoting them.
  - The trusted share of a step changes with the viewpoint economy's trust screen. India's screen counts Russia
    differently from South Korea's, which changes the oil and gas calls.
- **Inconsistent layer calls.**
  - Control-software layers (telematics, inverter firmware, grid control, meters) read Secure only where China
    supplies a large share of the economy's hardware imports. They read Watch for the United States and Germany.
    S02, S04 and S06 flag this as the most contestable rule in the sector.
  - The US magnet and separation layers are classified differently in the EV and Wind steps (S03).
- **Thin evidence behind some calls.**
  - Wind materials refining reads Catch Up for many economies on a position of 0 with adjacent-step support only.
  - Polysilicon reads Watch for every core member and partner, on a basket where China's export share is small.
  - Nuclear cells are thin, with need capped at the floor.
  - Conversion and enrichment positions rest on trade in uranium compounds.
- **Shock-test scope.** The AIB shock removes Chinese supply only. It does not test Russia, the supplier that matters
  for enrichment (S05, C04).
- **Policy measure scope.**
  - The measure is a rank within each economy, so it cannot compare effort across economies. It omits stockpiles and
    long-term contracts, and EU-level policy.
  - The 103 Institutional Atlas corrections to US mappings are not applied (I04).
  - Programme status is not mapped to durability (P01).
- **Unrecorded coverage.** FORGE, the successor to the Minerals Security Partnership, is not credited in the
  agreements layer (I01/I02).
- **Manganese demand.** The projection depends on the IEA base-year choice (S07).
- **Electrolysers.** The ETP "Europe" share is filed as the EU (decision item 9).
- **Fragile choices.** Robustness tests mark several headline calls fragile or sensitive: South Korea's battery cells,
  Indonesia's battery refining, the US and German grid Preserve calls, and Japan's EV calls. The memos say so where
  they rely on them.

**Suspect values in the Explorer's shipped data.** The cross-memo review found these; the memos no longer rely on
them, and they should be traced in the Explorer pipeline.
- **US battery components and Japan/Korea import shares:** the US share of world component supply equals China's
  share of US component imports (0.301), and Japan and South Korea share a China import share of 0.766. A check of
  all 3,874 country cells finds the first kind of match in only 2 cells, which chance predicts at three-decimal
  rounding, so these are probably coincidences rather than errors (see METHOD_QUESTIONS.md, Q19).
- **Mexico:** solar deployment investment of US$40.6 billion in 2025 on the Sector page, against US$53.7 billion
  for the United States. The Clean Investment Monitor mapping needs checking.

**Fact-layer gaps reported by the writers** (candidates for the next generator version):
- Facts for capacity by owner nationality.
- Facts for Policy Strength and the federal spending tracker.
- A fact for the trusted-network tier.
- EU-bloc observations (`o.*.EUU`).
- AIB nodes without keys, such as Digital grid/GETs.
- A Russia-removal shock.
- Exhibits:
  - a layer-by-economy matrix;
  - a choice matrix spanning several technologies at one stage;
  - country-level investment trends;
  - a trade-versus-production contrast;
  - an option to label every Secure and Catch Up point in the scatters.

## 2. Changes to memo infrastructure

Everything is new and additive. No existing memo, brief, bundle or Explorer page changed.

| File | What it does |
|---|---|
| `config/expert_review_memos.yml` | Public memo registry: ids, reconciled titles, scope, comparison sets, Explorer links |
| `R/expert_memos/erm_data.R` | Tidy tables from the shipped bundles (posture core and detail, sector OSB, AIB, robustness) |
| `R/expert_memos/erm_facts.R` | The fact layer: key, display, unit, year, source and basis for about 90,000 values; half-up rounding |
| `R/expert_memos/erm_charts.R` | Nine exhibit types in the Explorer's choice colors; each returns its own units, year, definitions and sources |
| `R/expert_memos/erm_doc.R` | Placeholder resolution, automatic numbered references, lint, print HTML, Word structure |
| `scripts/83_build_expert_review_memos.R` | The build (`--facts`, `--render`, `--lint`, `--ids`) |
| `scripts/utils/expert_memos_io.R` | Rendering and files. Reuses the country-brief helpers for Edge PDF and the Python runner |
| `scripts/utils/expert_memo_docx.py` | Word builder: review designation in the header, page numbers, editable tables and figures |
| `scripts/utils/expert_memo_facts.py` | Key lookup for authors |
| `docs/expert_review_memos/` | README (workflow, key families, title reconciliation), sources, rendered memos and figures, facts used per memo, reviewer template, this report |
| `tests/testthat/test-expert-memos.R` | Unit tests for the pure functions |
| `qc/private/expert_review_reviewers.yml` | Reviewer assignments, questions and issues. Git-ignored and never committed |

**Reused rather than rebuilt:**
- the OSB decoder (`R/dashboard/dash_osb.R`);
- the country-brief PDF and Python helpers (`scripts/utils/country_memos.R`);
- the brief's lint vocabulary and choice colors (`config/country_brief.yml`);
- the shipped country briefs, partnership memos and compact memos, as sources of findings;
- the review release's robustness classes.

There is no reviewer portal, authentication or feedback database.

## 3. Regenerating

See the README. In short: run `scripts/83_build_expert_review_memos.R --facts`, then `--render`, after any Explorer
re-export. A fact key that disappears fails the build. Compare `docs/expert_review_memos/facts/<ID>.facts.csv` to
see which values moved, then re-read the prose that interprets them.
