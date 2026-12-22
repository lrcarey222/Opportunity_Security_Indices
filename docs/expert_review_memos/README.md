# Expert review memos

Eleven analytical memos, drawn from the Allied Industrial Base Explorer's shipped data, for external expert review
(six sector memos, five country memos). They replace the dedicated QC interface for this round: each expert gets one
memo matched to their expertise and a common questionnaire. The memos are research products, not software documentation.

| Path | What it is |
|---|---|
| `config/expert_review_memos.yml` | Public registry: ids, reconciled titles, scope, comparison economies, Explorer links |
| `docs/expert_review_memos/src/<ID>.md` | The analytical source of each memo (versioned): prose with `{{fact}}` keys and exhibit blocks |
| `docs/expert_review_memos/rendered/<ID>.md` | The rendered memo with every value filled in (versioned; no personalized question) and its figures |
| `docs/expert_review_memos/facts/<ID>.facts.csv` | Every fact the memo quotes, with year, source and basis (versioned) |
| `outputs/expert_review_memos/<ID>/` | Reviewer files: `.pdf`, `.docx` (tracked changes and comments), `.html`, `.md`, figures, lint and checks (git-ignored) |
| `outputs/expert_review_memos/manifest.csv` | One row per memo: words, pages, exhibits, references, facts, data and method versions, check counts |
| `outputs/expert_review_memos/outreach_manifest.csv` | Built only when the private reviewer file exists (git-ignored) |
| `qc/private/expert_review_reviewers.yml` | Reviewer names, organizations, expertise, personalized question, internal status (git-ignored; template below) |
| `R/expert_memos/` | Pure functions: data tables (`erm_data.R`), facts (`erm_facts.R`), exhibits (`erm_charts.R`), document assembly and lint (`erm_doc.R`) |
| `scripts/83_build_expert_review_memos.R` | The build; IO helpers in `scripts/utils/expert_memos_io.R`, Word builder `scripts/utils/expert_memo_docx.py` |

## Regenerating the memos

```powershell
$env:OPSI_CONFIG = "config/config.example.yml"   # if config/config.yml is absent
Rscript scripts/83_build_expert_review_memos.R --facts
Rscript scripts/83_build_expert_review_memos.R --render
```

`--render --ids S01,C03` renders a subset; `--lint` resolves and lints without drawing or rendering. Inputs are the
bundles in `dashboard/public/data` (posture, sector, aib, review), so after any Explorer re-export the memos update by
re-running the two commands: every number is re-read from the new data, and a fact key that no longer exists fails the
build. Prose that interprets numbers must still be re-read after a data change (the `facts/<ID>.facts.csv` diff shows
which values moved). PDF needs Edge or Chrome (`--edge`); Word needs python with python-docx and pypdf (`--python`).

Each memo's provenance line records the Explorer data release, the posture run and date, the AIB model run and date,
the repository commit of the method, and the generation date.

## Writing a memo source

- Front matter carries `subtitle` (a one-line thesis).
- Sections `## A.` to `## F.` follow the sector or country template of the brief (lint fails without them).
- Every number is a fact: `{{key}}`, `{{key|cap}}` or `{{key|lower}}`. Find keys with
  `python -I scripts/utils/expert_memo_facts.py '<regex>'`. A bare digit in prose is a lint warning; years, exhibit
  numbers, HS codes and "0-100" are allowed.
- References are generated: each paragraph, list item and table gets the numbered sources of the facts it uses. A
  sentence resting on a method or curated input rather than a fact can cite a registry source with `[[src:id]]`
  (`posture`, `division`, `aib`, `robust`, `comtrade`, `yf_nodes`, `policy`, or any Sector-page source id). No other
  citations: the memos cite only sources registered in the Explorer.
- Exhibits are YAML blocks fenced as ```` ```exhibit ````: `type`, its parameters, a conclusion-oriented `headline`,
  an `interpretation`, an optional `note` and `definitions`. Units, reference year, definitions and sources are added
  by the exhibit function. Types: `supply_structure` (tech), `capacity_shift` (item), `investment_trend` (item),
  `choice_matrix` (tech, countries), `country_map` (iso3), `value_position` (iso3), `mineral_demand` (minerals),
  `policy_capability` (iso3), `import_exposure` (iso3).
- Label judgments: *NEIS judgment:* for analytical conclusions beyond the data, *Hypothesis for review:* for claims the
  Explorer cannot test. Announced capacity and scenario projections must be worded as such (lint checks the paragraph).
- Keep the four distinctions of the brief: import dependence is not vulnerability; manufacturing capacity is not
  capability; announced investment is not commercial viability; US classifications are labelled as US-oriented.

### Fact key families

| Prefix | Meaning | Example |
|---|---|---|
| `c.<ISO>.<tech>.<stage>.<field>` | A cell: `choice`, `need`, `siv`, `cp`, `share`, `yard`, `conf`, `robust`, `alignment`, and for memo economies the drivers `import_dependence`, `top_supplier(_share)`, `china_import_share`, `coercive_world_share`, `trusted_world_share`, `home_share`, `reconstitution`, `substitutability`, `partners`, `policy_priority`, `policy_alignment`, `export_share`, `rca`, `exports`, `reason`, `prize_note` | `c.JPN.nuclear.assembly.cp` |
| `k.<ISO>.<choice>` | Count of an economy's steps by choice (`k.<ISO>.robust.<class>` by robustness) | `k.JPN.catch-up` |
| `l.<ISO>.<tech>.<layer>.<field>` | A named layer (yard unit): `label`, `choice`, `yard`, `step` | `l.USA.batteries.li-chemicals.yard` |
| `d.<tech>.<stage>.<field>` | Allied division of labour: `leader(_share)`, `primary(_share)`, `backup_1/2`, `redundancy`, `basis` | `d.batteries.refining.primary` |
| `n.<tech>.<stage>.<choice>` | Count of core members and partners with that choice; `n.trusted_core_partner` | `n.batteries.assembly.catch-up` |
| `s.<item>.<measure>.<year>[.bloc].<field>` | Sector-page concentration: `world`, `china`, `core`, `partner`, `trusted`, `rest`, `top1(_share)`, `top3_share`, `hhi`, `growth` | `s.solar-assembly.manufacturing-share_now.2025.china` |
| `o.<measure>.<item>.<year>.<ISO>` | One economy's observation (EUU = EU bloc; `WLD` for prices) | `o.manufacturing-share_now.batteries-assembly.2025.USA` |
| `r.<measure>.<item>.<year>.<rank>[.value]` | Top-five economies | `r.manufacturing-share_2030.batteries-assembly.2030.2` |
| `a.node.<id>.<field>` | AIB node: `cls`, `reason`, `label`, `gap`, `world_removed`, `allied_removed`, `demand_removed`, `restored` | `a.node.lithium-chemicals.gap` |
| `a.role.<compact>.<ISO>[.functions]` | AIB strategic-compact role | `a.role.SC-SOLAR.JPN` |
| `m.<mineral>.<scenario>.<year>[.<end use>]`, `m.<mineral>.steps.x<year>` | IEA clean-technology mineral demand and multiples of 2025 | `m.lithium.steps.x2035` |
| `x.*` | Bundle metadata | `x.posture_date` |

## Title reconciliation with the Explorer

The Explorer's technologies are Batteries, Coal, Electric Grid, Electric Vehicles, Gas, Geothermal, Green Hydrogen,
Nuclear, Oil, Solar and Wind, each in six stages; its economies do not include the EU as a strategy unit. The requested
titles are kept, with these scope notes (also in the registry):

| ID | Requested title | Explorer scope | Change |
|---|---|---|---|
| S01 | Global Batteries and Battery Materials | Batteries (six steps) and the battery minerals | None |
| S02 | Electric Vehicles and Automotive Industrial Capabilities | Electric Vehicles (six steps) | "Automotive capabilities" beyond the EV chain are not in the Explorer; the exploratory Industrial Capability Space module is not on main and is not used |
| S03 | Critical Minerals and Rare-Earth Supply Chains | Extraction and Refining stages across technologies; the mineral axis; the Critical Minerals compact memo | No Critical Minerals technology exists; rare earths are EV and Wind Refining |
| S04 | Grid Equipment and Advanced Grid Technologies | Electric Grid; advanced technologies through named layers (grid-control software, HVDC control, smart meters, inverter firmware, large power transformers) | No separate advanced-grid technology |
| S05 | Nuclear Energy and Advanced Reactor Supply Chains | Nuclear; advanced reactors through the HALEU, LEU and fuel-assembly layers | No advanced-reactor design inventory |
| S06 | Solar PV Manufacturing | Solar | None |
| C01, C03-C05 | United States, Japan, South Korea, India | Country page and brief of each economy | None |
| C02 | European Union | EU bloc where the Sector page aggregates it; member-state choices; the US-EU partnership memo | No EU-level choice is computed or implied |

## Reviewer file (private)

`qc/private/expert_review_reviewers.yml` (git-ignored; copy `reviewers.template.yml` from this folder). When present,
the build puts each memo's personalized question in the reviewer copy and writes `outreach_manifest.csv`. The
versioned `rendered/` copies never carry it.
