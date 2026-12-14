# Ad-hoc data sources: inventory and integration plan (2026-12-04)

Scope: every external dataset pulled for chart work, memos and side modules since the input manifest
(`config/raw_inputs_manifest.yml`, about 100 entries on main `cc607a00`) was last regenerated. I compared
each worktree's `data/raw` and its unmerged scripts against that manifest. Sources already on main
(Ember China exports, USPTO, IEA RD&D, Climate TRACE, ILO, OECD CRS, OCI, DESTA, GSP, Red Book, EIA
international) are counted as integrated and not listed.

## 1. What has been added, by theme

### A. Tariffs, trade barriers and trade actions (the fences)

| Source | Where it lives | Pulled for | Status |
|---|---|---|---|
| WITS TRAINS applied bilateral and MFN tariffs, HS6 | `osi-worktrees/estrong/data/raw/energy_strong_external/tariffs` | Energy Strong memo (G20 ex-China/Russia) | branch unpushed |
| WTO RTA database (`wto_rta_all.xlsx`, RTA-IS) | estrong; also YIR `04_trade` | Energy Strong, Year in Review | unpushed |
| Trade War Tracker statutory rates / TRI | main `scripts/fetchers/trade_war_tracker.R`, data in `tri` | US TRI (PR #347), fence explainer | code on main, **not in manifest** |
| PIIE US-China and US-India retaliation tariffs; WITS tradestats | `tri/data/raw/china_retaliation_tariffs` | TRI regressions | PR #357 / uncommitted |
| WITS US export tariffs (TRN) | `tri/data/raw/wits_us_export_tariffs` | TRI regressions | uncommitted |
| Federal Register: Section 301 four-year review, forced-labour 301 (2026), USTR 301 excess-capacity notices (2026-11-25) | `tri/data/raw/china_301_four_year_review`, `s301_forced_labour_2026`, `ustr_301_secp_2026-11-25` | 301 scenarios | PDFs/text, uncommitted |
| China export-control imports (Comtrade on controlled HS lines) | `osi-worktrees/regs/data/raw/export_controls` | AIB regression #3 | uncommitted |
| Comtrade US bilateral, US monthly, world monthly, US partner 2024 | `tri/data/raw/comtrade_us_*`, `comtrade_world_monthly` | fence explainer | duplicate pulls of what the dyad/monthly pulls already hold |

### B. Subsidies and public spending (the Policy step)

| Source | Where | Pulled for | Status |
|---|---|---|---|
| G20-17 + EU + China subsidy-value ledgers (20 folders: national grant registries, ARENA, AU GrantConnect, etc.) | `osi-worktrees/ausub/data/raw/*_subsidies` | Subsidy-value ledgers, YIR 05 | 7091b00e, unpushed |
| USAspending awards, File C award financials, DEFC codes; Treasury tax-expenditure tables | `osi-worktrees/fedspend/data/raw/federal_spending` | Federal spending tracker | 287fa4c8, unpushed |
| FRED FX and deflators; IMF WEO NGDPD | ausub, YIR | currency and real conversions | ad-hoc |
| OECD QuIS / FFS / GBARD / COFOG (SDMX) | memory notes only | fiscal-support QC | not staged |

### C. Power systems, demand and prices (Deploy and cost)

| Source | Where | Pulled for |
|---|---|---|
| IEA WEO 2026 Table A16 electricity demand; IEA Electricity 2026 and its mid-year update; IEA Energy and AI; NTCSA South Africa outlook | `estrong/.../electricity_demand` (CSV extracts of PDFs) | Energy Strong |
| Ember monthly generation (full release) and yearly | YIR 01/02/03, Japan charts, `R/charts/china_activity_indicators.R` | YIR, Japan, China cards |
| EIA-860M (generators), EIA-861M (sales), EIA-930 (hourly demand), EIA retail electricity and gas prices | YIR `02_ai`, `03_abundance` | YIR |
| Census value of construction put in place (data centres); LBNL data-centre report | YIR `02_ai` | YIR |
| Eurostat household and non-household electricity prices (nrg_pc_203/205); METI EGC (Japan retail); KPX EPSIS (Korea); IEA world energy balances | YIR `03_abundance` | YIR |
| AEMO ISP and connection queues, LBNL Queued Up, DCCEEW, EIA MER | `charts/baaja_aus_us/data/raw` | BAAJA explainer |

### D. Macro, markets and corporate

| Source | Where | Notes |
|---|---|---|
| Yahoo Finance prices (EIS index constituents, KOSPI, SK hynix) | `data/raw/equities`, `R/charts/eis_equities.R`, `korea_ai_boom.R` | terms bar redistribution |
| Nasdaq Global Indexes (SOX, country tech indexes) | YIR `02_ai` | cite values only |
| SEC EDGAR XBRL capex (hyperscalers) | YIR `02_ai` | public domain |
| SEMI/SEAJ equipment billings | YIR `02_ai` | hand-entered |
| IMF WEO, OECD quarterly national accounts, Bank of Japan time series | Japan/Korea chart modules | |
| FRED (Brent, gas benchmarks, CPI, S&P 500 under a 10-year licence window) | YIR | |
| Atlas GraphQL API | Japan/Korea modules | duplicates the staged Atlas files |

### E. Curated event and agreement tables

Hormuz event timeline (YIR 01), 2026 agreements (`yir_agreements_2026`), and the NEIS partnership
evidence and agreement tables copied into YIR 04. Every row cites a source URL.

## 2. What is wrong with the current state

1. **At risk of loss.** Most of this sits in unpushed or uncommitted worktrees (ausub, fedspend,
   estrong, regs, tri, yir). Worktrees were already deleted once for disk space (2026-11-20), and
   `data/raw` is SharePoint-synced and shared, which has reverted files before.
2. **Three provenance formats.** The manifest (main), YIR's `data/sources.csv` (69 rows, with licence,
   retrieved/published dates, coverage, units, limitations), and loose `SOURCES.txt`, `access_log.csv`
   and `sources/*.md` files. The manifest has an optional `licence` field but no redistribution flag,
   coverage or retrieval date.
3. **Discovery doesn't see these sources.** `scripts/01` finds inputs only where live scripts read them
   through the raw-input helpers. Chart subprojects (`charts/*`), `scripts/fetchers/trade_war_tracker.R`
   and anything read through a config path never reach the manifest.
4. **Duplicate pullers.** Comtrade has at least six separate clients (dyads, monthly, bulk, tri, regs,
   Japan/Korea). Ember monthly is pulled three times, FRED twice, WITS twice. Each has its own cache
   and vintage, so two charts can cite different numbers for the same flow.
5. **No key mapping.** Few of these are keyed to the framework's grid (ISO3 x technology x stage, or HS6
   basket), so they can't feed the engine or the Explorer without per-chart glue.

## 3. How to integrate them systematically

### Step 1: one source register (small PR, no data changes)

Done in the PR that adds this document: see `docs/source_register.md`. Sources the manifest cannot
hold go in `config/source_register.yml` instead of the manifest itself, so the ingest step never tries
to stage them. The plan as first written:

- Make YIR's `sources.csv` schema the standard and add its fields to the manifest entry: `licence`,
  `redistribution` (`open` / `cite_only` / `internal`), `retrieved`, `published`, `coverage`, `units`,
  `limitations`, and `consumers` (`engine`, `explorer`, `chart:<project>`).
- Let `scripts/01` also merge any `charts/*/data/sources*.csv` and `docs/**/sources*.csv` it finds, so
  chart projects register without touching the engine. Add a drift test so that a `data/raw` folder
  with no register row fails CI.
- Register Trade War Tracker by hand (fetched on main, missing from the manifest).

### Step 2: shared fetchers (extends `scripts/fetchers/`, already 12 fetchers on main)

- One fetcher per source family, writing `data/raw/<source_id>/` plus `access_log.csv` and
  `SHA256SUMS.txt` (the pattern `tri/china_retaliation_tariffs` already uses). Parsers stay pure in `R/`.
- Priority: a single **Comtrade client** keyed on (flow, frequency, reporter, partner, code, period),
  which retires the six ad-hoc pullers; then **FRED**, **Ember**, **WITS**, **EIA**, **Eurostat**.
- Hand the outputs to the change layer's input store (slice 3, PR #374), so each source gets vintages
  and shows up in "What changed?".

### Step 3: promote by framework slot (Need → Prize → Position → Choice → Policy)

Tier 1, fills a known gap in the engine:

| Source | Framework slot | Why |
|---|---|---|
| WITS applied bilateral HS6 tariffs + WTO RTA | **Fences**, and the Compete export-market test | Fences today are NIPO measures plus the US-only TRI. WITS covers every G20 importer, so the TRI can become a country x tech x stage tariff wall for any market. |
| Federal Register 301 actions | **Fences** (US) as dated measures with HS lists | Gives the TRI an auditable event ledger, and gives the change layer dated events. |
| Subsidy-value ledgers + federal spending tracker | **Policy** / Industrial Policy Strength, Policy against strategy | Swaps NIPO measure counts for dollar values. The ledgers are already keyed to tech x stage. |
| China export-control imports | **Supply depth**: the export-control ledger (PR #382) | Same concept, built twice. Merge into one ledger. |
| WEO A16, IEA Energy and AI, Ember, EIA-930 demand | **Need**: `future_demand`; the deployment case **demand** tag | Today BNEF NEO feeds only the climate case, and the demand case has no electricity-demand input. |
| Eurostat, EIA, METI and KPX power prices; IEA balances | **Prize/Position**: `cost_competitiveness` | Today this is LCOE only, which leaves out delivered industrial power prices. |

Tier 2, Explorer context (shown, not scored):

- **Country page "macro and markets" strip**: IMF WEO, OECD QNA, BoJ, FRED FX (all open).
- **Events timeline** in the change layer: Hormuz events, 2026 agreements, 301 actions. Agreements go
  to the agreements layer (PR #354), which already has the schema.
- **Chart of the Day**: any registered `open` source with ISO3 keys can become a template. Power prices,
  data-centre demand and monthly generation are the easiest additions and help with the "over-indexes on
  trade" mix target.

Tier 3, keep chart-only: Yahoo Finance, Nasdaq indexes, the S&P 500 via FRED, SEMI hand entries,
SEC capex, AEMO queues. Their licences or single-country scope keep them out of the Explorer bundle.

### Step 4: a promotion checklist (copy into each PR)

1. Registered, with licence and redistribution set.
2. Reproducible fetcher, with access log and checksums.
3. Keys mapped: ISO3 (and TWN as S19), tech x stage via the basket or crosswalk, vintage year.
4. Missing stays NA, never 0 (the IPS "unknown != 0" rule).
5. Unit tests on the parser. Golden-case impact checked and re-approved if the engine moves.
6. Bundle-budget check (Country data is at 15.99 of 16 MB) before anything is exported to the Explorer.

## 4. Suggested order

1. Push or commit the at-risk branches (ausub, fedspend, estrong, regs, tri, yir), code only. Raw data
   stays out of git.
2. Register PR (Step 1).
3. Comtrade client + FRED/Ember fetchers (Step 2).
4. WITS tariffs into Fences, generalising the TRI beyond the US.
5. Subsidy dollars into IPS / Policy.
6. Power demand and prices into Need and cost competitiveness.
