# Tariff faced by each supplier in each import market

What tariff does a supplier pay in a market, and is that more or less than its rivals pay? One row per importer x supplier
x technology x supply-chain stage. It is descriptive: nothing here feeds the indices, the posture engine or the
partner recommendations.

- Code: `R/strategic_position/tariffs_faced.R` (pure), `scripts/69_build_tariffs_faced.R` (IO),
  `scripts/fetchers/wits_tariffs.py` (download).
- Settings: `config/tariffs_faced.yml`. Reference data: `data/reference/tariff_importers.csv`,
  `tariff_preference_groups.csv`, `tariff_newer_agreements.csv`.
- Output: `tariffs_faced_cells.{rds,csv}` in the outputs directory; checks in `diagnostics/tariffs_faced/`.
- Tests: `tests/testthat/test-tariffs-faced.R`.

## Two bases, never mixed

| `basis` | Importers | What it is |
|---|---|---|
| `baseline` | all in `tariff_importers.csv` that WITS serves | The MFN rate, or the supplier's preference when lower. UNCTAD TRAINS through World Bank WITS. |
| `us_collected` | United States | Duty collected over customs value in the latest Census month (Trade War Tracker files), so it includes the 2025-26 actions. |

**The baseline is a picture of standing trade agreements, not of today's border.** TRAINS has preferences up to 2021 for
most importers and MFN rates up to 2023 (`importer_vintage.csv`). Ordinary rates can also have moved since (Brazil has been raising
its electric vehicle duty). It has no 2025-26 action by anyone: no US, Chinese,
Canadian, Mexican or EU surcharge, retaliation, safeguard, anti-dumping or countervailing duty. For the United States, use
`us_collected` for the present. For other importers there is no current counterpart here; the WTO-IMF Tariff Tracker has
one but needs a login.

## Measures

With `w_h` the importer's imports of code `h` from everyone in the trade year:

- `tariff`: the supplier's rates over the cell's codes, weighted by `w_h`. The weights are the same for every supplier.
  Two suppliers therefore differ only by their rates, and a tariff that stops trade does not weigh itself out.
- `tariff_rivals`: what the other suppliers of each code pay, each weighted by its sales, averaged with `w_h`.
- `margin` = `tariff_rivals` - `tariff`, over the codes where both are known. **Positive means the supplier enters at a
  lower tariff than its rivals.** In percentage points.
- `tariff_china`, `margin_china`: the same against China alone.
- `preferred`: share of the cell's weight on which a preference, not MFN, sets the rate (baseline only).
- `coverage`, `coverage_rivals`, `coverage_china`: share of the cell's imports the figure rests on. Under `min_coverage`
  the figure is blank.
- `may_overstate`: why the baseline may be too high for this pair: an agreement in force in or after the importer's preference
  year, a developing-country scheme whose membership is unconfirmed, or (`raised`) an MFN rate that has gone up since. A code that was
  duty-free in the preference year lists no preference, so when the duty later rises (solar modules in India, 2022) the
  baseline charges it to partners whose agreement may exempt them.

`margin` can differ from `tariff_rivals - tariff` when a supplier is the only seller of some codes.

## Rules

- **The EU is one importer** (`EUN`). Trade inside it is not an import and its members are not rivals there. EU members
  are separate suppliers everywhere else.
- **Preference groups.** WITS gives rates for groups (ASEAN, EFTA) without their members, and leaves many groups unnamed.
  `tariff_preference_groups.csv` says who belongs to each and on what basis. `member` groups are applied, `possible` ones
  only raise `may_overstate`, `unresolved` ones are listed in `unresolved_groups.csv` and not applied.
- **Left out as importers.** Israel: its WITS file lacks the EU, EFTA and other agreements, so the baseline would be wrong
  for most suppliers. Switzerland: it abolished industrial tariffs on 1 January 2024, after the latest WITS year.
- **Old preference years.** Malaysia's preferences are from 2014, Mexico's from 2018, Egypt's from 2019 and Saudi Arabia's
  from 2020. `tariff_newer_agreements.csv` starts with the CPTPP (December 2018), so agreements Malaysia signed between 2014
  and then are not flagged.
- **US reciprocal deals of 2025-26 are not flagged.** The United States announced agreements with several partners,
  Malaysia, Indonesia, Viet Nam and Thailand among them, that would cut the tariffs US goods face there. They are not in the
  WTO list and their status was not checked. Check them before quoting a US handicap in those markets.
- **Preferences are assumed used.** Rules of origin and paperwork make some exporters pay MFN anyway.
- **New HS codes.** The 2021 schedules use HS2017. A code created by HS2022 takes the preference of its parent
  (`code_parents`), and its MFN rate where no later MFN schedule lists it.
- **Imports** are the importer's own declarations for the trade year, or its suppliers' (x 1.06) when it reported none.
- **US collected duties leave out anti-dumping and countervailing deposits**, which are large for solar and some batteries
  (`docs/us_trade_restrictiveness.md` adds them). They use the data month, or the last three months pooled when a supplier shipped nothing of a code
  that month. A code with no shipments in three months has no rate, so a prohibitive duty can show up as low coverage, not
  as a high tariff. The EU is one partner in the source; each member carries its rate.
- A code filed under two technologies counts in both.

## Running it

```
python -I scripts/fetchers/wits_tariffs.py data/reference/energy_hs6_master.csv data/reference/tariff_importers.csv data/raw/wits_tariffs
Rscript scripts/69_build_tariffs_faced.R
```

The download needs no key and resumes where it stopped. Publish derived figures with the attribution "UNCTAD TRAINS via
World Bank WITS", not the raw rows.
