# Political profile of battery portfolios (reporting layer, 2026-12-20)

**What it is.** A political profile of each solved battery portfolio and trade regime:
- **who gains:** plants, jobs, investment and federal dollars;
- **who pays:** the tariff costs passed to buyers;
- **who is exposed:** the US EV assembly lost in a China cutoff.

Each is reported by state and 119th-Congress district, with measures of how broad and durable the support base is.

**Reporting only.** Nothing here feeds the optimiser, so the cost and security results stay politically neutral. A future version could add explicit constraints, such as "at least N states", with their cost shown. An objective weight on political breadth is not recommended.

## How it works

| Step | Script | What it does |
|---|---|---|
| 1 | `scripts/66_build_political_geo.R` | Places every plant in the battery pipeline (`research/pipeline_plants.csv`) and every EV assembly plant in a district. Records each House member's party and each state's senators. |
| 2 | `scripts/67_portfolio_political_profile.R` | Reads the solved portfolios and the trade-regime effects, and writes the profile tables. |

The functions are pure and live in `R/political/pm_political.R`; tests are in `tests/testthat/test-political-profile.R`.

### Who gains (`gains_<dataset>.csv`, `breadth_<dataset>.csv`)

- **What counts.** Portfolio rows count when they are US-located (`delivery == "domestic"`) and cost money or create jobs. Committed pipeline additions at zero cost are excluded, because they are not caused by the policy.
- **Not sited.** Allied offtake, partner plants and stockpiles are reported in one "abroad/national" row.
- **Siting rules.** The model's programmes are generic (for example, "the k-th LFP cell CfD plant"), so new plants are placed by a rule:

  | Rule | Where new plants go |
  |---|---|
  | `cluster` (central) | In proportion to each district's existing and pipeline output of that stage and chemistry (2035 expected output). New plants follow today's clusters. |
  | `spread` | Equally over every district that has a plant of that stage. |
  | `concentrated` | All in the district with the most output. |

  If no plant matches the chemistry, the rule falls back to all plants of the stage. If the stage has no plants at all, it falls back to every site.
- **Ranges.** Read district-level results as a range across the three rules. State-level results are firmer.
- **Breadth measures:**
  - the number of states and districts;
  - the concentration of investment across states (HHI), and the top state's share;
  - the share of investment in districts held by Republican, Democratic and other members (independent or vacant seats), and the share sited only to a state;
  - the number of senators, by party, from states with a plant;
  - EV value protected.

### Who pays (`who_pays.csv`)

- **Source.** The PV buyer cost of each trade regime's duties, from `trade_effects_*.csv` (2030 and 2035, on the trade module's PV convention).
- **Split.** EV buyers' cost is allocated by EV share, and storage buyers' cost by utility-scale storage share (`state_allocation.csv`).

### Who is exposed (`exposure_<dataset>.csv`)

- **What is allocated.** EV value and vehicles lost in a 2035 cutoff, as solved and with no new policy (`outcomes.csv`, the EV value term).
- **To states** by share of US EV production.
- **Within a state** to districts in proportion to the output of its assembly plants.

## Data

| Input | Source | Licence |
|---|---|---|
| District boundaries, 119th Congress | Census cartographic boundary file `cb_2024_us_cd119_500k` | Public domain |
| Places and counties, used to geocode plant cities | Census `cb_2024_us_place_500k`, `cb_2024_us_county_500k` | Public domain |
| House members and senators, with party | `unitedstates/congress-legislators` `legislators-current.csv` | CC0 |
| Sites that are not Census places (unincorporated sites, townships) | `config/portfolio/pilot_us/political/site_aliases.csv` maps them to counties | [S] per row |
| EV and storage shares by state, EV production by state, EV assembly plants | `research/political_allocation_data.md` | per source |

The raw files sit in `data/raw/political/`, which is git-ignored. Download them as follows:

```
curl -O https://www2.census.gov/geo/tiger/GENZ2024/shp/cb_2024_us_cd119_500k.zip     # unzip to cd119/
curl -O https://www2.census.gov/geo/tiger/GENZ2024/shp/cb_2024_us_place_500k.zip     # unzip to place/
curl -O https://www2.census.gov/geo/tiger/GENZ2024/shp/cb_2024_us_county_500k.zip    # unzip to county/
curl -O https://unitedstates.github.io/congress-legislators/legislators-current.csv
```

Members are as of the download date. Re-run scripts/66 after special elections. Two seats were vacant on 2026-12-20 (FL-20, TX-23).

## Results (central dataset `pilot_battery_chain`, 1-year cutoff, 2035)

Updated 2026-12-24 for the settled battery model ([STOCKPILE_AND_CAR_VALUE.md](STOCKPILE_AND_CAR_VALUE.md)).

### Who gains: 80% cells by 2035 ($20.0bn federal PV)

| | `cluster` (central) | `spread` | `concentrated` |
|---|---|---|---|
| States with a funded US plant | 12 | 14 | 3 |
| Districts | 20 | 23 | 3 |
| Top state (share of investment) | MI (24%) | MI (22%) | OH (51%) |
| Investment in Republican-held districts | 83% | 77% | 100% |
| Investment in Democratic-held districts | 2% | 14% | 0% |
| Investment sited only to a state | 14% | 9% | 0% |
| Senators from states with a plant (D / R) | 9 / 15 | 11 / 17 | 1 / 5 |

- **What the money buys at home.** $16.1bn of the $20.0bn is US-sited, buying about $8.3bn of investment and 3,300 direct jobs. The remaining $4.0bn is allied offtake and stockpiles.
- **Where it lands.** Michigan, North Carolina, South Carolina, Ohio and Indiana take 75% of the investment. The largest districts are NC-10, OH-15 and MI-07, all Republican-held.
- **The state-only share is South Carolina.** An unidentified LFP cathode project there (GCIM F000414) has no city, so that investment counts for SC but not for any district.
- **By Senate delegation:** 61% of the investment is in states with two Republican senators, 30% in states with two Democratic senators and 10% in split states.
- **Smaller portfolios reach fewer states.** 50% cells by 2035 reaches 4 states. The expected-value EV optimum ($3.3bn) funds US precursor plants in one state, Kentucky, plus a stockpile.

### Who pays: tariff buyer cost (PV, 2027–52)

| Regime | Total | Largest states ($bn) |
|---|---|---|
| Current duties | $74bn | CA 20.0, TX 17.3, AZ 5.8, FL 2.9, NV 2.1 |
| Cells only | $61bn | CA 16.3, TX 15.6, AZ 5.2 |
| Storage LFP only | $59bn | TX 16.0, CA 15.5, AZ 5.3 |
| Excess-capacity 301 | $89bn | CA 24.2, TX 20.4, AZ 6.8 |

- **It is mostly storage buyers in the Sun Belt grids.** Texas, California and Arizona hold 72% of storage capacity.
- **By Senate delegation,** 61% of the current-duty cost falls in states with two Democratic senators and 36% in states with two Republican senators.

### Who is exposed: EV value lost in a cutoff, with no new policy ($15.1bn)

- **By state:** California $6.3bn (Fremont), Texas $3.0bn (Austin), Georgia $1.3bn, Michigan $1.2bn, Illinois $0.8bn, South Carolina $0.7bn.
- **By district:** 81% of the exposed value is in Democratic-held districts, led by CA-14 (Tesla Fremont), TX-37 (Tesla Austin), MI-13 and IL-17. The rest is in Republican-held districts in Georgia, South Carolina and Tennessee.

### What it says

**The coalitions don't line up.**
- **Plants:** the plants that battery security policy funds sit mostly in Republican-held districts in the Midwest and Southeast.
- **Costs:** tariff costs fall mostly on storage and EV buyers in California, Texas and Arizona.
- **Cutoff exposure:** the EV output at risk is concentrated in a few Democratic-held districts with Tesla plants, plus the Southeast.

So a subsidy-led portfolio (CfDs for cells and cathode) builds a broad Republican-district constituency of about 12 states, while tariffs spread their cost over large states and concentrate it on storage buyers. The cheapest EV-protection portfolio (US precursor plants and a stockpile) protects mostly Democratic-district assembly lines but builds in only one state. That makes it fiscally efficient but politically thin.

## Caveats

- **New plant sites are assumed.** Siting follows the three rules above. Companies choose real sites on incentives, utilities and labour, and states compete for plants, which the rules do not model.
- **Some sites are known only to their state** (three pipeline rows with no city, or "various"). They count in the state totals and in `investment_unsited_share`, not in a district.
- **Party of the member is a snapshot.** It is not a measure of district lean. A presidential-vote lean by district (for example from Downballot) would be a better measure of durability, but its licence needs checking.
- **Jobs are direct operating jobs.** They are counted from the model's `jobs` per row (expected plants × additionality × realisation). Construction jobs and multipliers are not allocated.
- **EV production by state is a proxy** built from 2025–26 US sales of US-built models (`research/political_allocation_data.md`). The Tesla Fremont/Austin split is a judgement (CA 38–46%). A forward run-rate that drops discontinued lines shifts about 3 points to CA, TX and GA.
- **Who pays is allocated by state shares only.** Within-state incidence (households against firms, and utilities passing costs to ratepayers) is not modelled.
