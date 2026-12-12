# Graphite pilot: plant economics of the candidate packages (2026-12-11)

`scripts/58_build_portfolio_graphite_economics.R` runs two representative US anode plants through the project-economics module (`R/portfolio/pm_econ.R`) under four policy packages and three price scenarios. Outputs are in `outputs/portfolio/pilot_us/graphite/`: `package_economics.csv`, `breakeven_prices.csv` and `opex_sensitivity.csv`.

**Every result here is provisional.** Several plant inputs, and all three behavioural response parameters, are judgements, each marked `[J]` in `config/portfolio/pilot_us/graphite_plants.yml`. These results are not yet model inputs.

## Plants

| | Synthetic (Novonix Enterprise South scale) | Natural AAM (Syrah Vidalia Phase 3 scale) |
|---|---|---|
| Capacity | 31,500 t/yr [S: Novonix 6-K, Dec 2024] | 33,750 t/yr added [D: 11.25 → 45 ktpa, Senate project sheet] |
| Capex | $943.6m "total eligible investment" [S]. Includes site infrastructure for a later 75 ktpa expansion, so it overstates the cost of the first 31.5 kt | $444.8m [D: federal $219.8m + recipient $225.0m cost share] |
| Variable opex | $4,500/t [J]. No public synthetic figure; anchored on Syrah's $4,310/t and tested from $3,500 to $6,500 | $4,310/t [S: Syrah project page; period and basis not stated] |
| Financing without DOE | 50% debt at 8%, equity at 13% [J] | same |

## Packages

The counterfactual for every package is existing policy: 45X at 10% of electrode active material production costs (verify post-P.L. 119-21 terms).

| Package | Design |
|---|---|
| `US_GRA_LPO` | DOE direct loan for 73% of investment (692/943.6) at about 4.5%, 15 years. Scored at the **observed** 7.8% subsidy rate (Novonix) |
| `US_GRA_PF` | Price floor at $6,000/t on merchant output plus 50% offtake at $6,000/t, for 10 years [J design] |
| `US_GRA_GRANT` | 30% capital grant [J] |

Price scenarios (US delivered anode price; no public US price exists):
- **China parity:** $4,000/t (Benchmark medium-energy synthetic, DDP China, May 2025).
- **Protected premium:** $6,000/t [J].
- **High premium:** $8,000/t [J].

## Results

**1. Break-even prices (merchant price at which project NPV = 0):**

| | Existing policy | + DOE loan | + 30% grant |
|---|---|---|---|
| Synthetic | $10,500/t | $9,100/t | $8,900/t |
| Natural | $6,900/t | $6,300/t | $6,200/t |

- Synthetic break-even runs from $9,600 to $12,400/t across the opex range ($3,500–6,500/t).
- **China-parity anode costs about $4,000/t.** Under these inputs no package brings a US synthetic plant near that, and natural-graphite AAM needs a premium of about 55% or more.
- The price-floor package's "break-even" is not comparable. Its offtake locks half the output at $6,000/t, so higher market prices help less.

**2. Additionality depends on the price the plant can sell at:**
- **Synthetic plant:** under every package and price scenario, the probability that a sponsor invests stays below 5%. Support raises it only from about 0.5% to 2–4% at the high premium. The packages as designed are far too small for synthetic graphite on these inputs.
- **Natural plant at the high ($8,000/t) premium:** the plant is already likely to go ahead under existing policy (52%). A DOE loan raises that to 81%, but **only about 36% of supported investment is additional**. Expected federal cost per additional tonne of capacity is about $6,800 for the loan and $13,800 for the grant.
- **At the protected ($6,000/t) premium:** support is mostly additional (74–85%), but the probability of investment stays low (4–6%).

**3. National value is negative before any security benefit.**
- Valued at import parity, because a protected US price premium is a transfer from US buyers and not a national gain (spec §6), each plant's social NPV is **−$1.4bn (synthetic)** and **−$0.74bn (natural)**.
- Each plant is justified only if its security value is at least **$4,100 per tonne of output (synthetic)** or **$2,000/t (natural)**, in present-value terms.
- That makes the choice an explicit security trade-off, which the portfolio model handles through the resilience floor, not through a monetised benefit.

**4. A fixed-price offtake can deter investment.** When the market price ($8,000/t) is above the offtake price ($6,000/t), the floor-plus-offtake package *lowers* the probability of investment (`deters_investment` = TRUE). Floors and offtakes need price indexation or a fixed spread.

## Caveats

- **The real projects are proceeding.** Novonix has binding offtakes with Panasonic, Stellantis and PowerCo, and Syrah's Vidalia is operating. Their actual contract prices are undisclosed and probably above China parity. The low investment probabilities therefore mean these inputs are pessimistic, or that the real projects rely on premiums and support not represented here. They do not mean the projects are impossible.
- **The investment-response parameters (θ, σ, λ) are illustrative.** Additionality figures are directional until the response is estimated (backlog P3).
- **Security value is not monetised.** The "security value needed" column states what it would have to be.
- **45X terms after P.L. 119-21 are unverified.** The counterfactual assumes 10% of production costs for six more years.

## How these feed the portfolio model

For each package and price scenario, `package_economics.csv` holds what the MILP needs, at a chosen price scenario: gross capacity (capacity × P(invest)), additionality, expected fiscal cost, loan face value and observed subsidy rate, and price-floor tail exposure. The next step is to promote one price scenario's values into the `US_GRA_*` rows of `config/portfolio/pilot_us/interventions_curated.csv`, with a status of `estimated (provisional)`. Then run the cost-of-resilience frontier for graphite.
