# Connecting the four NEIS modules

This folder explains how the AIB Explorer, Industrial Capability Space, Institutional Atlas and Portfolio Allocation Model (PAM) read each other. US batteries are the worked example. The findings are in the [US battery assessment](us_battery_assessment/index.html).

It is not a fifth model. Each number has one owner among the modules, and every result comes from PAM's own solver.

## How information flows

```
Explorer  ─ strategic choice, need, allied supply ─┐
Capability ─ requirements, plant ownership, evidence ├─> 01 links ─> 61 PAM dataset ─> 02 portfolios ─┐
Atlas     ─ programs, authorities, dates, money ───┤        └──────────────────────────────────────────┴─> 03 assessment ─> 04 feedback
Evidence Base ─ learning estimates ────────────────┘
```

Information moves forward only. The feedback is a read-only export. No module may use it as an input to a score, a strategic choice or a PAM dataset. A test checks this.

| Step | Script | Writes (in `outputs/neis_integration/usa_batteries/`) |
|---|---|---|
| 1. Links | `scripts/neis_integration/01_build_links.R` | `links/`: identifiers, US base, legal limits, money, allied supply ladder, input hashes |
| 2. PAM dataset | `scripts/59_…R`, `scripts/61_…R` | `config/portfolio/pilot_battery_chain/` (labels and legal end dates now come from step 1) |
| 3. Portfolios | `scripts/neis_integration/02_run_portfolios.R` | `portfolios/`: every portfolio and case in `portfolios.yml`, 85 runs |
| 4. Assessment | `scripts/neis_integration/03_assess.R` | `assessment/`: the tables behind the six answers |
| 5. Feedback | `scripts/neis_integration/04_feedback.R` | `feedback/`: `current.json` and every past release. Also the short file the Explorer shows beside a battery cell |
| 6. Page | `scripts/neis_integration/06_build_page.py` | `docs/integration/us_battery_assessment/index.html` |
| Separate | `scripts/neis_integration/05_pam_fault_decomposition.R` | `pam_faults/`: the known model faults. Seven corrections were removed in every order, two faults were tested alone. Rerun it when PAM's engine changes |

Rebuild everything:

```powershell
Rscript scripts/neis_integration/run_all.R
```

Test it:

```powershell
Rscript -e "testthat::test_file('tests/testthat/test-neis-integration.R')"
```

## The rules

- **One owner per variable.** `config/neis_integration/authoritative_sources.csv` lists them.
- **Shared identifiers.** `config/neis_integration/usa_batteries/chain.yml` maps each PAM step to the Explorer cell and layer, the capability activities, the Atlas cells and the plants. Each mapping says whether it is exact, broader or partial. Do not join modules on technology and stage. They file cathode and anode material under different stages.
- **Strategic choices are not targets.** Secure, Compete and Deploy label PAM's steps. No code turns them into a coverage number. The 50% and 80% levels are test levels.
- **Unknown stays unknown.** A blank allied capacity is "not measured". "Not shown" in the legal findings means no source read shows the power. It does not mean "no". "Existing, reach unsettled" means a power names the item, but nobody has said whether it covers plants that sell mostly to commercial buyers.
- **Money types are never added.** A statutory ceiling, a request and past spending are not a budget.
- **Copies are declared.** Some capability tables are copied from PAM's plant register. `module.yml` lists them, so that agreement between the two is not read as confirmation.
- **Inputs, code and results are hashed.** If a source, PAM's engine, the run set-up or a result table changes, the next step stops, names what changed and says which step to rerun. A test fails too. The page records what it was built from, so an old page is caught as well. A feedback release is named after a hash of its whole content, so any change gives a new release.
- **Copied numbers are checked.** Step 1 stops if a learning rate or cutoff chance typed here differs from its owner's value. Partner supply is read from PAM, not typed.

## Partner precursor

Until 23 December 2026 PAM let US cathode plants use 110 kt of Korean and Japanese precursor that is already inside the cathode those countries ship, and buy 40 kt more from the same plants. This integration found the double count, and PAM no longer makes it. The central case here is PAM's own dataset, with no special treatment.

The old treatment is a named case in PAM's settings (`settings_cases` in `battery_chain.yml`, `scripts/61 --case=precursor_twice`). Four portfolios are run under it to show what the correction moved: it raises the cost of keeping half of cells by 2%, and triples the cost of protecting car output. [`BATTERY_CHAIN.md`](../portfolio/BATTERY_CHAIN.md) has the full before-and-after table.

## Stockpile resale and the value of a lost car

PAM used to take 90% of a stockpile's price back on the day it was bought. It now takes half back after 19 years, so a stockpile costs 71% of its price. The value of a lost car stays at $19,100, with a range of $10,000 to $21,000. [`STOCKPILE_AND_CAR_VALUE.md`](../portfolio/STOCKPILE_AND_CAR_VALUE.md) gives the evidence and what moved.

## Allied supply in a cutoff

On 28 December 2026 PAM was corrected again, and everything here was rebuilt on it on 29 December. Three things changed: Korean LFP cathode makers now lose their Chinese iron phosphate in a cutoff, all allied supply is delivered at 90%, and the limit of 12 supported US LFP cathode plants is gone. [`ALLIED_SUPPLY_CORRECTED.md`](../portfolio/ALLIED_SUPPLY_CORRECTED.md) gives the evidence.

| Central case | 23 December | Now |
|---|---|---|
| Cells kept with no new money | 25% | 11% |
| Half of cells | $3.3bn | $6.7bn |
| 80% of cells | $20.0bn | $24.5bn |
| 70% of electric car output | $2.8bn | $3.7bn |
| Yearly cutoff odds at which half of cells pays | 14% to 23% | 15% to 25% |
| The same, if allied graphite is scarce | 4% to 7% | 8% to 14% |

- **Half of cells no longer pays at PAM's 5% odds in any case.** Before, it was a close call if allied graphite was scarce.
- **Protecting car output is still a close call,** at 3.4% to 5.7%.
- **$24.5bn is a best case.** It needs 14 US LFP cathode plants, about five times the capacity announced by owners not known to be Chinese. PAM does not check where they get their iron. When nine inputs that PAM leaves out are required too, the plan covers about 42% of cells ([`INPUT_SCREEN.md`](../portfolio/INPUT_SCREEN.md)).

## What changed inside PAM

Apart from the precursor, stockpile and allied-supply corrections above, defaults are the same and the central dataset's numbers are identical. The additions are switches.

- `learning$by_capability` lets a step have its own learning rate.
- `contract$years` sets contract length. The default is 15.
- `authority_ends` holds the last year a legal power can be used. It has no effect unless a scenario sets `enforce_end_dates: true`.
- Stage names and strategic choices now come from the Explorer. Two choices were out of date: lithium chemicals is Secure, and LFP cells is Preserve.

## Adding a sector or a country

1. Add `config/neis_integration/<case>/` with the same files as `usa_batteries/`.
2. Build a PAM dataset for the case. PAM does the economics, so a case without one can go no further than the links.
3. Set the case name in `scripts/neis_integration/_common.R`.
4. Have a person review `chain.yml` and `instruments.yml` before the results are used.

Allied countries already have Atlas records for Australia and Japan. Neither has a PAM dataset.

## Sources and credits

US plants come from PAM's register. It draws on the Clean Investment Monitor (Rhodium Group and MIT CEEPR), the NAATBatt battery supply chain database (credit: DOE/NLR/Alliance/NAATBatt) and company statements. `links/project_links.csv` holds identifiers only. The [assessment page](us_battery_assessment/index.html) cites the statutes read.

## Status

Draft. No person has signed the identifier mappings. No lawyer has reviewed the legal findings. The audits behind this design are in [`audit/`](audit/).
