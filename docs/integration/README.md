# Connecting the four NEIS modules

This folder explains how the AIB Explorer, Industrial Capability Space, Institutional Atlas and Portfolio Allocation Model (PAM) read each other. US batteries are the worked example. The findings are in [US_BATTERY_ASSESSMENT.md](US_BATTERY_ASSESSMENT.md).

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
| 3. Portfolios | `scripts/neis_integration/02_run_portfolios.R` | `portfolios/`: nine portfolios across seven evidence cases |
| 4. Assessment | `scripts/neis_integration/03_assess.R` | `assessment/`: the tables behind the six answers |
| 5. Feedback | `scripts/neis_integration/04_feedback.R` | `feedback/`: `current.json` and every past release |
| Separate | `scripts/neis_integration/05_pam_fault_decomposition.R` | `pam_faults/`: the four known model faults, one at a time |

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
- **Unknown stays unknown.** A blank allied capacity is "not measured". "Not shown" in the legal findings means no source read shows the power. It does not mean "no".
- **Money types are never added.** A statutory ceiling, a request and past spending are not a budget.
- **Copies are declared.** Some capability tables are copied from PAM's plant register. `module.yml` lists them, so that agreement between the two is not read as confirmation.
- **Every input is hashed.** If a source changes, a test fails until the links are rebuilt.

## What changed inside PAM

Defaults are the same, and the central dataset's numbers are identical. The additions are switches.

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

## Status

Draft. No person has signed the identifier mappings. No lawyer has reviewed the legal findings. The audits behind this design are in [`audit/`](audit/).
