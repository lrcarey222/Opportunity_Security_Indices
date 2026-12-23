# Policy register

One list of policies shared by three pieces of work that used to count policies separately:

| Source | What it records | Its unit |
|---|---|---|
| GTA NIPO | announced interventions | one row per instance: a country's tariff rate, one Tariff Concession Order, one EIB on-lending deal |
| Industrial Policy Strength (IPS) | design strength of instruments in force, per technology x stage cell | a record: usually one programme, sometimes one technology slice of it (45X batteries / solar / wind) or a bundle of several |
| Subsidy-value ledgers and the US federal tracker | dollars of support (CEEPR method, 2024 USD) | a budget programme or tax provision |

The register keeps each source's units, gives every unit a `policy_id`, and links units across sources. Measures attach
to the unit that owns them and roll up along the links, so a NIPO policy can be reported with its strength and its money.

Build: `Rscript scripts/59_build_policy_register.R` (inputs and outputs in the script header). Pure functions:
`R/policy_register/pr_nipo.R` (NIPO grouping) and `R/policy_register/pr_register.R` (units, links, funding).
Tests: `tests/testthat/test-policy-register.R`.

## Levels

- **Package**: a law, strategy or deal that holds several policies (One Big Beautiful Bill Act, Industrial Accelerator
  Act, Clean Industrial Deal). IPS `package_id`, or a NIPO policy that `contains` several IPS records.
- **Policy**: one programme or instrument with its own legal basis or budget line. The unit the statement counts.
- **Instance**: a NIPO entry, PAMS record or ledger award row. Each belongs to one policy.

## From NIPO entries to policies

Scope (the statement's): entries implemented by the G7, the EU and its members, Australia and Korea, announced from
1 January 2025, flagged Low Carbon Technology, Minerals or Energy, excluding sanctions, liberalising measures and
firm-specific deals. Each entry is grouped by, in order:

1. the first matching rule in `data/reference/policy_register/nipo_policy_families.csv` (for example every Tariff
   Concession Order, every country rate of the reciprocal tariffs, every EIB wind-package guarantee);
2. trade-defence cases: provisional, definitive and initiation entries on the same product are one case; Section 232
   investigations are one policy per product;
3. otherwise the NIPO state act (one announcement).

`nipo_policy_names.csv` gives each grouping a short Policy Name; two groupings given the same name and scope merge.
The implementer is read from the title prefix, because NIPO repeats an entry once per implementing jurisdiction.
`nipo_policy_novelty.csv` marks policies that change or continue an existing one (budget increases, amendments, new
rounds, annual renewals, routine deals by existing state banks); everything else is a new policy.

## Links

| Relation | Meaning | Example |
|---|---|---|
| `same` | the two units are one policy | Fuel and Fertiliser Security Facility = AUS-FUEL-SECURITY-FACILITY |
| `part_of` | the NIPO policy is one of several inside a larger unit | EIB wind package and EIB renewables lending, both inside EU-EIB-CLEAN-ENERGY |
| `contains` | the NIPO policy spans several IPS records | One Big Beautiful Bill Act -> 45X coal, FEOC rules, auto-loan interest |

Sources of links: the IPS NIPO screens (`data/reference/industrial_policy/<set>/nipo_screen.csv`, entry -> record),
ledger records that carry an IPS `policy_id`, the US tax-expenditure map (`us_tax_expenditure_map.csv`, provision x
technology -> IPS record), the ledger programme map (below) and `policy_links_manual.csv`. `link_candidates.csv` lists fuzzy name matches between NIPO
policies and funding programmes for review; only reviewed ones go into the manual file.

### Linking ledger programmes to IPS records

Most ledgers carry no IPS id, so `ledger_programme_map.csv` links their programmes to records (country, programme regex,
technology regex; the first matching row wins). It is read only for rows that no other source has linked. `basis` says why:

| Basis | Meaning | Dollars |
|---|---|---|
| `named` | the record names the programme, or is the same scheme | go to the IPS record |
| `component` | the programme is one part of a record that bundles several | go to the IPS record |
| `predecessor` | the record's scheme replaced this one (iZEV, FAME, Umweltbonus) | stay with the funding programme, labelled "replaced by an IPS record's scheme" |

A record only receives dollars in technologies it maps. Money the ledger files under another technology stays with the
funding programme, so a wrong tag in a ledger cannot inflate a record. A programme with no row in the map has no IPS record that
clearly covers it. Leave out programmes that `policy_links_manual.csv` already ties to a NIPO policy: mapping them would remove the
`FUND-` unit those links point to, and the build warns. The build stops if the map names an unknown record and warns when a row matches nothing.

### Screening the register's policies into IPS

The IPS country screens cover NIPO entries the NIPO pipeline linked to technology x stage cells, so many 2025-26
announcements were never screened. The register's statement policies are screened per policy in
`data/reference/industrial_policy/<set>/register_decisions.csv` (fold into a record, new record, exclude with a
reason, or review), expanded to entries by `scripts/utils/ips_register_screen.py` into `nipo_screen_register.csv`
(entries already in `nipo_screen.csv` keep that decision), then copied into records' `nipo_ids` by
`scripts/utils/ips_sync_record_ids.py`, which reads both screens. Exclusion reasons reuse the country screens'
wording where one applies. Folding entries into an existing record adds evidence only; scores move only when a new
record adds an instrument to a cell.

Screened so far (2026-12-08): Australia, Japan, Korea, the UK, Canada and the US. Germany, France, Italy and the EU
layer (whose records sit in the France and Germany sets) wait for the review of those sets; the 83 policies of EU
members without an IPS set are not screened.

**January 2027 NIPO extract (2026-12-18).** The register was rebuilt on the January 2027 extract (entries announced to
14 December 2026): 1,127 entries in scope give 525 policies, 419 of them new (was 1,063 / 505 / 400 on the December
extract). The 22 new groupings have reviewed names in `nipo_policy_names.csv` (the Section 301 excess-capacity investigation
now shares a state act with the proposed tariffs and keeps its name); the chromium trioxide case left the scope because
GTA no longer flags it. In the screened sets, six new policies were decided: five excluded (investigations without a
measure, a bill, an export-control list update, an energy-cost relief scheme) and the BIS connected-vehicle rule marked
`review` (a possible US Electric Vehicles Assembly restriction record, to be fact-checked before scoring). Funding totals
do not change (the ledgers end in 2025).

`ips_granularity_worklist.csv` lists the `part_of` and `contains` cases: IPS records to split (bundles) or to treat as
a package. Splitting records changes IPS scores, so it needs NEIS review.

## Measures

- NIPO policy: entries, entries not removed or expired, first and last announcement, buckets, new or existing.
- IPS record: technology x stage cells covered, mean and maximum design score (`policy_scores.csv` from scripts/44),
  and the number of cells where it is the highest-scoring record.
- Funding: 2024 USD of subsidy value over the window (default 2024-25), in scope, with and without fossil support,
  and over all years. US obligations are split from the comparison's aggregates back to Treasury File B lines in
  proportion to obligations, keyed by the line's IPS record(s) (equal shares when a line names several) or its federal
  account. IEA public RD&D rows have no programme detail and sit in `AGG-<ISO>-IEA-RDD` units.

A NIPO policy's rolled-up dollars are its own plus those of every linked unit. When the link is `part_of`, the larger
unit's dollars are shared with other policies (`funding_shared = TRUE`), so they must not be summed across policies.
`funding_reconciliation.csv` splits the window's dollars by how they were attributed and sums to the subsidy-comparison
basis.

## Known limits

- Few links yet: IPS screens only cover NIPO entries already matched to a technology x stage cell, so most 2025-26
  announcements have no IPS record; ledger programmes link to NIPO policies only through IPS records or the manual file.
- IPS records are not yet all at policy grain; see the worklist.
- The ledgers end in 2025 and are central government (subnational ledgers exist for some countries but are not in the
  comparison basis), so most 2025-26 announcements have no dollars yet.
