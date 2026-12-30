# D. Innovation profile of grid equipment (pilot 2)

Built by `Rscript scripts/capability_space/diag_networks.R --technology=grid`. Codes, labels and captions are in `config/capability_space/technologies/grid/networks.yml`. Source: USPTO PatentsView (US grants). Descriptive only.

- **D1, D2:** fractional patent counts and inventor-country shares by grid domain. The domains are the `GRD-` rows of `data/capability_space/concordances/patents_cpc_scope.csv`.
- **D3:** innovation type inferred from CPC codes. Types overlap, so shares do not sum to 100%.
- **D4:** share of grid patents also classified in power conversion, EV, battery, computing and other adjacent classes.
- **D5:** co-classification between CPC subclasses.
- **D6:** citations made by, and to, grid subclasses.

## Caveats
- These are US grants. Inventors in China and elsewhere who patent mainly at home are under-counted.
- CPC domains include non-grid uses. H01F38 includes ignition coils, H01F41 includes motor manufacture, H01H9 and H01H71 are mostly low-voltage switchgear, and H02G includes building wiring.
- `grid_steel_alloys_broad` (C22C38) covers all steel alloys and is kept apart from `electrical_steel`.
- A patent in two domains counts in both. Do not add domains together.
- D5 and D6 use whole CPC subclasses, which are broader than the scope rows.
