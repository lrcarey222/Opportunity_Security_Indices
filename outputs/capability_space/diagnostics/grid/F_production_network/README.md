# F. Production network of grid equipment (pilot 2)

Built by `Rscript scripts/capability_space/diag_networks.R --technology=grid`. Sources: BEA input-output accounts and BEA Fixed Assets. Descriptive only.

- **F1:** direct input requirements and import content of inputs, 2017 detail.
- **F2:** suppliers and import content for NAICS 335, 1997-2023.
- **F3:** who buys grid-equipment commodities, 2017 detail.
- **F4:** capital channels. Grid equipment is bought mostly as investment, so this replaces the auto pilot's "share of intermediate sales" view. It includes electric-power investment by asset type.
- **F5:** backward and forward linkages.
- **F6:** industries with a similar input mix.

## Caveats
- Detail tables exist only for benchmark years; the latest is 2017.
- Annual series exist only for NAICS 335, which also covers lighting, appliances, motors and batteries.
- Import content assumes each industry buys the same import share of a commodity. It excludes noncomparable imports, so it probably reads slightly low (16.2% against 16.6% in a recalculation for transformers).
- 335920 includes communication cable, and 335999 is a residual that includes converters and other products.
- Fixed Assets detail is lower quality than BEA's published aggregates. Real values are in 2017 dollars and are not additive.
