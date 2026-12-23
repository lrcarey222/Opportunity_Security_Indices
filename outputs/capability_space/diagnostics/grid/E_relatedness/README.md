# E. Relatedness of grid equipment to other sectors (pilot 2)

Built by `diag_networks.R --technology=grid` (patent, input-output and co-location methods, and the agreement tables) and `diag_occupations.R --technology=grid` (OEWS, ACS and O*NET methods). Each method has its own file. The methods are not combined into a score. Descriptive only.

## Caveats
- The nearest sector depends on the method, and rank agreement between methods is weak and mixed (`agreement.csv`). Few sectors are common to all methods.
- `grid_wire_cable` co-location rests on 28 counties with reported employment. Treat it as unreliable.
- ACS cannot separate grid equipment. It uses INDP 3490, which also covers lighting and other electrical equipment.
- Co-location uses CBP 2012-2016. Later years publish few detailed county cells. Withheld cells are missing, not zero.
- `grid_power_electronics` and `grid_wire_cable` come from `concordances/relatedness_sectors_grid_extension.csv` and are not in the auto outputs.
- Relatedness describes similarity. It does not show that workers or firms can move between sectors.
