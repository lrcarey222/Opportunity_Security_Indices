# Output H (grid): evidence inventory, empty state

No literature relationship link for the US grid equipment pilot exists yet, so `evidence_inventory.csv` and
`evidence_inventory_summary.csv` carry the column layout of the auto inventory and no rows. No chart is drawn.

The auto pilot's links are not reused: they come from automotive and general-manufacturing studies, and
inheriting them through capability families would overstate what is known about grid equipment.

`candidate_studies.csv` lists 5 studies a reviewer could screen for links
(config/capability_space/technologies/grid/registry.yml, candidate_studies). They are not in the
Evidence Base and no link has been made to them; verify each citation before adding it. To add links: enter
the study in the Evidence Base (scripts/50), write data/capability_space/literature/links_grid_*.csv
and list the glob under literature_links in the registry spec.

Descriptive only: no scores, no recommendations.
