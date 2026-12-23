# F. Production network of US motor-vehicle industries (BEA input-output)

**What is shown.**
- F1: the largest direct inputs of 336111, 336112, 336120 and the 3363xx parts aggregate (detail 2017), split into domestic and imported.
- F2: the top summary-level suppliers of 3361MV, 1997-2023. Shows direct requirements (all-origin vs domestic) and total requirements (all-origin vs domestic), plus the import content of direct inputs.
- F3: who uses auto-parts commodities (2017).
- F4: commodities most dependent on motor-vehicle purchases (detail 2017; summary 1997-2023).
- F5: Rasmussen backward/forward linkages (detail 2017; summary 1997-2025).
- F6: detail industries whose input mix most resembles autos' (cosine of direct-requirement columns).

**Sources and indicators.**
- `bea_io_detail` and `bea_io_summary`: use and import matrices before redefinitions, make/use after redefinitions, CxI direct requirements, total domestic requirements CxC.
- `cs_derived_bea_io`: `io_drv.share_sales_to_mv_detail`, `_assembly_detail`, `_summary`, `io_drv.rasmussen_*_detail` and `_summary`.
- Concordance: `bea_io_naics.csv`.

**Vintages are never mixed.**
- Everything in F1-F4 and F6 uses the 2024 comprehensive-update xlsx vintage.
- F2 all-origin total requirements are recomputed from the 2024-vintage after-redefinitions make/use tables (industry-technology, scrap-adjusted; `cs_bea_io_mne_requirements`). They are compared only with the published 2024-vintage domestic table.
- `F2_qa_recomputed_total_vs_api_2017.csv` compares this recompute with the 2026 API table, for QA only. The recompute is typically a few percent lower, consistent with a vintage revision.
- The summary Rasmussen series (F5) is the 2026 API vintage and is shown separately.

**Descriptive results.**
- In 2017, imported intermediates were about 21-22% of light-vehicle assemblers' direct intermediate inputs, 25% for heavy trucks and 20% for parts makers.
- For 3361MV, the import share of direct inputs rose from 15.6% (1997) to 23.9% (2023). The domestic share of total computer/electronics requirements fell from 51% to 27%.
- Users of auto-parts output in 2017: vehicle assemblers 31%, other parts makers 12%, exports 12%, households 4%.
- Most dependent non-auto commodities in 2017: nonferrous foundries (48% of output sold to motor-vehicle industries), custom roll forming (39%), other engine equipment (28%) and ferrous foundries (27%).
- 3361MV has the highest summary backward linkage of 71 industries in 2025 (1.49).

**Caveats.**
- Domestic/import splits assume import proportionality.
- Non-benchmark summary years are partly modelled.
- Before- and after-redefinition bases are labelled in each file.

**What this does not show.**
- I-O linkages are transactions, not knowledge spillovers or capabilities.
- Direct sales shares leave out indirect and replacement-market demand.
- Import content is not the full measure of competitive pressure.
- Similar input mixes do not imply shared know-how or feasible conversion.
