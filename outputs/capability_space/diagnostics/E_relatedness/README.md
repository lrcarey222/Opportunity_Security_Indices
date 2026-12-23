# E. Cross-sector relatedness: methods kept separate, plus their agreement

**What is shown.** One long file per method (`<method>.csv`: sector_a, sector_b, similarity, method, n_basis, note). Sectors are those in `relatedness_sectors.csv`, and each method is mapped to them in `relatedness_sectors_<method>.csv`. The methods are never combined.

| Method | Basis | Sectors covered |
|---|---|---|
| patent_coclassification | Cosine of sectors' CPC co-classification vectors, in-scope US patents granted 2016-2025 (PatentsView) | 15; CPC subclass sets are inferred |
| patent_citation | Cosine of cited-subclass distributions (fractional citations, 2016-2025) | 15 |
| io_input_similarity | Cosine of output-weighted direct-requirements columns, BEA detail 2017 (domestic + imported) | 27 |
| colocation | Correlation of county employment shares, CBP 2012-2016 average (NAICS2012) | 9 |
| occupational_composition*, onet_knowledge_profile | Written by the occupational workstream (see its notes) | varies |

Patent methods omit the 12 sectors with no in-scope CPC subclass, and co-location covers only CBP county pilot codes (`coverage_networks_methods.csv`).

**Agreement.** `agreement.csv`: Spearman correlations (`cs_method_agreement`) of focal-sector similarities over shared comparators; `agreement_focal_ranks.png`: ranks by method.

**Where methods agree (descriptive).**
- Seen from auto_vehicles, auto_parts ranks 1st or 2nd under every method that covers both (5 methods). Seen from auto_parts, auto_vehicles ranks lower under I-O (7th of 26) and patent citations (8th of 14). The O*NET and ACS files do not contain this pair.
- For auto_vehicles, the two patent methods agree (rho 0.72, 14 sectors), as do co-location and I-O (rho 0.69, 8 sectors).
- For auto_parts, co-location and patent citations agree (rho 0.79, 7 sectors).

**Where methods disagree.**
- I-O input similarity places auto_parts closest to ag/construction/mining machinery (0.80) and general machinery (0.69).
- Patent citations place auto_parts closest to metalworking machinery (0.44) and forging/stamping (0.36).
- For auto_parts, I-O and patent co-classification barely agree (rho 0.09).
- For auto_vehicles, O*NET knowledge profiles and patent co-classification rank comparators in opposite order (rho -0.67, 9 sectors).

**Caveats.**
- Many correlations rest on 3-9 common sectors and are fragile.
- Co-location is thin. In 2012-2016, about 87% of published county employment cells for the pilot codes were withheld and are treated as missing. Only 29 county-year cells for 3361 and 14 for batteries report positive employment. See `colocation_withheld_cells.csv`.
- The patent profiles are observed only on in-scope patents. H01L, H01F, H02J, C01D and C01G are covered only partly.

**What this does not show.** Similarity is potential overlap, not feasibility, and none of these measures is a capability:
- Shared inputs are transactions, not knowledge spillovers.
- Co-location may reflect history, policy or logistics.
- Co-classification and citations are noisy records of subject matter.
- Employment is not capability.

No measure here shows that workers, firms or plants could move between sectors. No policy conclusion follows.
