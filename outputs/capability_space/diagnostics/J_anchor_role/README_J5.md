# J5. US auto manufacturing as an R&D anchor (NCSES BERD and BEA NIPA Table 5.6.5)

How large a part of US business R&D do motor-vehicle, body, trailer and parts companies account for, and how R&D-intensive are they compared with other industries? Two published sources answer this with different concepts. They are reported side by side and never combined. Nothing here is a score, and nothing identifies an effect of the auto industry on anyone else's R&D.

## What is shown

- `J5_berd_auto_share.csv`: autos' (NAICS 3361-63) share of domestic R&D performed by all industries and by manufacturing, by year, 2008-2024. Source: NCSES BERD 2024 release (NSF 27-300) Table 58, which carries NCSES's revised series for all years. The file also gives autos' share of domestic R&D employees, 2015-2024, from each survey year's own release. Each row keeps the published status of the autos cell. Where NCSES published a range instead of an estimate, the share is NA and the range of the share is given (`share_of_*_lo/_hi`). `coverage_note` marks the survey break (see caveats).
- `J5_berd_rank_rd_performed_2024.csv`: a plain table of every BERD industry row sorted by one measure, domestic R&D performed in 2024 (USD millions). Rows are typed:
  - `total`: all industries, manufacturing, nonmanufacturing;
  - `parent`: the row has published sub-rows in the table, e.g. 336 or 3364;
  - `leaf`: leaf rows do not overlap, so only they are ranked (`rank_among_leaf_rows`, and `rank_among_manufacturing_leaf_rows` within manufacturing).
  - Withheld, not-available and range cells are listed but not ranked.
- `J5_berd_autos_rank_by_year.csv`: autos' rank among leaf rows on the same measure in every year it is published. The rank is given as bounds: `rank_best` counts leaf rows certainly above autos; `rank_worst` adds rows that could be above (withheld, not available, or a range reaching above autos' value), capped by the published arithmetic: under each parent or total row with a value, only as many unpublished rows can exceed autos as the parent's unexplained residual allows. `rows_possibly_above` lists them as 'at most k of {rows} (under parent)'.
- `J5_berd_intensity.csv`: published R&D intensity measures by survey year (2015-2024, each from its own release) for autos and comparators: all industries, manufacturing, 325, 3254, 333, 334, 3344, 335, 336, 3364, 5112, 5417. Columns:
  - domestic employees and domestic R&D employees (thousands);
  - NCSES's percentage of domestic employees in R&D (= R&D employees per 100 employees);
  - domestic company-performed R&D per domestic R&D employee (USD thousands);
  - each with its status. Autos' share of all-industry R&D employees is in `J5_berd_auto_share.csv`.
- `J5_bea_rd_investment.csv`: BEA private fixed investment in R&D by the 'Motor vehicles, bodies and trailers, and parts manufacturing' line of NIPA Table 5.6.5, current USD millions, 1959-2025, and its share of business, manufacturing and total R&D investment.
- `J5_rd_anchor.png` (both share series) and `J5_rd_intensity.png` (autos vs six comparators on the two intensity measures).

## Descriptive results

**Share of US business R&D performed (BERD, revised series).** In 2024 autos performed $31,812 million of domestic R&D. That is 4.2% of all industries' $765,082 million and 7.9% of manufacturing's.

| Year | Autos R&D performed (USD m) | Status | Share of all industries | Share of manufacturing |
|---|---|---|---|---|
| 2008 | - | not_available | - | - |
| 2009 | - | not_available | - | - |
| 2010 | - | withheld_disclosure | - | - |
| 2011 | - | withheld_disclosure | - | - |
| 2012 | - | withheld_disclosure | - | - |
| 2013 | 16,733 | reported | 5.18% | 7.51% |
| 2014 | 18,518 | reported | 5.44% | 7.99% |
| 2015 | 19,113 | reported | 5.37% | 8.09% |
| 2016 | range 0-47,558 | suppressed | 0.00%-12.56% (range) | 0.00%-19.02% (range) |
| 2017 | 23,542 | reported | 5.93% | 9.21% |
| 2018 | 25,393 | reported | 5.72% | 9.26% |
| 2019 | 24,223 | reported | 4.93% | 8.51% |
| 2020 | range 23,516-23,521 | suppressed | 4.36%-4.36% (range) | 7.61%-7.61% (range) |
| 2021 | 30,144 | reported | 4.95% | 9.04% |
| 2022 | 33,720 | reported | 4.87% | 8.93% |
| 2023 | 32,574 | reported | 4.50% | 8.26% |
| 2024 | 31,812 | reported | 4.16% | 7.85% |

Autos' share of all-industry domestic R&D employees (each year's own release): 2015 6.5%; 2016 6.0%; 2017 5.7%; 2018 6.2%; 2019 5.9%; 2020 5.2%; 2021 5.1%; 2022 5.2%; 2023 5.1%; 2024 5.2%.

**Rank on domestic R&D performed, 2024.** Among 58 non-overlapping leaf rows, autos rank 7-8. Within manufacturing leaf rows the rank is 4-5 of 36. Rows that could be above autos but are not published as values: at most 1 of {336411-13; 336414-15, 336419} (under 3364). For reference, aerospace (3364, a parent row) reported $35,904 million in total; its sub-rows' statuses: 336411-13 withheld_disclosure; 336414-15, 336419 withheld_disclosure. Top ten leaf rows:

| Rank (leaf rows) | NAICS | Industry | Domestic R&D performed (USD m) |
|---|---|---|---|
| 1 | 3254 | Pharmaceuticals and medicines | 133,627 |
| 2 | other 51 | Other information | 102,484 |
| 3 | 5112 | Software publishers | 63,108 |
| 4 | 518 | Data processing, hosting, and related services | 58,772 |
| 5 | 3344 | Semiconductor and other electronic components | 52,358 |
| 6 | other 334 | Other computer and electronic products | 36,318 |
| 7 | 3361-63 | Motor vehicles, bodies, trailers, and parts | 31,812 |
| 8 | 5415 | Computer systems design and related services | 26,764 |
| 9 | 541715 | Research and development in the physical, engineering, and life sciences (except nanotechnology and biotechnology) | 25,931 |
| 10 | 52 | Finance and insurance | 25,463 |

Autos' rank by year (bounds) is in `J5_berd_autos_rank_by_year.csv`: 2008 not ranked (not_available); 2009 not ranked (not_available); 2010 not ranked (withheld_disclosure); 2011 not ranked (withheld_disclosure); 2012 not ranked (withheld_disclosure); 2013 4-5; 2014 5; 2015 7; 2016 not ranked (suppressed); 2017 5-6; 2018 5; 2019 5-6; 2020 not ranked (suppressed); 2021 6-7; 2022 6; 2023 6-7; 2024 7-8.

**R&D intensity, 2024** (each from the 2024 release):

| NAICS | Industry | Domestic R&D employees (thousands) | R&D employees per 100 domestic employees | Domestic R&D per R&D employee (USD thousands) |
|---|---|---|---|---|
| 21-23, 31-33, 42-81 | All industries | 2,130 | 9.2% | 359.2 |
| 31-33 | Manufacturing industries | 1,032 | 10.1% | 392.6 |
| 3361-63 | Motor vehicles, bodies, trailers, and parts | 111 | 11.7% | 286.4 |
| 336 | Transportation equipment | 197 | 10.2% | 360.7 |
| 3364 | Aerospace products and parts | 73 | 9.2% | 494.2 |
| 333 | Machinery | 101 | 10.2% | 217.2 |
| 334 | Computer and electronic products | 272 | 25.7% | 424.7 |
| 3344 | Semiconductor and other electronic components | 104 | 35.8% | 502.0 |
| 335 | Electrical equipment, appliances, and components | 25 | 8.4% | 280.1 |
| 325 | Chemicals | 227 | 16.3% | 632.9 |
| 3254 | Pharmaceuticals and medicines | 176 | 25.5% | 758.0 |
| 5112 | Software publishers | 148 | 30.4% | 425.6 |
| 5417 | Scientific research and development services | 124 | 35.2% | 273.8 |

Autos over 2015-2024: R&D employees 101, 92, 92, 110, 108, 101, 108, 110, 108, 111 thousand; R&D employees per 100 employees 11.3, 8.5, 10.8, 11.5, 10.4, 12.1, 12.1, 12.3, 11.8, 11.7; R&D per R&D employee $188, 238, 260, 233, 223, 229, 245, 298, 302, 286 thousand.

**BEA R&D investment, motor vehicles, 1959-2025.** In 2025 BEA's motor-vehicle line was $36,187 million. That is 4.4% of business R&D investment and 8.4% of manufacturing's. Its highest share of business R&D investment was 16.8%, in 1959.

| Year | Motor vehicles (USD m) | Business R&D investment (USD m) | Share of business | Share of manufacturing |
|---|---|---|---|---|
| 1959 | 705 | 4,197 | 16.8% | 17.0% |
| 1970 | 1,414 | 10,846 | 13.0% | 13.4% |
| 1980 | 4,731 | 31,987 | 14.8% | 16.2% |
| 1990 | 9,112 | 85,642 | 10.6% | 14.1% |
| 2000 | 16,366 | 189,171 | 8.7% | 12.4% |
| 2010 | 11,954 | 263,670 | 4.5% | 6.5% |
| 2020 | 25,888 | 537,116 | 4.8% | 8.2% |
| 2025 | 36,187 | 817,491 | 4.4% | 8.4% |

## What it does not show (caveats)

- **Two concepts, never combined.**
  - BERD measures R&D *performed* in the United States by companies, whoever pays for it.
  - BEA's Table 5.6.5 measures R&D *capitalized as investment* and allocated to the industry that funds and owns it. BEA builds it largely from NCSES data with national-accounts adjustments.
  - The two levels and shares differ and are not interchangeable. Neither is the R&D embodied in purchased parts or equipment.
- **Company-level classification.** BERD assigns all of a company's R&D to one industry: its dominant business code for domestic R&D, or the sampling-frame code if none is reported.
  - An automaker's battery, software or autonomy R&D counts as autos.
  - R&D done for automakers by suppliers classified elsewhere (semiconductors, software, engineering services 5413, R&D services 5417) does not.
  - Rows can move between releases: autos' domestic employment is 1,088 thousand in the 2016 release and 852 thousand in the 2017 release. A change in a large company's industry code and the 2017 coverage change (5+ to 10+ domestic employees) can both shift a row; the tables do not say which applies.
- **Coverage break before 2018.**
  - BERD covered companies with 5+ domestic employees in 2008-2016 and 10+ from 2017.
  - From 2018 its statistics represent companies that performed or funded $50,000 or more of R&D. NCSES states that 2018+ estimates are not comparable with earlier years.
  - Every pre-2018 row is flagged (`coverage_note`, and `quality_note` in the observations). Charts mark the break with a dashed line.
  - NAICS basis also changes: 2002 for 2008, 2007 for 2009-2013, 2012 for 2014-2019, 2017 from 2020.
- **Suppressed years are not filled.**
  - Autos' R&D performed is not available for 2008-2009 and withheld (D) for 2010-2012.
  - NCSES published ranges instead of estimates for 2016 (0-47,558, uninformative) and 2020 (23,516-23,521).
  - These are kept as `suppressed` with the range in `quality_note`; shares for them are given only as ranges.
- **Vintages.** The R&D-performed series is Table 58 of the 2024 release (revised). The employment and R&D-per-employee measures are each survey year's original release (not revised). The R&D-employee share in `J5_berd_auto_share.csv` therefore uses same-release numerators and denominators, and the two share series are not on the same vintage.
- **Intensity denominators** are employees of the companies in the BERD frame (R&D performers and funders), not all industry employment. R&D per R&D employee includes non-labour costs such as materials, prototypes, depreciation and purchased services.
- **Leaf-row ranks** depend on how finely NCSES publishes each sector. Autos (3361-63) is a four-digit group; comparators range from three- to six-digit rows and residual 'other' rows. Withheld rows cannot be ranked, so rank bounds are given.
- **Not measured here:** R&D quality or output (patents are in the module's patent workstream), spillovers to other industries, and where the R&D is located within the US.

## Sources and reproduction

- `nsf_berd` (`config/capability_space/sources/nsf_berd.yml`) and `bea_nipa_rd_investment` (`config/capability_space/sources/bea_nipa_rd_investment.yml`). Fetched by `scripts/capability_space/fetch_rd.R`: one request per published file, cached by vintage. The BEA table is a single API request with the module key, and the key is scrubbed from the saved response.
- This output: `Rscript scripts/capability_space/diag_anchor_rd.R`. Helpers: `R/capability_space/cs_rd.R`. Tests: `tests/testthat/test-capability-space-rd.R`.
