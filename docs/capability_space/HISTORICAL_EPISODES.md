# Historical automotive competition and industrial-policy episodes

Registry: `data/capability_space/events/<event_id>.yml` (compiled by `scripts/66_build_capability_space.R` into
`tables/events.csv`). Curated numbers (source `curated_auto_history`, 111 rows, every row with citation, URL and
table/page location) are split in two:
- `data/capability_space/curated/auto_history_observations.csv` has the 29 OICA, EU and USTR rows and is in git.
- `data/capability_space/curated/restricted/auto_history_wards_atsumi2017.csv` has the 82 US-Japan 1974-1995 rows.
  They come from Ward's via Atsumi 2017 and may be cited but not redistributed, so the file is git-ignored and
  kept locally only.

The event narratives therefore describe the US-Japan series qualitatively. They quote only the MITI VER ceilings,
which are policy parameters.

The registry is neutral by design: each episode lists capability mechanisms as *possible* accumulation or
erosion, and none of the entries assumes that competition, protection or domestic ownership is good or bad.

| Event | Episode | Dates | Data readiness | Suitability |
|---|---|---|---|---|
| EVT-USA-JPN-IMP-1974 | Japanese car import competition in the US | 1974-1981 | Curated US sales, import share 1974-84 and Japanese exports (local only, Ward's-derived); BDS from 1978, patents from 1976; model-level data licensed | descriptive_benchmark |
| EVT-USA-JPN-VER-1981 | Japanese VER on cars | 1981-04 to 1994-03 | VER limits JFY1981-93, exports 1974-95 curated (local only, Ward's-derived); model-level data licensed (BLP-type) | causal_candidate |
| EVT-USA-JPN-FDI-1982 | Japanese transplants (Honda Marysville onward) | 1982-1995 | Transplant output 1982-95 curated (local only, Ward's-derived); plant list in module; CBP only from 1998; plant microdata restricted | causal_candidate |
| EVT-USA-KOR-ENT-1986 | Hyundai entry into the US | 1986-02 | One company-sourced sales figure; brand data licensed | descriptive_benchmark |
| EVT-USA-KOR-FDI-2005 | Hyundai Alabama (2005), Kia Georgia (2009) | 2005, 2009-11 | CBP 1998-2023, ASM 2002-2021, Atlas 1995- in module; dates partly from secondary sources | causal_candidate |
| EVT-USA-MEX-NAFTA-1994 | NAFTA auto rules of origin | 1994-2020 | Atlas only from 1995 (no pre-period); employment series in module | causal_candidate |
| EVT-USA-MEX-USMCA-2020 | USMCA auto rules of origin | 2020-07-01 onward | Census HS/NAICS trade 2013-2025 in module; content labels not in module | causal_candidate |
| EVT-CHN-WTO-2001 | China WTO accession, auto tariffs | 2001-2006 | Atlas from 1995; no Chinese firm data | unclear |
| EVT-CHN-JV-1994 | China JV requirement / 50% cap | 1994-2022 | No pre-period; key studies use licensed model data | causal_candidate |
| EVT-CHN-JVL-2018 | Removal of China's ownership caps | 2018-2022 | OICA production 2015-2024 curated; little else | unclear |
| EVT-CHN-NEV-2009 | Ten Cities, NEV subsidies, dual credits | 2009 onward (dual credit 2017-09-27 / 2018-04-01) | OICA, Atlas, patents in module; NEV and export series (CAAM) not collected | causal_candidate |
| EVT-CHN-USA-TSL-2019 | Tesla Shanghai | 2019-01 onward | Dates from a secondary source; no supplier data | descriptive_benchmark |
| EVT-AUS-EXIT-2013 | Australian manufacturing exit | announced 2013-05 to 2014-02; closed by 2017-10 | OICA production curated (2011-12, 2015-17, 2019-24); worker/firm data restricted | causal_candidate |
| EVT-EUU-CHN-CVD-2023 | EU exposure to Chinese BEVs and CVDs | investigation 2023-10-04; definitive 2024-10-29 | Investigation-period volumes and quarterly imports curated; Comext/EEA not in module | causal_candidate |
| EVT-USA-CHN-301-2018 | Section 301 List 1 (25%) incl. EVs | 2018-07-06 | Census HS trade 2013-2025 in module | causal_candidate |
| EVT-USA-CHN-301-2024 | Section 301 EVs to 100% | 2024-09-27 | Very short post-period | neither |
| EVT-USA-IRA-2022 | IRA 30D / 45X | 2022-08 to 2025-09 (30D) | Plant lists, trade, CES in module | causal_candidate |

## Which episodes are most promising, and why none is clean

The most promising for causal work on capability are (1) the Japanese VER and transplant wave, because the VER
had a sharp start, a binding quantity limit in its early years, rich published model-level evidence (Feenstra
1988; Berry, Levinsohn and Pakes 1999) and staggered, dated plant openings for regional and supplier designs;
(2) the Australian exit, the only case of an announced, dated exit of a whole national assembly industry, which
directly tests capability depreciation; (3) the EU countervailing duties, whose firm-specific rates and
BEV-only scope give unusual cross-sectional variation; and (4) China's JV regime, for which within-China
variation in JV exposure has already supported quasi-experimental work (Bai et al. 2025). None is a clean natural
experiment. Every policy was a response to the competition it is meant to be used to study (the VER followed
the import surge; EU duties followed the Chinese import rise; Australia's exit followed falling assistance and
an exchange-rate shock), so treatment timing is endogenous. Each overlaps other large shocks (oil shocks and
early-1980s recessions, the mid-1990s peso crisis, COVID-19 and the chip shortage, concurrent NEV
subsidies and dual credits in China). Firms' responses, such as transplant production replacing exports or
Chinese exporters shifting to PHEVs and EU assembly, are part of the treatment rather than noise. And the outcome
data that would measure capability (plant productivity, supplier quality, design and process routines) are
mostly restricted or licensed and are not yet in the module.

## Gaps and open items

- No Chinese vehicle or NEV export series: CAAM pages were not accessed. OICA production for 2013-2014 and for
  China before 2011 was not collected.
- US import share stops in 1984 (Atsumi 2017 Table 1); a 1985-1995 series needs Ward's (licensed) or another
  source. The Atsumi rows themselves are Ward's-derived and stay out of git
  (`data/capability_space/curated/restricted/README.md`).
- Australian production for 2000-2010 is only available here as rounded Productivity Commission figures.
- Several dates rest on secondary sources (Hyundai Alabama, Tesla Shanghai) or on Evidence Base records (NAFTA,
  USMCA, IRA) rather than primary legal texts; these are flagged in each YAML.
- Atsumi (2017) Table 2 was read from a layout-garbled PDF extraction; row alignment was reconstructed and
  cross-checked (see row notes).
