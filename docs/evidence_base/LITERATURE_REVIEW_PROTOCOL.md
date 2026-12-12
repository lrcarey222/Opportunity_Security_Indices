# Literature review protocol

Protocol version 0.1.0 (`config/evidence_base/search_protocol.yml`). This is a **structured, reproducible evidence
review**, not a systematic review: the corpus began from a purposive seed list and the screening of database results is
only partly complete. Do not describe it as exhaustive.

## 1. Sources and order of preference

1. Peer-reviewed journal articles with original empirical research.
2. Working papers from established series (NBER, CEPR, IMF, World Bank, Federal Reserve, OECD), recorded with their
   published version when one exists (one study record; the other version under `related_versions`).
3. Government programme evaluations and independent audits (GAO, inspectors general, CBO, National Audit Office,
   European Court of Auditors).
4. International organisation research (OECD, IEA, IMF, World Bank, WTO).
5. Historical and institutional case studies; engineering and project-economics research.
6. Theory and reviews: included, but classified so they are never counted as observed effects.

Databases: OpenAlex (scripted, `scripts/51`), Crossref (bibliographic verification), RePEc/IDEAS and NBER (manual),
Semantic Scholar and Google Scholar (manual citation tracing only), agency evaluation sites. Licensing: bibliographic
metadata, original summaries, short quotations (< 30 words) with locations, and links only. No paywall circumvention;
no full-text redistribution. PDFs read during extraction are kept in the git-ignored `scratch_eb/` folder and never
committed.

## 2. Search protocol

Each query in `search_protocol.yml` has an id, module (sectors, tools, complementarity, sequencing, clusters,
institutions, interoperability, resilience) and a stance. **Every module carries at least one `skeptical` query**
written to surface null, negative and contradictory results (e.g. Q05 "business subsidies no effect employment
productivity additionality", Q21 "subsidy race retaliation trade diversion industrial policy").

For every run `scripts/51` appends to `data/evidence_base/discovery/search_log.csv`: run date, query id, module,
stance, database, query text, date range, total hits, records retrieved, protocol version, status. It writes the
deduplicated, screened candidates to `data/evidence_base/discovery/candidates.csv` with the screening decision and
reason, a corpus match, and a possible-version flag (title similarity >= 0.85 and within four years of a corpus study).

Run 1 (2026-12-09): 24 queries, 600 records retrieved, 583 after deduplication, 366 passed the rule-based first screen
(see the log). Those 366 are **not yet screened by a reviewer**; they are the discovery backlog.

### Inclusion criteria
* Research on an instrument in the taxonomy (`instrument_crosswalk.csv`) or on an institutional arrangement or
  coordination mechanism.
* An outcome in the outcome taxonomy (`outcomes.csv`).
* A credible venue as above.

### Exclusion criteria
* Advocacy without original evidence or a stated synthesis method.
* Studies whose only outcome is announced investment with no counterfactual (unless recorded as descriptive).
* Duplicate versions (recorded as related versions).

### Screening stages and statuses
| Stage | Status set | Who |
|---|---|---|
| Retrieved by a query | `discovered` (candidates.csv) | script |
| Title/abstract rule screen | `screened` (screen_decision, screen_reason) | script |
| Abstract reviewed for relevance | `abstract_reviewed` | AI or researcher |
| Full text read | `full_text_reviewed` | AI or researcher |
| Extracted into a study record | `draft_extraction` | AI or researcher |
| Second-pass source check | `source_checked` | independent AI pass (`verified_by: ai_second_pass`) or researcher |
| Researcher verification | `researcher_verified` | named researcher only |
| Model calibration approval | `approved_for_model_calibration` | named researcher only |

## 3. Seed corpus (Phase 2, run 2026-12-09)

The prompt's seed list (section 21) was converted into 11 thematic batches (sector targeting; foundations and
critiques; innovation finance; directed technical change and clean-technology learning; deployment and EV/battery
policy; investment incentives and public finance; trade protection; resilience and critical minerals; clusters and
place-based policy; institutions and political economy; international coordination). Skeptical and failure-oriented
studies were added deliberately (e.g. Wallsten 2000 on SBIR crowding out, Lazzarini et al. 2015 on BNDES, Slattery and
Zidar 2020 on state incentives, Grubler 2010 on French nuclear costs, Probst et al. 2020 on Indian solar local content,
Fajgelbaum et al. 2020 and Flaaen and Pierce on the 2018-19 tariffs). Each extraction agent also returned up to four
citation leads, prioritising null and contradictory findings; these are logged in
`data/evidence_base/discovery/citation_leads.csv` for the next round.

## 4. Citation tracing

Backward tracing: the reference lists of reviews in the corpus (Juhász, Lane and Rodrik 2024; Pack and Saggi 2006;
Slattery and Zidar 2020; Juhász and Lane 2024). Forward tracing: OpenAlex `cites:` filter on corpus works (to be run
per study in Phase 6; see `README.md`). Leads are recorded with the reason they were found.

## 5. Round 2 request list (2026-12-10)

`data/evidence_base/discovery/newsroom_request_list.csv` (summary in `NEWSROOM_REQUEST_LIST.md`) lists 190 studies for the
next extraction round: the 12 abstract-only corpus studies, 42 citation leads, and 71 studies from a targeted search of the
largest gaps (production support, de-risking finance and construction risk, critical minerals and grid equipment,
international coordination and ecosystem instruments), plus 65 items of 2021-2026 US policy evidence on ARP, IRA,
IIJA and CHIPS from a second search by law (mostly audits, scoring and early working papers). Paywalled items (58) are requested through RMI Newsroom. Licensed
full texts obtained this way are read for extraction and are not committed to the repository.

Round 2 (2026-12-11): the 65 citation leads from extraction waves 1-4 that were neither in the corpus nor on list 1 were
resolved through OpenAlex and Crossref and screened by one AI pass (relevance, duplication, existence). 63 are listed in
`data/evidence_base/discovery/newsroom_request_list_2.csv` (ids NR2-nnn; summary in `NEWSROOM_REQUEST_LIST_2.md`); 22
need a Newsroom request.

## 6. Updating (Phase 6 workflow)

1. Re-run `scripts/51` (the log is appended, so earlier runs stay reproducible); set `OPSI_EB_SEARCH_DATE`.
2. Review `candidates.csv` rows with `screen_decision = screened_in` and no `corpus_match`; check
   `possible_version_of` first (a published version of a corpus working paper updates that study record; never add a
   second study).
3. Extract new studies with `STUDY_TEMPLATE.yml`; run `scripts/50 --check --files <file>`.
4. Second-pass check, then researcher verification.
5. Update `curated/claims.yml` stances and `last_review_date`; note changed assessments in the claim's `history`.
6. Rebuild (`scripts/50`, `scripts/52`). Git history preserves earlier assessments; claim history lines record what
   changed and why.
