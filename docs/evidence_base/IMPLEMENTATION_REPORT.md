# Evidence Base v0.1.0: implementation report

Built 2026-12-09/10 in the worktree `osi-worktrees/evidence`, branch `feat/industrial-policy-evidence-base` (off main
443c53de). **AI-provisional throughout. Nothing is researcher-verified.**

## 1. What was built

| Deliverable (brief section 30) | Where | State |
|---|---|---|
| 1 Architecture and repository audit | `EVIDENCE_BASE_ARCHITECTURE.md` | Done |
| 2 Literature review protocol | `LITERATURE_REVIEW_PROTOCOL.md`, `config/evidence_base/search_protocol.yml` | Done |
| 3 Evidence quality framework | `EVIDENCE_QUALITY_FRAMEWORK.md` | Done |
| 4 Taxonomy crosswalks | `POLICY_TAXONOMY_CROSSWALKS.md`, `config/evidence_base/*.csv` | Done; reuses IPS ids, proposes 3 backward-compatible extensions |
| 5 Relational evidence database | `data/evidence_base/` (YAML) -> `outputs/evidence_base/tables/` (CSV); `DATA_DICTIONARY.md` | Done |
| 6 Discovery and ingestion scripts | `scripts/51_discover_literature.R`, `R/evidence_base/eb_discovery.R` | Done; 2 logged OpenAlex runs (24 queries each) |
| 7 Extraction and verification workflow | `STUDY_TEMPLATE.yml`, `scripts/50 --check`, verification ladder, README workflow | Done |
| 8 Foundational corpus | `data/evidence_base/studies/` (57 records) | Done |
| 9-14 Reviews | `INSTRUMENT_EFFECTIVENESS_REVIEW.md`, `POLICY_COMPLEMENTARITIES_AND_CONFLICTS.md`, `POLICY_SEQUENCING_REVIEW.md`, `INSTITUTIONAL_EVIDENCE_REVIEW.md`, `INTEROPERABILITY_EVIDENCE_REVIEW.md`, `NEIS_CLAIM_ASSESSMENT.md` | Done |
| 15 Sector reviews | `sectors/` (6) | Done |
| 16 Machine-readable registries | `outputs/evidence_base/` CSV + JSON; `curated/parameters.yml` | Done |
| 17 Publication-quality evidence maps | Interactive maps in the explorer | **Partial**: no static print figures yet |
| 18 Research interface | `scripts/52` -> `outputs/evidence_base/explorer.html` (13 views, offline) | Done |
| 19 PAM export specification | `PAM_EXPORT_SPECIFICATION.md`, `pam_export.json` | Done |
| 20 Research gaps | `RESEARCH_GAPS_AND_PRIORITIES.md` | Done |
| 21 Automated tests | `tests/testthat/test-evidence-base.R` (86 expectations, all passing) | Done |
| 22 README and workflow | `README.md` | Done |

Engine: pure R functions in `R/evidence_base/` (compile, 10 validation families, synthesis, query, export gate,
discovery helpers). IO in `scripts/`. Only `yaml`, `jsonlite`, `curl` are needed. `scripts/53` answers the nine
section-23 questions from the command line.

## 2. Literature coverage

* **57 studies**, 63 policy cases, **242 findings**, **116 effect estimates**. Pillars: tools 47, institutions 20,
  sectors 13 (multi-tagged). Designs: difference-in-differences 10, observational regression 10, structural 8, natural
  experiment 5, theory 5, reviews 4, audits/evaluations 3, plus RD, IV, case studies, calibrated and GE models.
* Full text read for 46 studies (open working-paper or open-access versions). 11 were recorded from abstracts only
  (NBER outage, paywalls, bot blocks): Choi and Levchenko, Lerner, Wallsten, Li et al., Kremer et al., Gholz and Hughes,
  Juhász and Lane, Lovering et al., Coe and Helpman, Rotunno and Ruta, and part of Wang. They carry no estimates.
* Three substitutions were made and recorded: Goldstein and Narayanamurti (the hinted title did not exist), Garcia-Macia
  and Sollaci (published 2025 version), and GAO 2024 on the National Defense Stockpile (no credible empirical
  evaluation of a critical-minerals stockpile or price floor exists; that absence is itself a finding).
* Direction of findings: 74 favourable, 58 adverse, 35 null, 43 mixed, 32 mechanism-only. The corpus was built to
  include skeptical and failure-oriented studies, and it does.
* Discovery: 600 OpenAlex records per run, 353 pass the rule screen and are not yet reviewed; 44 citation leads (mostly
  null or contradictory) are logged for the next round. This is a purposive seed corpus, **not a systematic review**.

## 3. Verification status

| Item | source_checked (independent AI pass) | draft_extraction | abstract_reviewed | researcher_verified |
|---|---|---|---|---|
| Findings (242) | 152 | 64 | 26 | 0 |
| Effect estimates (116) | 100 | 16 | 0 | 0 |

The second pass checked every estimate it could reach. It confirmed 195 items, corrected 49 and could not check 9.
Corrections included a sign error (Javorcik's horizontal-linkage coefficient, where pdftotext had dropped the minus
glyph), page and table locations, and findings whose positive headline hid a null result. Eight checked estimates are
benchmark fixtures in the tests (Zwick and Mahon, Criscuolo et al., Flaaen and Pierce, Fajgelbaum et al.). They still
need a researcher to confirm them against the publications before they count as manually verified benchmarks.

## 4. Preliminary findings (provisional)

* **Instrument x outcome synthesis** (147 groups): 73 mixed, 27 adverse, 23 conditional, 22 theoretical only, 12 null,
  2 supported. Mixed evidence is the norm. Interpret the two "supported" cells with care: the category is assigned
  mechanically at policy-case level (see the limitations in section 8).
* **Additionality.** Capital incentives change investment (bonus depreciation semi-elasticity 3.69, larger for small,
  cash-constrained firms [zwick2017tax-e1, -e2]; UK regional grants raised employment and investment
  [criscuolo2019causal-e1, -e3]). The same UK study finds no TFP effect [criscuolo2019causal-e4], and incentive deals
  cost a mean $108,000 per promised job [slattery2020evaluating-e3]. Activity is induced; productivity and net benefit
  usually are not shown.
* **Creating an industry versus a sustainable one.** Chinese shipbuilding support raised output and share, but returned
  about 18% of its cost in profit. Entry subsidies were wasteful, and there was no learning-by-doing
  [barwick2025industrial]. Korean HCI raised revealed comparative advantage and productivity in targeted sectors
  [lane2025manufacturing], with no welfare test.
* **Downstream and international effects.** Protection costs show up downstream and abroad. The 2018-19 tariffs lowered
  manufacturing employment through input costs and retaliation [flaaen2026disentangling-e2, -e3] and cost buyers
  about $51bn (modelled) [fajgelbaum2020return-e2]. A local-content rule raised Indian solar bids by about 5-6%
  [probst2020shortterm]. Battery-subsidy gains are captured mainly by the subsidising country
  [barwick2025drive].
* **Design matters more than the instrument label.** Output-based wind support beat upfront grants on generation
  [aldy2023investment]. Temporary, counter-cyclical and performance-based support did better than entry subsidies
  [barwick2025industrial]. Competition-friendly dispersion of subsidies was associated with higher TFP
  [aghion2015industrial].

## 5. Contradictions to NEIS hypotheses

| Claim | Provisional verdict |
|---|---|
| C07 Complementary packages outperform isolated interventions | **Unsupported empirically.** No positive policy-policy complementarity is established in the corpus. Stacked subsidies lowered returns in shipbuilding. The three empirically established interactions are all conflicts or substitutions. |
| C04 Narrow security fences beat broad self-sufficiency | **Untested.** Broad measures are costly, but narrow ones also failed (no stockpile release criteria; the solar duties gave domestic makers little) |
| C14 Interoperability improves collective strategic outcomes | **Weak.** No study measures a strategic outcome of coordination; gains are uneven and defection pays on steep learning curves |
| C13 Allied specialization reduces costs | **Weak.** Evidence is against autarky, not for allied-only arrangements |
| C02 / C09 Domestic manufacturing and deployment build capability | **Mixed.** Spillovers are uneven, often negative for a given plant, absent in mature segments, and frequently captured abroad |
| C10 Place-based coordination | **Mixed.** Local activity rises; national gains are largely offset by displacement |
| C05 Instruments should match barriers | **Supported with qualifications** (moderate, the highest confidence of the 14). No claim reaches high. |

The IPS sequencing rules have no direct comparative evidence. `learning_before_protection` is contradicted as literally
worded (Juhász 2018), and a rewording around steep, capturable learning is proposed. Yards & Fences should record which
specific failure a "strategic" label rests on (C01).

## 6. Model-ready parameters

**None.** The registry holds 30 parameters: 22 `observed_estimate` that cite corpus estimates and are blocked pending
human approval, and 8 `data_gap` (investment additionality, cost trajectory, disruption effects, public-finance
additionality, project completion probability, interaction effects, administrative costs, cross-border spillovers).
`pam_export.json` carries no values, as specified.

## 7. Most important outstanding research requirements

The full ranked list of 15 is in `RESEARCH_GAPS_AND_PRIORITIES.md`. The first five:

1. Researcher verification of the 116 estimates. Until this is done, nothing can reach the Portfolio Allocation Model.
2. Full-text extraction of the abstract-only studies that anchor live contradictions (Gholz and Hughes, Li et al.,
   Lovering et al., Wallsten).
3. Whether supply concentration predicts realised disruption damage. This underpins the exposure and need scores.
4. Effectiveness evidence for critical-minerals instruments (stockpiles, price floors, offtake-backed finance).
   There is none.
5. Null and adverse studies of the canonical success cases (HCI plant-level misallocation, Japanese targeting, US
   tinplate), to rebalance C02 and C03.

Of the instrument x barrier pairs the IPS ontology rates as a match, 228 have no evidence in the corpus. The widest
holes are production support (price floors, CfDs, revenue guarantees), construction risk, and de-risking finance.

## 8. Known limitations

* The evidence map indexes a finding to every instrument and barrier of its policy case. A study that evaluates a
  multi-instrument package therefore shows up under each instrument. Read map cells together with their findings.
* Quality ratings and claim confidences are AI judgements.
* Static, print-ready figures are not yet produced.
* Cluster archetypes are not crosswalked; no cluster module exists in the repository yet.
* The interface is a standalone HTML demonstrator. It is not integrated into the dashboard, and the AIB policy-strength
  layer in architecture section 8 is a proposal only. No production scoring was changed.

## 9. Update 2026-12-10: extraction waves 2-3

* **Corpus:** 177 studies (from 57), 207 policy cases, 735 findings, 384 effect estimates. The new records come from the
  free priority-1 and priority-2 items on the request list, 12 licensed full texts from RMI Newsroom (kept in the
  git-ignored `data/evidence_base/fulltext/`), and the upgrade of Lovering et al. and Rotunno and Ruta to full text.
  `data/evidence_base/discovery/newsroom_request_status.csv` shows which request-list items are now in the corpus.
* **US policy 2021-2026:** 88 policy cases carry the new `legislation` field (IRA, IIJA, CHIPS, ARP), and
  `US_POLICY_EVIDENCE_REVIEW.md` summarises them. Most of this evidence is audits, scoring and trackers; the ex-post
  causal studies are 2025-26 working papers.
* **Direction:** 171 favourable, 258 adverse, 87 null, 164 mixed, 55 mechanism-only. The adverse share rose with the
  audits.
* **Verification:** 342 of 384 estimates and 285 of 735 findings are source-checked by an AI pass. To save usage, the
  wave-3 checks covered **effect estimates only**; that is the source of the 155 `verification_order` warnings. 399
  findings are draft and 51 are abstract-only. Nothing is researcher-verified.
* **Gaps:** IPS-rated instrument x barrier pairs with no evidence fell from 228 to 141.
* **Claims:** C07 and C14 moved from very_low to low, after causal evidence that the 45W lease credit undid the 30D
  content rules and that unilateral entity listings leaked until allies aligned. C05 remains the only moderate claim.
  Germany's PV collapse and the modest assembly response to content-tied EV credits weaken C09.
* **Parameters:** 31 in the registry; 26 are blocked pending review and 5 are data gaps. Investment additionality
  (51% of solar additions inframarginal), disruption effects and project completion now cite estimates. None is
  model-ready.
* **Instrument review:** section 9 (waves 2-3 updates) was appended to `INSTRUMENT_EFFECTIVENESS_REVIEW.md` on 2026-12-11.

## 10. Update 2026-12-11: wave 4 (remaining free items)

* 17 more studies, all read in full text. The corpus now has **194 studies**, 229 policy cases, 805 findings and 429
  estimates. Most of the new studies are null or contradictory citation leads, plus a few US policy items (GAO on Buy
  America waivers, CRS on 45X, the BIS Section 232 report on transformers, and a paper on the IRA's electoral
  returns). The checker confirmed all 45 estimates it reviewed.
* Four priority-2 items thought to be missing were already in the corpus under different titles.
* 58 new claim links are listed in `NEIS_CLAIM_ASSESSMENT.md` ("Changes after wave 4"). Four contradict a claim: C02
  (Aitken and Harrison), C10 (Neumark and Kolko, twice) and C05 (Lach). Confidence levels were not re-assessed.
* Everything on the request list with a free copy is now extracted. What remains is the 33 Newsroom requests, 2 items
  marked "Check", the leads, and the OpenAlex backlog.

## 11. Update 2026-12-12: wave 5 (request list 2, free items)

* 41 studies from request list 2. The corpus now has **235 studies**, 280 policy cases, 965 findings and 496 estimates.
  Direction: 209 favourable, 340 adverse, 125 null, 232 mixed, 59 mechanism-only. 34 of the 41 were read in full; 7
  were recorded from abstracts because every free copy was bot-blocked. The checkers confirmed 62 estimates, corrected
  5 and could not check 2.
* 133 new claim links (19 contradicting) are listed in `NEIS_CLAIM_ASSESSMENT.md` ("Changes after wave 5"). Most bear
  on C10 and C09. Confidence levels were not re-assessed.
* IPS-rated instrument x barrier pairs with no evidence: 134.
* The duplicate check now flags only links that claim to be versions (working paper, preprint, published, earlier or
  later version). Follow-up reports and companion works are separate studies.
* What remains: 22 Newsroom requests from list 2 and 33 from list 1, 27 new citation leads from this wave, and the
  OpenAlex backlog.
* **Claims re-assessed after waves 4-5 (2026-12-12).** The 191 new links were audited: 160 kept, 21 changed, 10
  dropped. C12 (institutional capacity constrains design) rose from low to **moderate**. That rests on one causal
  procurement study (draft) plus about 25 audits, which are selected for problem programmes. C10 (place-based
  coordination) stays low but is weakened: four causal studies find no net employment effect or gains offset by losses
  nearby. C09 now leans against domestic capability. C05 and C12 are the only claims at moderate confidence. See
  `NEIS_CLAIM_ASSESSMENT.md` ("Re-assessment after waves 4-5").

## 12. Update 2026-12-12: depth review after wave 5

Emphasis moved from corpus growth to synthesis, verification and relevance to NEIS. Summary in
`POLICY_IMPLICATIONS_REPORT.md`.

* **Instrument attribution fixed.** Package-level findings were credited to every instrument in their bundle (71% of
  findings sat on multi-instrument cases). Policy cases now carry `primary_instrument`, and findings carry
  `instrument_attribution` (single / primary / package). All 199 multi-instrument cases were audited: 57 now have a
  primary instrument; the rest are packages. Package results no longer decide instrument categories (216 cells are
  `package_evidence_only`). This makes instrument-level evidence visibly thinner, and more honest.
* **Claim registry restructured.** Each claim now has a `claim_type`, the `neis_proposition` (what NEIS methodology
  actually says, with doc citations), a `tested_formulation` and a `verdict`. Contradicts links carry
  `strength`: 10 genuine contradictions remain; 43 were qualifications and are now recorded as `qualifies`.
  Confidence changes: C01 low to moderate (strategic Need and Prize already embed public rationales); C04 very_low to
  low (node-level targeting as AIB practises it). C01, C05 and C12 are moderate; none is high.
* **Targeted discovery.** 35 items across the seven priority areas
  (`data/evidence_base/discovery/newsroom_request_list_3.csv`, NR3 ids). The 6 free priority-1 items were extracted,
  bringing the corpus to 241 studies, 993 findings and 508 estimates; 11 of 12 new estimates were source-checked.
* **New and updated syntheses:**
  * `DESIGN_GUIDANCE.md` (new): conditional guidance that separates prerequisites, demonstrated complementarities and
    untested combinations.
  * Institutional review §12: first- and second-best US options; 19 new cases.
  * Interoperability review §10: four-regime comparison; 16 new cases.
  * Parameters: 42 in the registry, none approved.
  * Research gaps: revised around the seven priorities.
* **Verification queue.** `REVIEW_QUEUE.md` and the Queue sheet of the review workbook (`scripts/60`) rank 100
  records by importance to NEIS recommendations and the Portfolio Allocation Model.
