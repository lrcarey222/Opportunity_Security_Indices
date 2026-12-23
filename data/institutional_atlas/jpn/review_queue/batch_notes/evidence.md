# Japan Atlas staging batch: evidence

Batch scope: Evidence Base links for Japanese programs and institutions (crosswalk fragments `program_evidence.csv`,
`institution_evidence.csv`), plus a list of Japanese audit and evaluation material for later extraction into the Evidence
Base. As of 2026-12-21. No registry YAML is written by this batch.

## What was done

* Read all 241 study files in `data/evidence_base/studies/`; 26 list `JPN` in `study.countries` (barwick2025drive,
  beason1996growth, boehm2019input, bown2020united, bown2024semiconductors, branstetter2002research, carvalho2021supply,
  caselli2020diversification, cea2024investing, deleidi2020neither, eichenauer2024mild, garciamacia2025industrial,
  gerarden2023demanding, gholz2021market, gilbert2017cost, goldberg2024industrial, irwin1996trade, koomey2017reply,
  lewis2007fostering, lovering2016historical, mancheri2019effect, negrine2025chips, oecd2025how, oecd2025recent,
  pack2006case, pinkovskiy2009growth). Five have a policy case coded `country: JPN` (beason1996growth, bown2020united pc4,
  branstetter2002research, negrine2025chips, pinkovskiy2009growth). Read all 46 curated institutional cases; INST-033 is
  coded JPN; INST-012, INST-027, INST-032 and INST-034 mention Japan.
* Linked findings and cases in the two permitted kinds only:
  * (a) findings about Japan or a Japanese program or institution, including pooled cross-country findings where Japan is
    in the sample (the note says so, and the limitations say no Japan-specific estimate is reported);
  * (b) findings about the same instrument type elsewhere, only where the Japanese program carries that instrument in the
    staged `program_instrument.csv` fragments (prog_* batches) or the IPS archetype. Every kind (b) note starts
    `Comparable instrument outside Japan (<country>):` and its limitations state that it is not evidence about the
    Japanese program or institution.
* Historical Japanese evidence (MITI-era consortia 1980-1992; sectoral targeting 1955-1998) is labelled
  `Historical Japanese evidence` and linked to `jp_meti` (successor to MITI) and, for the consortia, to
  `JPN-NEDO-RDD-GENERAL`; limitations say it does not concern current programs and does not isolate MITI.
* Row counts (after verification, see `## Verification`): program_evidence 54 rows (27 kind (a), 27 kind (b)) across 16 programs; institution_evidence 15 rows
  (11 kind (a), 4 kind (b)) across 6 institutions.
* evidence_class mapping (same as the Australian Atlas): causal_quasi_experimental and causal_structural ->
  `causal_research`; modelled -> `modelled_result`; associational and non-audit descriptive -> `administrative_record`
  (the Atlas vocabulary has no associational class); qualitative_mechanism, synthesis and curated cases ->
  `qualitative_institutional`; GAO / NAO / CRS / audit-type studies -> `descriptive_audit` (descriptive, not causal).
* All rows: source_id `evidence_base`, verification_status `ai_extracted` (the Evidence Base files were read this
  session; the underlying studies were not re-read), geography `Japan (national)`, date_accessed 2026-12-21. The
  limitations field carries the Evidence Base finding status (`draft_extraction`, `source_checked`, `abstract_reviewed`).
* No conflicting values arose (the links carry no amounts or dates of their own).

## Deliberately not linked (and why)

* boehm2019input, carvalho2021supply (Tohoku earthquake supply-chain propagation): about the Japanese economy but they
  evaluate no Japanese program or institution. Possible future context for the Economic Security Promotion Act supply-chain
  programs; not linked because that would read a rationale into a program the studies do not discuss.
* caselli2020diversification, oecd2025how, cea2024investing: Japan appears only as one country in an aggregate or as
  an investor origin; no Japanese program is described.
* gilbert2017cost-f4 (Fukushima accident costs mostly borne publicly): no Atlas program for nuclear liability or the
  Nuclear Damage Compensation and Decommissioning Facilitation Corporation exists in the master id list (see P2).
* irwin1996trade, bown2020united-f4, bown2024semiconductors-f2, INST-034 (1986 US-Japan Semiconductor Arrangement): the
  Japanese side (MITI export-price monitoring) is not a current Atlas program; candidate for a historical arrangement
  record if the arrangement layer wants one (see P3).
* mancheri2019effect-f3/f5 (WTO case DS433 brought by Japan with the US and EU against China's rare earth export
  restrictions): Japan's role is co-complainant; no Japanese institution is named in the findings and no Atlas program
  covers WTO litigation. Candidate for `international_arrangements` work, not linked here.
* barwick2025drive-f5 (China's battery whitelist shifted production away from Japanese and Korean suppliers): about
  Japanese firms, not a Japanese program.
* lewis2007fostering: Japan is in the 12-country review, but the findings concern 1990s-2005 wind support, before the
  2012 FIT and the 2018 Offshore Wind Act; local-content findings were not linked to JPN-OFFSHORE-WIND-INDUSTRY-VISION
  because the vision is coded `strategy_or_announcement`, not a local-content rule.
* doeoig2025regional (US hydrogen hubs): the US program is coded foak/demonstration/cluster coordination; JPN-H2-HUB-INFRA
  is coded `enabling_infrastructure`, so it is not the same instrument type.
* INST-009 for JPN-OIL-STOCKPILE / JPN-STRATEGIC-BUFFER-LNG: same instrument type (strategic stockpile) but the case
  concerns defence materials; left out to keep links close. Reviewer may add.

## Candidate Japanese audit and evaluation material (for later Evidence Base extraction)

All fetched 2026-12-21 directly from jbaudit.go.jp / report.jbaudit.go.jp, gyoukaku.go.jp and ndlsearch.ndl.go.jp unless
marked. Titles are given in Japanese with a faithful English rendering. None is yet in the Evidence Base, so none is linked.

### Board of Audit (会計検査院), reports requested by the House of Councillors Audit Committee (国会からの検査要請)

1. 国庫補助金等により独立行政法人、基金法人及び都道府県に設置造成された基金の状況に関する会計検査の結果について
   (Results of the audit of funds established with national subsidies at incorporated administrative agencies, fund
   corporations and prefectures). Report of December 2025 (令和7年12月; listed under 2025-12-24 reports), requested
   2024-06-10. PDF https://report.jbaudit.go.jp/org/pdf/071224_zenbun.pdf ; HTML
   https://report.jbaudit.go.jp/org/r07/YOUSEI1/2025-r07-Y1000-0.htm ; annex tables
   https://report.jbaudit.go.jp/org/pdf/071224_betsu_zenbun.xlsx . 222 pages. Text search of the PDF finds rows for the
   特定半導体基金 (Specified Semiconductor Fund, held at NEDO; METI), the 蓄電池の国内生産基盤確保 fund (domestic battery
   production base), 経済安全保障重要技術育成 (economic security critical technology, K Program), 革新的GX技術 (innovative GX
   technology) and 地域脱炭素 funds, with balances, drawdowns and return-to-treasury reviews. Relevant to
   JPN-SEMICONDUCTOR-FUNDS, JPN-RAPIDUS, JPN-ECONSEC-BATTERY, JPN-BATTERY-PRODUCTION-BASE-FY2021, JPN-NEDO-RDD-GENERAL,
   jp_nedo, jp_jst. Verifier note: with whitespace removed from the PDF text layer, グリーンイノベーション基金 (Green Innovation
   Fund) appears 10 times, 革新的ＧＸ技術 4 times and 経済安全保障重要技術 8 times, so the report does cover the Green
   Innovation Fund; its rows still need extracting (P1).
2. 官民ファンドにおける業務運営の状況に関する会計検査の結果について (Operations of public-private funds). Report of
   May 2025 (listed 2025-05-16), requested 2023-06-12. PDF https://report.jbaudit.go.jp/org/pdf/070516_zenbun.pdf ; HTML
   https://report.jbaudit.go.jp/org/r06/YOUSEI2/2024-r06-Y2000-0.htm . Covers 産業革新投資機構 (JIC), the DBJ 特定投資業務
   (specified investment operations) and 脱炭素化支援機構 (JICN), among others. Relevant to JPN-JIC-INVESTMENT,
   JPN-DBJ-SPECIFIED-INVESTMENT, jp_jic, jp_dbj.
3. 国会及び内閣に対する報告 (随時報告): 中小企業者等に対する新型コロナ特別貸付等に係る貸付債権等及び新型コロナ関連保証に係る
   保証債務等の状況について (COVID special loans and guarantees to SMEs), 2024-12-18. PDF
   https://report.jbaudit.go.jp/org/pdf/061218_zenbun.pdf . Covers 日本政策金融公庫 (JFC). Relevant to JPN-JFC-SME-FINANCE,
   jp_jfc (not energy-specific).
4. 随時報告: 租税特別措置（給与等の支給額が増加した場合の法人税額の特別控除制度）における教育訓練費に係る上乗せ税額控除の適用状況、
   検証状況等について (Use and verification of a special taxation measure: wage-increase credit training add-on),
   2025-01-15. PDF https://report.jbaudit.go.jp/org/pdf/070115_zenbun.pdf ; HTML
   https://report.jbaudit.go.jp/org/r06/ZUIJI2/2024-r06-Z2000-0.htm . Not an energy measure, but the only recent Board of
   Audit report found on how Special Taxation Measures are used and verified; relevant as Japanese evidence on
   tax-expenditure review (jp_mof, jp_nta; compare INST-028 for JPN-STRATEGIC-PRODUCTION-TAX, JPN-CN-INVESTMENT-TAX).
5. Pending (no report yet): requests of 2025-06-09 (employment-ice-age generation support) and 2026-07-06 (children
   policy; wage-increase environment measures, incl. METI) - not energy-specific.

### Board of Audit annual audit reports (決算検査報告), items found in the report database tables of contents

* FY2024 report (令和6年度): (3) NEDO 基盤技術研究促進勘定 assets - demand to return unneeded assets to the treasury
  (https://report.jbaudit.go.jp/org/r06/2024-r06-0290-0.htm ; also 2024-r06-0448-0.htm); 需要家側エネルギーリソースを活用した
  バーチャルパワープラント構築実証事業費補助金 - ineligible costs (ANRE) (2024-r06-0277-0.htm); 省エネルギー投資促進・需要構造転換支援
  事業費補助金 - improper piping in a subsidised system (2024-r06-0278-0.htm); 地域脱炭素移行・再エネ推進交付金 - improper solar
  design (MOE) (2024-r06-0355-0.htm); false work logs inflating personnel costs in METI / ANRE contracts and subsidies
  (2024-r06-0273-0.htm, 0275-0.htm, 0401-0.htm); 官民ファンド chapter (2024-r06-0537-0.htm); special-account section on the
  Energy Special Account (2024-r06-0690-0.htm#6sho1setsu1-3-6) and JBIC (2024-r06-0707-0.htm#6sho1setsu6-2-3).
  Base URL https://report.jbaudit.go.jp/org/r06/ .
* FY2021 report (令和3年度): JOGMEC unrecoverable mine-pollution compensation reserves - opinion (2021-r03-0288-0.htm);
  石油製品安定供給確保支援事業等 (petroleum product supply-security support and disaster information system)
  (2021-r03-0293-1.htm); NEDO prototype assets not recorded as agency property (2021-r03-0421-0.htm); 再生可能エネルギー等
  導入推進基金 project design (MOE) (2021-r03-0360-0.htm); TEPCO nuclear damage compensation, decommissioning and state
  support - special topic (2021-r03-0510-0.htm). Base URL https://report.jbaudit.go.jp/org/r03/ .
* FY2022 report (令和4年度): NEDO re-contracted equipment not managed as agency property (2022-r04-0500-0.htm); JOGMEC
  mine-pollution reserves follow-up (2022-r04-0342-0.htm); Fukushima renewable-energy support subsidy overpaid (ANRE)
  (2022-r04-0328-0.htm). Base URL https://report.jbaudit.go.jp/org/r04/ .
* FY2025 report (令和7年度, compiled November 2026): not yet in the report database (r07 table of contents returned 404 on
  2026-12-21). Individual items published so far (https://www.jbaudit.go.jp/report/new/kobetsu07.html) include
  ものづくり・商業・サービス生産性向上促進事業等における賃上げ要件に係る達成状況の確認等について (checking achievement of wage-increase
  conditions in the SME productivity subsidy; 2026-10-23; https://www.jbaudit.go.jp/report/new/kobetsu07/r081023_01.html),
  relevant to conditionality enforcement at jp_meti_sme. No GX, ESPA, semiconductor or hydrogen item was found in that list.
* No Board of Audit report specifically on the GX Economy Transition Bonds, the GX Promotion Organization, ESPA
  supply-assurance funds or the Rapidus support was found on 2026-12-21 (missing evidence, not absence: the FY2025
  database text was not yet available).

### Administrative project review and fund review (行政改革推進会議 / 行政事業レビュー)

* 基金の点検・見直しの横断的な方針について (Cross-cutting policy on reviewing funds), Administrative Reform Promotion Council,
  2023-12-20. https://www.gyoukaku.go.jp/review/kikin/R05oudantekinahousin.pdf (HTTP 200 checked).
* 基金ルールの見直しについて (Revision of fund rules), Council decision 2026-07-30.
  https://www.gyoukaku.go.jp/review/kikin/R08kikinru-runominaosi.pdf (HTTP 200 checked).
* 基金のガバナンス強化に向けた方向性について (Direction for strengthening fund governance), Council 2026-12-04.
  https://www.gyoukaku.go.jp/review/kikin/kikin-gabanansukyouka.pdf (HTTP 200 checked).
* Fund sheets (基金シート) and fund execution tables: https://www.gyoukaku.go.jp/review/kikin/index.html (FY2023-FY2026;
  e.g. R08zousei_1112.xlsx 公益法人等に造成された基金の執行状況一覧表); review sheets database: https://rssystem.go.jp ;
  autumn review (秋のレビュー) pages: https://www.gyoukaku.go.jp/review/aki/index.html . METI's own fund sheet pages
  (meti.go.jp/information_2/publicoffer/...) are linked from gyoukaku.go.jp but meti.go.jp returns 403 to scripts.

### Diet research (NDL and House of Councillors research office), from NDL Search (series not all confirmed)

* ラピダスをめぐる動向：最先端半導体の国産化に向けて (Developments around Rapidus), NDL, 2025-09-09.
  https://ndlsearch.ndl.go.jp/books/R100000039-I14470069
* 国の基金の現状と課題：コロナ禍以降を中心に (National funds: current state and issues since COVID), NDL, 2024-09-26
  (sibling record is 調査と情報; series to confirm). https://ndlsearch.ndl.go.jp/books/R100000039-I13741829
* 半導体産業に関する施策：九州地方の取組を中心に (Semiconductor industry measures, Kyushu), 2023-03-20.
  https://ndlsearch.ndl.go.jp/books/R100000039-I12716353
* デジタル時代の半導体産業と各国の政策：経済安全保障の観点を含めた考察 (2021-09).
  https://ndlsearch.ndl.go.jp/books/R100000039-I11723354
* 経済安全保障推進法によるサプライチェーンの強靱化：半導体、蓄電池等を特定重要物資に指定 (経済のプリズム, House of
  Councillors, 2023-01-27). https://ndlsearch.ndl.go.jp/books/R100000039-I12900183
* GX推進法改正案をめぐる国会論議：排出量取引制度の本格稼働 (立法と調査, House of Councillors, 2025-09-29).
  https://ndlsearch.ndl.go.jp/books/R100000039-I14783799
* 洋上風力発電の主力電源化に向けた課題 (2023-02). https://ndlsearch.ndl.go.jp/books/R100000039-I12647251
* GX経済移行債特集 (ファイナンス, MOF public-relations magazine, 2024-05-21) - government publication, not independent
  research. https://ndlsearch.ndl.go.jp/books/R100000039-I14932183

Diet research items are descriptive policy briefs; audits are descriptive compliance and execution evidence. Neither is
causal evidence of effectiveness.

## Open questions

* P1: Extract from the Board of Audit fund report (071224; it does mention the Green Innovation Fund) and its annex tables the rows for the Green Innovation Fund (NEDO), the post-5G fund,
  the ESPA supply-assurance funds and the GX-related funds, and extract findings into the Evidence Base so they can be
  linked as `descriptive_audit` to JPN-GI-*, JPN-SEMICONDUCTOR-FUNDS, JPN-RAPIDUS, JPN-ECONSEC-* and jp_nedo.
* P1: JPN-SEMICONDUCTOR-FUNDS, JPN-RAPIDUS, JPN-FEFTA-EXPORT-CONTROLS, JPN-FEFTA-INWARD-SCREENING (staged in
  prog_trade_security_semis) and JPN-NEDO-RDD-GENERAL (prog_finance) exist in staging as of 2026-12-22; the links use those
  ids. Re-check after merge that each linked program id and institution id survives.
* P2: The Evidence Base has only one study centred on a current Japanese program (negrine2025chips, RIETI, METI-affiliated,
  draft extraction). Independent Japanese evaluations (RIETI is not independent of METI) should be sought for semiconductor
  support, the Green Innovation Fund and the FIT/FIP.
* P2: No Atlas program covers nuclear accident liability / compensation (gilbert2017cost-f4; Board of Audit FY2021 special
  topic on TEPCO compensation). Decide whether one is in scope.
* P3: Whether a historical arrangement record for the 1986 US-Japan Semiconductor Arrangement belongs in
  `international_arrangements.yml` (then irwin1996trade and INST-034 could be linked to it).
* P3: Link to `jp_meti` of the 2019 Korea export-control finding rests on METI's FEFTA export-licensing role, recorded in
  the authority layer; reviewer to confirm.

## Corrections for existing records

* `data/institutional_atlas/aus/crosswalks/program_evidence.csv` and `institution_evidence.csv` contain near-duplicate
  rows for the same key (AUS-CEFC / au_cefc with geddes2018multiple-f1, -f4 and INST-043 appear twice with shorter and
  longer notes). Not edited (outside this batch); flagged for the Australian Atlas owner.

## Verification

Adversarial verification on 2026-12-22 of the evidence batch.

Checks run:
* Every `evidence_ref` resolves in the Evidence Base: all 59 + 15 original finding ids exist in
  `data/evidence_base/studies/*.yml`, and all INST-* ids exist in `data/evidence_base/curated/institutional_cases.yml`.
* The "Evidence Base finding status" in each limitations field matches the finding-level `verification_status` in the
  study file (all rows match). For every row tagged "Japan among the countries covered", the study's `countries` includes JPN.
* Every program_id and institution_id exists in the staged programs.yml / institutions.yml; there are no duplicate
  (id, evidence_ref) keys. Every evidence_class and theme is in jpn/vocab.yml; geography is always 'Japan (national)'.
* For kind (b) rows, the instrument match was checked against the staged program_instrument.csv or the IPS
  `instrument_archetype` (e.g. JPN-H2-CFD price_floor_cfd vs the Hinkley CfD; JPN-ADCVD-EMD trade_remedy;
  JPN-RARE-METAL-STOCKPILE strategic_stockpile). The JPN-OFFSHORE-WIND-ACT archetype is permitting_reform, but the
  staged program record (arts 10, 16 and 19) describes centralised public tenders that fix the FIT/FIP price, so the
  auction-design comparisons were kept.
* The audit and review URLs in the candidate list were re-fetched. These returned HTTP 200, and their page titles match
  the descriptions: 071224_zenbun.pdf, 2025-r07-Y1000-0.htm, 071224_betsu_zenbun.xlsx, 070516_zenbun.pdf,
  2024-r06-Y2000-0.htm, 061218_zenbun.pdf, 070115_zenbun.pdf, 2024-r06-Z2000-0.htm, 2024-r06-0290/0277/0278/0355/0537,
  2021-r03-0288/0293-1/0421/0510, 2022-r04-0328/0342, kobetsu07/r081023_01.html, the three gyoukaku.go.jp fund PDFs
  and two NDL Search records. 2025-r07-mokuji.htm still returns 404. The 071224 PDF text was searched; see the
  correction below.

Rows deleted from program_evidence.csv (5):
* JPN-ADCVD-EMD / irwin1996trade-f3. The row called the 1986 US-Japan Semiconductor Arrangement "outside Japan (United
  States)", but Japan was a party to it, so it is not a comparable foreign instrument. It also contradicted this batch's
  own decision, recorded in 'Deliberately not linked', to leave irwin1996trade unlinked (P3).
* JPN-RARE-METAL-STOCKPILE / gholz2021market-f1 and JPN-JOGMEC-MINERALS / gholz2021market-f1. The finding is
  abstract-only. Its mechanism field says the abstract does not list the adjustment channels, and its limitations say
  Japanese government measures were not read. Linking it to the JOGMEC stockpile or minerals programs therefore reads
  in a relationship that the source does not state. This is the same reason the batch gave for leaving
  boehm2019input and carvalho2021supply unlinked.
* JPN-NUCLEAR-COST-RECOVERY / lovering2016historical-f4 and / koomey2017reply-f1. The program is the Long-Term
  Decarbonisation Power Source Auction's contract-price adjustment for cost increases caused by regulation after the
  award. The findings are cross-country histories of reactor overnight costs. They describe Japan's reactor costs, not
  this rule or any Japanese program, so the link was inferred.

Rows reclassified:
* JPN-OFFSHORE-WIND-ACT / jansen2020offshore-f4: descriptive_audit -> administrative_record. The source is a Nature
  Energy academic paper with a project-finance design, not audit evidence. In jpn/vocab.yml descriptive_audit means
  Board of Audit / AEB / NDL-type evidence.
* JPN-OFFSHORE-WIND-ACT / fleck2023achieving-f1: descriptive_audit -> qualitative_institutional. The source is an
  Energy Policy paper with a qualitative design. The Australian Atlas uses descriptive_audit for these two studies on
  AUS-CIS, and the same correction may apply there.
* Kept as descriptive_audit: CRS (crs2026section), GAO (gao2024national) and NAO (nao2017hinkley), which are
  legislative-support or audit bodies.

Notes corrections: the candidate-list text and P1 said the Green Innovation Fund was not found in the 071224 report.
With whitespace and line breaks removed from the pdftotext output, グリーンイノベーション基金 occurs 10 times, so the
report does cover it. Row counts in 'What was done' were updated to 54 rows across 16 programs (27 kind (a), 27 kind (b)).

Residual: every link is still ai_extracted, and most findings are draft_extraction. The links to garciamacia2025industrial-f3
(a calibrated model of hypothetical support, linked to JPN-NEDO-RDD-GENERAL) and goldberg2024industrial-f2 / bown2024semiconductors-f4/f5
(cross-country, linked to JPN-SEMICONDUCTOR-FUNDS) are kept as pooled kind (a) rows, but they are not evidence on the specific
Japanese program. The jp_meti link to bown2020united-f5 (P3) and the jp_mof_ib link to eichenauer2024mild-f1 rest on
FEFTA roles recorded in the authority layer, not in the findings.
