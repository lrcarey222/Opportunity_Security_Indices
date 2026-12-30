# Chinese iron and lithium in Korean LFP cathode

Written 2026-12-28. Tags: [S] sourced, [D] derived, [J] judgement. All web pages were read through a summarising tool, so quoted figures should be checked on the page before publication. "Snippet" means I saw only the search summary.

## Answer

Share of Korean LFP cathode output lost because the Chinese input stops, for output in 2030-2035.

| Input | Cutoff | Low | Central | High | Tag |
|---|---|---|---|---|---|
| Iron precursor (iron phosphate, and Chinese phosphoric acid used with iron oxide) | 1 year | 0.30 | **0.60** | 0.90 | J |
| Iron precursor | 3 years | 0.15 | **0.40** | 0.70 | J |
| Lithium alone | 1 year | 0.03 | **0.15** | 0.50 | D/J |
| Lithium alone | 3 years | 0.02 | **0.08** | 0.25 | J |

- **Iron, not lithium, limits Korean LFP cathode.** The old single value on the lithium link (0.60 for 1 year, 0.35 for 3) is about the right size, but it belongs to iron.
- **Surviving output:** 0.40 in a 1-year cutoff (unchanged) and 0.60 in a 3-year cutoff (was 0.65). The model takes the scarcer input, so the two shares are not multiplied.
- **Spare US lithium should not restore this output.** I found no trusted iron phosphate for sale that the US could send.
- **No public source gives a percentage for any Korean maker.** The central values are judgement, built from dated company plans.

## What the evidence says

**Today (2026-27): almost all Chinese.**
- No Korean company makes iron phosphate commercially, and dependence on Chinese imports is "absolute" [S1, October 2026]. Korean makers "mostly" use Chinese iron phosphate [S2, November 2026].
- Chinese firms hold about 92% of the world iron phosphate market [S2]. That is a world figure, not a Korean one.
- Korean customs data cannot show it yet. Korea imported 2.1 kt under HS 2835.29 in 2025, 63% from China [S3, D]. I take this to be the code for iron phosphate [J]. Volume production started only in September 2026, and the UN database returned no Korean monthly data for 2026.

**L&F: 60 kt a year in 2027, 120 kt by the second half of 2028.**
- It is working with two Korean and three other non-Chinese precursor firms. It said in April 2026 that their product had reached over 90% of the Chinese level [S4]. No supplier, tonnage or start date is given.
- An iron oxide process that needs no iron phosphate is due in the first quarter of 2028 [S5], on one line at first [S6]. The Hyundai Steel deal for the oxide is a memorandum, not a contract.

**POSCO Future M: 55 kt by the end of 2028 (30 kt own, 25 kt joint venture).**
- It will first buy iron phosphate from outside partners. It plans to move its own process fully to iron oxide from POSCO steelworks by 2029 [S7].
- Its joint venture is 51% owned by China's CNGR, 29% by Fino and 20% by POSCO Future M. CNGR makes 200 kt a year of iron phosphate in China. Its planned line in Morocco had not been built in December 2025 [S8].
- It reportedly plans to import 100 kt of Chinese half-finished LFP in 2027 and finish it in Korea. No supplier is fixed, and the company would not confirm quantities [S9]. This material carries both Chinese iron and Chinese lithium.
- One later report gives much larger capacity plans (up to 210 kt) [S10]. The feed for that is not stated.

**Others.** EcoPro BM has a 200 t pilot line that needs no precursor and is discussing about 4 kt a year of sales [S11, snippet; S12]. LG Chem's Moroccan plant with Huayou is postponed indefinitely [S13].

**The first real non-Chinese supply.** Sudeep (India) announced a binding agreement in December 2026 to supply an unnamed South Korean battery-materials company in 2028-2030, worth $300-400m. Its first plant is 25 kt a year and still under construction [S14]. At $2,500-3,000 per t [J], the contract implies about 33-53 kt a year [D], more than that plant can make.

**Hidden dependence: phosphoric acid.** The iron oxide process still needs phosphate. China supplied 92% of Korea's phosphoric acid imports by weight in 2025 (53.1 of 58.0 kt) [S3]. OCI makes high-purity acid at Gunsan and plans to expand [S13]; its volume was not found.

## How the iron values were built

**1 year, central.** Korean output of 130 kt in 2030, as in the model.

| Maker | Output, kt [J] | Chinese share [J] | Reason |
|---|---|---|---|
| L&F | 85 | 0.55 | Counts about 38 kt non-Chinese after discounting for risk: 16 Indian, 15 iron oxide, 7 from other partners |
| POSCO Future M, own | 25 | 0.40 | Full conversion by 2029 given a 60% chance |
| CNGR joint venture | 20 | 0.85 | Chinese majority owner; Morocco not built |
| Weighted [D] | 130 | 0.57 | |

- Add 0.09 for Korean-made feed that uses Chinese acid and cannot switch within a year [J]. This gives about 0.65.
- Subtract 0.05 for stocks, as in china_content.md [J]. This gives **0.60**.
- **3 years, central.** Start from 0.65 and assume about 38% of the loss is replaced on average over the three years: **0.40** [J].
- **Low (0.30, 0.15).** Company plans arrive on time, and US-bound output gets non-Chinese feed first.
- **High (0.90, 0.70).** Plans slip, and the half-finished Chinese route becomes the main one.

The screen used 0.70 for iron. That was closer to today's position than to 2030-2035.

## How the lithium values were built

**Where 0.40 came from.** It is the first-draft figure for China's share of the lithium *hydroxide* used in Korea in 2025 (0.402, china_content.md). Two faults:
- The same file's check later raised it to about 0.50, because it had assumed too much Korean output.
- LFP cathode is mostly made with lithium *carbonate* [S13, S15], not hydroxide.

**Replacement.**
- China supplied 2.6% of Korea's lithium carbonate imports in 2025, 2.2% in 2024 and 7% in 2023. Chile supplied 97% in 2025 [S3; re-pulled 2026-12-28].
- POSCO Future M plans to use lithium from POSCO's Argentine operations [S7, S16].
- **1 year, 0.15:** 0.03 for carbonate, 0.10 for output finished from Chinese material that already contains lithium, and 0.02 for competition from makers who lose Chinese hydroxide. The last two are [J].
- **3 years, 0.08:** about half of that is replaced [J].
- **High, 0.50:** makers use hydroxide, or half-finished Chinese material is common.
- **Cross-check:** for all lithium chemicals together, the corrected 2025 Chinese share is about 0.37 [D].

Any lithium value below the iron value leaves the surviving output unchanged. It affects only how much US lithium would be drawn on.

## Does the 0.90 delivery rate cover existing allied supply?

**The record supports US-contracted output only. It does not support applying 0.90 to existing supply.**

| Where | Wording |
|---|---|
| Graphite work, first version (commit 3c649c0c, 11 December 2026) | "90% of **US-contracted** output is assumed delivered in a crisis", in the section on co-funded plants |
| Battery model, first version (f6496ebb, 11 December) | "allied **JV** output delivered in a crisis" |
| Battery model since 2fcdeaf5 (12 December) | "share of **US-contracted** allied output delivered in a crisis (political)" |
| BATTERY_CHAIN.md | Does not state the 0.90. Its survival rates for existing allied supply (0.55, 0.40) come from Chinese content alone |
| china_content.md | The exception: if China cuts off only the US, "partner supply survives at roughly" 0.9. This covers all partner supply, in that case only |

- **It began with co-funded plants.** The 12 December wording widened it to contracted output. Purchase contracts fit that wording, so applying it to them is a repair, not a new assumption.
- **The code agrees.** Existing allied supply is looked up without a country, so a `partner:KOR` row never reaches it.
- **A trap for the fix.** The pipeline rows `CAM_NMC_COMMITTED_PAR` and `CAM_LFP_COMMITTED_PAR` (and `CELLS_NMC_COMMITTED_PAR` in the net-zero sets) are also `sourcing` with country `KOR`. They are growth in ordinary allied supply, not US contracts. A `sourcing:KOR` row would cut them too. They need to be kept apart, for example by leaving their country blank and adding no plain `sourcing` row.
- **Countries.** Purchase contracts use KOR, JPN (graphite) and CHL (lithium). Chile and Japan need rows too.

## Trying to break the central values

| Value | Clearly too high if | Clearly too low if | View |
|---|---|---|---|
| Iron, 1 year, 0.60 | L&F signs supply for most of its 120 kt, or US-bound output is served first. Non-Chinese feed for about 52 kt would cover 80% of the 65 kt sent to the US [D] | Both iron oxide lines miss 2028-29, or half-finished Chinese material is still used in 2030 | The first is the stronger challenge. No contract shows who would be served first |
| Iron, 3 years, 0.40 | Iron oxide lines are running before the cutoff. Adding more needs little new mining | Purified acid stays short, or customer approval takes 1-2 years per product | Balanced |
| Lithium, 1 year, 0.15 | No half-finished material by 2030: then about 0.05 | Makers use hydroxide, or lithium phosphate made in China, for the iron oxide process [S13 names it as a possible feed] | Does not change results unless it passes 0.60 |
| Delivery, 0.90 | A Korean government keeps output for its own cell makers | Contracts are prepaid | No evidence for the number itself |

**US tax rules cut both ways.** The allowed Chinese-linked share falls to 15% from 2030 [S15], which pushes makers away from Chinese feed. I could not establish whether Korean cathode made with Chinese iron phosphate counts as Chinese under those rules. If it does not, the push is much weaker.

**The values should fall over time.** Around 2030 the 1-year iron share could be 0.60-0.65, and by 2035 perhaps 0.45-0.50 [J]. The model holds one value for all years, so 0.60 is cautious for 2035. Test 0.45.

## What stays judgement

- All four central shares, except the 2.6% carbonate figure inside the lithium value.
- The split of 130 kt between makers and the chance given to each plan.
- The allowance for Chinese phosphoric acid (0.09) and for stocks (0.05).
- The pace of replacement over three years.
- The 0.90 delivery rate.

## Weakest numbers

1. **L&F's 0.55.** It drives the result. The Indian contract may not be with L&F, and no tonnage is public for its five partners.
2. **The 3-year iron share (0.40).** No case shows how fast a cathode maker can switch.
3. **POSCO Future M's 100 kt of half-finished Chinese LFP.** One outlet reported it. If it lasts beyond 2027, both iron and lithium shares are too low.
4. **The phosphoric acid allowance.** Korean output of purified acid was not found.
5. **Lithium in half-finished material (0.10).** Pure judgement.

## Evidence that would settle it

L&F's iron phosphate contracts; the buyer named in the Sudeep agreement; Korean 10-digit customs data for 2026; a start date for CNGR's Moroccan line; POSCO Future M's 2027 purchasing plan.

## Sources (accessed 2026-12-28)

- S1 New Daily, 7 Oct 2026: https://biz.newdaily.co.kr/site/data/html/2026/10/07/2026100700144.html
- S2 Business Post, 25 Nov 2026: https://www.businesspost.co.kr/BP?command=article_view&num=452904
- S3 UN Comtrade public preview, Korea imports 2024-25, HS 2835.29, 2836.91, 2809.20: https://comtradeapi.un.org ; 2023 carbonate from `china_content_shares.csv`
- S4 ZDNet Korea, 30 Apr 2026: https://zdnet.co.kr/view/?no=20260430165257
- S5 Digital Daily, 2 Nov 2026: https://m.ddaily.co.kr/page/view/2026110209261304223 ; capacity, 5 Nov 2026: https://www.ddaily.co.kr/page/view/2026110517371268032
- S6 Korea Economic TV, 16 Oct 2026: https://www.wowtv.co.kr/NewsCenter/News/Read?articleId=A202610160081
- S7 Herald Business, 22 Sep 2026: https://biz.heraldcorp.com/article/10882148
- S8 The Elec, 16 Dec 2025: https://www.thelec.kr/news/articleView.html?idxno=45412
- S9 Newsway, 16 Nov 2026: https://newsway.co.kr/news/view?ud=2026111614442077311 ; https://newsway.co.kr/news/view?ud=2026111615130824557
- S10 Money Today, Oct 2026: https://www.mt.co.kr/article/2026102115110818530
- S11 CEO Score Daily, Mar 2026 (snippet): https://www.ceoscoredaily.com/page/view/2026030516354826295
- S12 Korea Times, 9 Nov 2026: https://www.koreatimes.co.kr/business/companies/20261109/battery-materials-firms-ramp-up-lfp-capacity-amid-rising-demand
- S13 Mediapen, 19 Dec 2026: https://www.mediapen.com/news/view/1145885
- S14 Multibagg, Sudeep announcement, Dec 2026: https://www.multibagg.ai/market-pulse/articles/sudeep-pharma-iron-phosphate-agreement-announcement
- S15 Digital Daily, 6 Oct 2026: https://m.ddaily.co.kr/page/view/2026100615533430880
- S16 POSCO Newsroom, Aug 2026: https://newsroom.posco.com/en/posco-future-m-breaks-into-lfp-market-with-large-scale-long-term-battery-maker-supply-agreement/
- Repo: `china_content.md`, `china_content_shares.csv`, `input_metal_salts.md`, `pcam_lfp.md`, `battery_chain.yml`, `scripts/61`, `R/portfolio/pm_model.R`, git history.

Not checked: company filings (DART), Korean customs 10-digit lines, and the text of IRS Notice 2026-15.
