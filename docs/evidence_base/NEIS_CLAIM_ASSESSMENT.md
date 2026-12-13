# NEIS claim assessment (brief section 24)

**Status: AI-provisional; not researcher-verified.** Review date 2026-12-09; re-assessed 2026-12-10 after extraction
waves 2-3 (177 studies, 735 findings; see 'Changes after waves 2-3' below) and on 2026-12-12 after waves 4-5
(235 studies, 965 findings; see 'Re-assessment after waves 4-5' below). Claim types, NEIS propositions and tested
formulations were added on 2026-12-12 (see 'Claim types and tested formulations (2026-12-12)' at the end); that section
supersedes the confidence and verdict columns of the Summary table. Evidence Base v0.1.0.

This document tests the 14 NEIS propositions (C01-C14) against the Evidence Base corpus. It is meant to be able to
say that a claim is unsupported or wrong, and it does so for several claims. The registry record for each claim is in
`data/evidence_base/curated/claims.yml`; the finding-level links with stances and notes are in
`data/evidence_base/curated/claim_evidence.yml`.

## How to read this

**What the corpus is.** A purposive seed corpus of 57 studies and 242 findings, not a systematic review. Of the
findings, 152 were checked against the source by an independent AI pass, 64 are unchecked draft extractions and 26 come
from abstracts only. Nothing has been verified by a researcher. Ten studies are recorded as abstract-only or paywalled and
not read, and a few others contribute individual abstract-only findings. A claim marked "weak" or "very_low" may be weak because the corpus is thin, not because the
literature is against it. The research requirements under each claim name what to add.

**Marks used after finding ids**

| Mark | Meaning |
|---|---|
| (C) | Causal, quasi-experimental (RD, DiD, IV, natural experiment) |
| (S) | Structural model estimated on data (causal only within the model) |
| (A) | Associational regression |
| (D) | Descriptive or audit evidence |
| (M) | Calibrated or modelled counterfactual, not estimated |
| (T) | Theory |
| (Q) | Qualitative mechanism or case interpretation |
| (R) | Review or synthesis of other studies |
| * | Draft extraction, not source-checked: weaker |
| ^ | Abstract-only or paper not read in full: weaker |

**Distinctions kept throughout.** Activity outcomes (investment, capacity, output, jobs) are not productivity,
competitiveness or welfare. Policy presence or intensity is not effectiveness; effectiveness is not additionality;
additionality is not net benefit. A private investment barrier is not the same thing as a public rationale.

**Counts are not weights.** The stance counts below are link counts. A single structural study can outweigh several
descriptive ones, and the counts include theory and abstract-only findings. Read the verdicts, not the tallies.

**Verdict scale.** supported / supported with qualifications / mixed / weak / unsupported / contradicted.
**Confidence scale** (vocab `claim_confidence`): high only where several credible causal studies point the same way in
contexts relevant to NEIS use. No claim reaches high.

## Summary

| Claim | Statement (abridged) | Confidence | Supports (causal or structural) | Contradicts (causal or structural) | Qualifies | Verdict |
|---|---|---|---|---|---|---|
| C01 | Strategic importance establishes a rationale for assessing intervention | low | 11 (6) | 0 (0) | 22 | supported with qualifications: specific failures, not "importance", give the rationale |
| C02 | Domestic manufacturing can generate innovation and learning spillovers | low | 12 (8) | 10 (3) | 31 | mixed; firm-level learning small and often cross-border; within-industry FDI spillovers null or negative |
| C03 | Industrial policy can create new comparative advantages | low | 9 (6) | 9 (2) | 34 | supported with qualifications, for follower economies only; no average effect across countries; advantage can erode |
| C04 | Narrowly targeted security interventions outperform broad self-sufficiency | very_low | 15 (5) | 0 (0) | 26 | weak: the comparison is untested; narrow measures spill beyond targets or induce substitution |
| C05 | Instruments should match underlying investment barriers | moderate | 42 (13) | 0 (0) | 32 | supported with qualifications; ex-ante matching untested; R&D-grant additionality uncertain |
| C06 | Effectiveness varies with technological and commercial maturity | low | 25 (5) | 0 (0) | 18 | supported with qualifications (descriptive, modelled and qualitative) |
| C07 | Complementary packages can outperform isolated interventions | low | 16 (1) | 3 (2) | 26 | unsupported as a comparison; interactions real, often negative; complements matter (skills causal, training descriptive) |
| C08 | Trade restrictions should be coordinated with capacity development | low | 19 (8) | 0 (0) | 23 | weak: restriction without capacity is costly; coordination untested |
| C09 | Deployment support can create industrial capabilities | low | 9 (2) | 10 (1) | 38 | mixed, leaning against for domestic capability: capability created mostly abroad; subsidy top-ups not tied to innovation |
| C10 | Place-based coordination can address investment barriers | low | 20 (18) | 11 (7) | 48 | mixed, weakened: local gains not universal and often displaced; cluster policies mostly null |
| C11 | Conditional support can improve effectiveness | low | 13 (7) | 7 (4) | 34 | mixed: depends on what the condition targets and whether it is enforced |
| C12 | Institutional capacity constrains feasible policy design | moderate (was low) | 85 (4) | 0 (0) | 27 | supported with qualifications; consistent audits plus one causal capacity-design interaction (outside industrial policy) |
| C13 | Allied specialization can reduce economic and fiscal costs | low | 9 (4) | 3 (0) | 17 | weak: evidence is against autarky, not for allied-only |
| C14 | International interoperability can improve collective strategic outcomes | low | 15 (5) | 1 (0) | 20 | weak: one causal strategic outcome (control leakage without allies) |

Totals: 252 links (of the original 220: 164 kept unchanged, 16 restanced, 25 re-noted with stance kept, 15 removed as
off-topic; 47 added, mostly contradicting and qualifying links). Context links (C03: 2, C04: 1) are not counted above.

Counts updated 2026-12-10: 585 links after waves 2-3 (339 extraction links audited: 309 kept, 24 restanced or
re-noted, 6 removed). Context links: C03 2, C04 1, C09 1. The causal-or-structural share fell for most claims because
the new studies are weighted toward audits and descriptive cases (implementation evidence, not effectiveness).

Counts updated 2026-12-12: 766 links after waves 4-5 (191 extraction links audited: 160 kept, 21 restanced or
re-noted, 10 removed). Bracketed counts are findings designated causal (quasi-experimental, structural or
experimental), including draft and abstract-only ones. Context links: C01 1, C03 2, C04 1, C05 2, C07 1, C09 1, C10 3,
C11 2, C13 1, C14 2.

## Contradictions to NEIS hypotheses

*2026-12-12: most rows below were re-judged as qualifications of the NEIS propositions as tested; the ten links that remain
genuine contradictions are listed in 'Claim types and tested formulations (2026-12-12)'. The table is kept as history.*

These are the places where the corpus cuts against a NEIS proposition as currently worded, or where studies in the
corpus disagree with each other. They should not be smoothed over in NEIS products.

| # | NEIS hypothesis | Contradicting evidence | Strength | What it means |
|---|---|---|---|---|
| 1 | C07: packages outperform isolated interventions | Barwick et al. 2025 (shipbuilding): combining entry, production and investment subsidies lowered the return because distortions are convex; entry subsidies alone were wasteful [barwick2025industrial-f4] (S) | Structural, source-checked; the only empirical evaluation of a real package in the corpus | Stacking subsidies on overlapping margins makes packages worse. The claim survives only for packages that address distinct constraints, which is untested. |
| 2 | C02: manufacturing generates learning spillovers | Barwick et al. 2025 (shipbuilding): no within-firm or industry learning-by-doing, limited spillovers [barwick2025industrial-f6] (S); Criscuolo et al. 2019: subsidised expansion raised output but not TFP [criscuolo2019causal-f4] (C); Barwick et al. 2025 (batteries): rival learning about 4 percent of own learning [barwick2025drive-f2] (S*) | Two structural, one causal | Learning is often internal to firms, absent in mature segments, and does not follow automatically from more production. |
| 3 | C10: place-based coordination addresses investment barriers | Kline and Moretti 2014: TVA agglomeration gains offset by losses elsewhere; national big-push effect about zero [kline2014local-f4] (S). Slattery and Zidar 2020: no spillovers beyond the target industry [slattery2020evaluating-f2] (C), about $108,000 per promised job [slattery2020evaluating-f4] (D) | Causal and structural | Local gains are real; national net gains are not shown except through infrastructure [kline2014local-f5]. |
| 3a | (counter to 3) | Criscuolo et al. 2019 find no large displacement from neighbouring areas [criscuolo2019causal-f1] (C); Wang 2013 finds diversion smaller than creation [wang2013economic-f6] (C*) | Causal | Displacement evidence itself conflicts. Unresolved. |
| 4 | C09: domestic deployment support builds domestic capability | Gerarden 2023: German subsidies induced innovation and adoption mostly outside Germany [gerarden2023demanding-f3] (S*); Barwick et al. 2025 (batteries): 28 percent of US subsidy gains went to Japanese and Korean suppliers [barwick2025drive-f4] (S) | Structural (one draft-extracted) | In these two models much of the innovation and supplier gain accrued abroad. The claim is supported at global level, not shown for the subsidising country. |
| 5 | C11: conditional support improves effectiveness | Probst et al. 2020: local content conditions raised solar bids 5-6 percent per kWh [probst2020shortterm-f1] (C); Criscuolo et al. 2019: need-based approval did not prevent deadweight in large firms [criscuolo2019causal-f2] (C*) | Causal (Criscuolo finding draft-extracted) | The sourcing condition raised costs; the need condition did not prevent deadweight in large firms (draft finding). Only payment tied to output has causal support, from one comparison of two subsidy forms [aldy2023investment-f1]. |
| 6 | C03: industrial policy creates comparative advantage | Barwick et al. 2025 (shipbuilding): share up 40 percent but profit return 18 percent of subsidies and 70 percent business stealing [barwick2025industrial-f1, barwick2025industrial-f2, barwick2025industrial-f3] (S); Juhász et al. 2024 citing Blonigen 2016: steel policies hurt downstream exports [juhasz2024new-f6] (R*) | Structural; review | Market share bought by subsidy is not comparative advantage. |
| 7 | C13: allied specialization reduces costs | Chen and Mattoo 2008: club harmonisation and restrictive recognition divert trade from outsiders [chen2008regionalism-f2, chen2008regionalism-f3] (A); Bagwell and Staiger 1999: FTAs conflict with efficient multilateral cooperation [bagwell1999economic-f4] (T*) | Associational; theory (draft) | Closed club arrangements are associated with trade diversion from outsiders and conflict with efficient multilateral rules in theory. Whether allied-only sourcing costs more than open sourcing in NEIS sectors is not measured in the corpus. |
| 8 | C04: narrow beats broad | Bonadio et al. 2021: single-sector renationalisation is also ineffective [bonadio2021global-f3] (M); Wang and Houde 2026: narrow solar duties gave negligible producer gains [wang2026incidence-f2] (S) | Modelled; structural | Narrow measures are not shown to work; only broad measures are shown to be costly. |
| 9 | C08 / IPS sequencing | Juhász 2018: protection alone, with no capacity programme, built persistent capacity where prerequisites existed [juhasz2018temporary-f1] (C) | Causal, historical | Capacity grew without a coordinated capacity programme where prerequisites already existed. The corpus does not test prerequisites against coordination, so the IPS rule is unconfirmed rather than refuted. |
| 10 | C09: domestic deployment support builds domestic capability | Ergen 2026: the German EEG, the largest PV market, did not keep domestic manufacturing alive once Chinese overcapacity arrived [ergen2026industrial-f2] (D); Frondel et al. 2010: German PV demand leaked heavily to imports [frondel2010economic-f4] (R*) | Descriptive history; synthesis | Domestic factories drawn in by demand alone did not survive import competition. Contrast with wind, where makers came from large stable home markets [lewis2007fostering-f1] (D). |
| 11 | C02: manufacturing generates learning spillovers | Goldberg et al. 2024: chip-fab learning about 3.4 percent per doubling, about 8 percent with cross-border spillovers [goldberg2024industrial-f1, goldberg2024industrial-f2] (S); Kim-Lee-Shin 2021: no industry-region TFP gain from Korean HCI [kim2021plantlevel-f3] (C); nuclear experience went with higher costs [escobarrangel2015revisiting-f2, berthelemy2015nuclear-f3] (A) | Structural; causal; associational | Learning is small, often accrues abroad, and plant gains need not raise industry productivity. |
| 12 | C03: industrial policy creates comparative advantage | Rotunno and Ruta 2024: across countries, subsidies do not shift comparative advantage on average [rotunno2024trade-f4] (A*); EU chips capacity up 63 percent while global share fell [eca2025eu-f2] (D); tinplate protection failed a cost-benefit test [irwin2000did-f2] (C^) | Associational (draft); audit; abstract-only | The follower-economy successes are not the average outcome. |
| 13 | C11: conditional support improves effectiveness | Allcott et al. 2024: an unconditioned lease channel undid EV content conditions (MVPF 0.45) [allcott2024effects-f1, allcott2024effects-f5] (C/S); CHIPS milestones renegotiated away for the largest awardee [gao2026semiconductors-f2] (D*); IPCEI conditions caused multi-year delays [schmitz2025costs-f1] (Q*) | Causal and structural; audit; qualitative | Conditions written into law or contracts do not bind without coverage of parallel channels, enforcement capacity and political durability. |
| 14 | C10: place-based coordination | IRA Energy Community adder redirected solar investment with no detectable employment effect [keuzenkamp2026effectiveness-f1, keuzenkamp2026effectiveness-f3] (C); French LPS cluster grants did not raise TFP [martin2011public-f2] (C); about two-thirds of the designated-county response came from pre-planned projects [balkir2026green-f3] (C*) | Causal | Redirection of activity, not creation of jobs or productivity, in the evidence so far. |
| 15 | C10: place-based coordination | Neumark and Kolko 2010: California enterprise zones had no detectable employment effect [neumark2010enterprise-f1] (C*); Givord et al. 2013: French ZFU establishment gains roughly matched by losses within 300 m [givord2013placebased-f4] (C*); Energy Community RD shows no queue-entry shift [ashenfarb2024placebased-f1] (C*); green ARRA gross local job gains vanish net of pre-trends [popp2021employment-f1] (C*) | Causal (all draft) | Local activity gains are not universal and are often relocated from next door. The earlier statement that every causal evaluation finds local gains is withdrawn. |
| 16 | C02: manufacturing generates spillovers | Aitken and Harrison 1999: more foreign ownership in an industry goes with lower domestic-plant productivity [aitken1999domestic-f1] (A*); Görg and Greenaway 2004: within-industry spillovers mostly null or negative in firm-level panels [gorg2004much-f1] (R*) | Associational; review (draft) | Inward manufacturing investment is not a spillover proxy; the positive channel is supplier linkages to firms with absorptive capacity [gorg2004much-f3]. |
| 17 | C09: deployment support builds capability | Böhringer et al. 2017: German FIT top-ups above market value and technology-specific tariffs show no or negative association with patenting [bohringer2017impact-f2, bohringer2017impact-f3] (A*); the Gavi AMC did not accelerate new-product development [dalberg2021gavi-f1] (Q*) | Associational; qualitative evaluation (draft) | In this evidence market size, not subsidy generosity, goes with innovation. |

**Conflicts between studies in the corpus (unresolved)**

- Korea's HCI drive: Lane 2025 finds labour productivity up 14-17 percent and RCA gains [lane2025manufacturing-f2,
  lane2025manufacturing-f3] (C); the older literature summarised by Pack and Saggi 2006 finds no faster TFP growth in
  promoted sectors [pack2006case-f1] (R). Juhász et al. 2024 argue correlational designs cannot settle this
  [juhasz2024new-f3] (R).
- Upstream effects of HCI: Lane 2025 finds none [lane2025manufacturing-f6] (C); Choi and Levchenko 2025 report upstream
  firms benefited [choi2025longterm-f2] (C^, abstract only).
- R&D grant additionality: Wallsten 2000 reports SBIR crowding out firm R&D about one for one [wallsten2000effects-f1]
  (S^); Howell 2017 finds no crowding out and crowding in of VC at DOE [howell2017financing-f1] (C). Outcomes and
  estimands differ.
- Nuclear learning: Grubler 2010 finds negative learning in France [grubler2010costs-f2] (D); Lovering et al. 2016
  report milder escalation and some declines elsewhere [lovering2016historical-f1] (D^).
- Investment versus output subsidies: Aldy et al. 2023 find output subsidies deliver more output [aldy2023investment-f1]
  (C), while Barwick et al. 2025 (shipbuilding) find production and investment subsidies each raise revenue above cost
  but entry subsidies do not [barwick2025industrial-f4] (S). These are compatible but warn against ranking instruments
  in general.
- Added 2026-12-10. IRA place-based politics: the Energy Community bonus did not shift votes or climate attitudes
  [keuzenkamp2026effectiveness-f4] (C*), while support for renewable standards rose about 5 points in designated
  counties [balkir2026green-f5] (C*). Different outcomes, both draft.
- Added 2026-12-10. Nuclear cost data: Koomey et al. argue the Cour des Comptes figures behind Escobar Rangel and
  Leveque understate French costs by more than 30 percent [koomey2017reply-f2]; scale effects differ between the
  French-only and France-plus-US models [berthelemy2015nuclear-f4]. Treat nuclear learning as unresolved.
- Added 2026-12-10. Bavarian cluster programme: positive innovation effect in triple differences
  [falck2010industrial-f1] (C*) but null against the same industries elsewhere [falck2010industrial-f2] (C*).
- Added 2026-12-10. Deployment-to-industry link: wind makers emerged from large stable home markets
  [lewis2007fostering-f1] (D) but the largest PV market lost its makers [ergen2026industrial-f2] (D). Possible
  moderators (commoditisation, foreign supply-side subsidies, no content link in the EEG) are untested.
- Added 2026-12-12. R&D grant additionality, again: Israeli grants show no net short-run addition
  [lach2002subsidies-f2] (C*) and about 30 percent of Spanish recipients may be fully crowded out
  [busom2000empirical-f2] (S*), against Howell 2017 [howell2017financing-f1] (C); a review finds a third of studies
  report crowding out, more among selection-corrected ones [david2000public-f1, david2000public-f3] (R*).
- Added 2026-12-12. Place-based effects: Chinese zones raised local capital, jobs and output substantially
  [lu2019place-f1] (C*) while California zones show no employment effect [neumark2010enterprise-f1] (C*). Scale and
  bundling (land, finance, delegated powers) may explain the difference; untested.

---

## C01. Strategic importance establishes a rationale for assessing intervention

Pillar: sectors. Product: Yards & Fences; AIB decision framework. **Confidence: low. Verdict: supported with
qualifications.**

**Supporting literature**
- Bloom et al. 2013: social return to R&D roughly two to three times the private return [bloom2013identifying-f2] (S).
  A spillover rationale, not a strategic-importance one.
- Boehm et al. 2019: after Tohoku, US affiliates of Japanese firms cut output roughly in proportion to lost Japanese
  inputs [boehm2019input-f1] (C); short-run substitution elasticities near zero [boehm2019input-f2] (S*).
- Acemoglu et al. 2012: directed-innovation externalities justify temporary intervention [acemoglu2012environment-f1]
  (T). Grossman et al. 2023: firms under-invest in diversification under CES demand [grossman2023supply-f1] (T*).

**Contradictory literature.** None directly against the weak form of the claim.

**Qualifications**
- The aggregate US manufacturing dip after Tohoku was about one point and short-lived [boehm2019input-f3] (D*).
- Japan avoided most of the cost of the 2010 rare earth embargo; concentration overstated realised vulnerability
  [gholz2021market-f1, gholz2021market-f2] (Q^).
- Full renationalisation gives no average resilience gain against synchronised shocks [bonadio2021global-f1] (M).
- Private resilience investment can be excessive [grossman2023supply-f2] (T).
- Size, influence and distortion are the wrong targeting screen; upstream network position is the right one
  [liu2019industrial-f1] (T).
- Which sectors to target is very sensitive to parameters [bartelme2025textbook-f4] (S*); capture turns gains to
  losses at modest weights [garciamacia2025industrial-f2] (M); information demands are large
  [pack2006case-f3, juhasz2024new-f2] (R); protection tracked electoral geography [fajgelbaum2020return-f6] (D*).

**Boundary conditions.** Disruption rationale: short-run shocks to specific inputs with few substitutes. Spillover
rationale: R&D among large firms. Not shown for whole sectors or sustained embargoes.

**Implications for NEIS methodology.** Yards & Fences and the AIB decision framework should record which specific
failure a "strategic" label rests on (spillover, concentrated input exposure with low substitutability, coordination
failure, security externality) and test market structure before treating concentration as vulnerability. Keep
"rationale to assess" separate from "recommend intervention".

**Recommended language.** "A specific failure (unpriced spillovers, concentrated exposure to inputs with few
substitutes, or a coordination failure) gives a reason to assess intervention. Strategic importance alone does not; the
assessment must then test additionality, cost and delivery risk."

**Research requirements.** Extract Carvalho et al. 2021, Barrot and Sauvagnat 2016, Caselli et al. 2020 and Mancheri et
al. 2019 (outside corpus, not extracted; citation leads). Read Gholz and Hughes 2021 in full. No study quantifies
security externalities; this is the main gap.

## C02. Domestic manufacturing can generate innovation and learning spillovers

Pillar: sectors. Product: Opportunity Index; AIB Explorer. **Confidence: low. Verdict: mixed.**

**Supporting literature**
- Greenstone et al. 2010: incumbent plants in counties winning a large plant gained about 12 percent TFP after five
  years [greenstone2010identifying-f1] (C).
- Lane 2025: downstream users of Korean HCI inputs gained output and lower prices [lane2025manufacturing-f5] (C); cumulative
  experience associated with falling costs [lane2025manufacturing-f4] (A).
- Kline and Moretti 2014: TVA manufacturing kept growing after transfers ended [kline2014local-f1] (C).
- Bartelme et al. 2025: positive scale elasticities in every two-digit sector, average about 0.21
  [bartelme2025textbook-f1] (S).
- Barwick et al. 2025 (batteries): firm learning about 7.5 percent per doubling; suppliers capture about 22 percent of
  the surplus [barwick2025drive-f1] (S*).
- Liu 2019: network gains from HCI targeting [liu2019industrial-f2] (S), a pecuniary not a knowledge spillover.
- Weaker: Javorcik 2004 [javorcik2004does-f1] (A); Aghion et al. 2016 [aghion2016carbon-f4] (A); Choi and Levchenko 2025
  [choi2025longterm-f2] (C^), [choi2025longterm-f3] (M^).

**Contradictory literature**
- Barwick et al. 2025 (shipbuilding): no learning-by-doing, limited spillovers [barwick2025industrial-f6] (S).
- Criscuolo et al. 2019: subsidised expansion, no TFP gain [criscuolo2019causal-f4] (C).
- Grubler 2010: real cost per kW rose 3.4-3.5 times across the French programme [grubler2010costs-f2] (D).
- Pack and Saggi 2006: few linkages from favoured sectors [pack2006case-f2] (R).

**Qualifications**
- Per-case spillovers are negative in about 40 percent of openings [greenstone2010identifying-f4] (C); they flow
  through shared workers and technology, not buyer-supplier links [greenstone2010identifying-f2] (C).
- No upstream effect of HCI [lane2025manufacturing-f6] (C), against Choi and Levchenko's abstract [choi2025longterm-f2].
- Rival learning small [barwick2025drive-f2] (S*); routine learning about 7 percent of PV cost decline
  [kavlak2018evaluating-f2] (M).
- Spillovers cross borders [gerarden2023demanding-f3] (S*), [coe1995international-f2] (A^); productivity gains came
  through imported inputs [amiti2007trade-f1] (C).
- Local agglomeration gains offset nationally [kline2014local-f4] (S); spillover evidence depends on sample selection
  [slattery2020evaluating-f5] (R); R&D spillovers are by technology proximity [bloom2013identifying-f1] (C).
- Pursuit of national content may reset learning [grubler2010costs-f3] (Q*); innovation clusters formed where
  capability already existed [juhasz2024new-f5] (R*).

**Boundary conditions.** Stronger with shared workers and technology, downstream of targeted intermediates, and on
steep learning curves. Weak or absent in mature segments and in lumpy, design-unstable technologies.

**Implications for NEIS methodology.** The Opportunity Index and AIB Explorer should not treat domestic manufacturing
presence as a proxy for spillovers. Learning parameters should use firm-level estimates where available, not aggregate
learning curves (20-33 percent [helveston2022quantifying-f4], A*), which bundle scale, R&D and input prices, and should
say where learning accrues. Distinguish downstream price benefits from knowledge spillovers.

**Recommended language.** "Some manufacturing investments generate local productivity spillovers and lower prices for
downstream users, but the effect is uneven, negative for many individual projects, often captured abroad, and absent in
mature segments. Spillovers need to be shown for the specific technology and stage."

**Research requirements.** Extract Kim, Lee and Shin 2021 and Hanlon 2019 (outside corpus, not extracted). Seek
firm-level learning and spillover estimates for cleantech in OECD producers. Read Choi and Levchenko in full.

## C03. Industrial policy can create new comparative advantages

Pillar: sectors. Product: Yards & Fences (Catch Up, Accelerate). **Confidence: low** (moderate for the existence claim
in follower economies; low for the advanced-economy, cleantech contexts NEIS applies it to). **Verdict: supported with
qualifications.**

**Supporting literature**
- Lane 2025: Korean HCI raised targeted-sector RCA and export share, with export gains completed after the drive ended
  [lane2025manufacturing-f2] (C); labour productivity up 14-17 percent, relative prices down about 10 percent
  [lane2025manufacturing-f3] (C).
- Juhász 2018: protection during the Napoleonic blockade left persistent mechanised spinning
  [juhasz2018temporary-f2] (C); French cotton exports rose after 1815 [juhasz2018temporary-f5] (D*).
- Choi and Levchenko 2025: subsidised firms outgrew others for about 30 years [choi2025longterm-f1] (C^).
- Kline and Moretti 2014: durable regional specialisation [kline2014local-f1] (C); Rotunno and Ruta 2024: G20 emerging
  markets' subsidised exports rose [rotunno2024trade-f2] (C^); Hausmann and Rodrik 2003 rationale
  [hausmann2003economic-f1] (T).

**Contradictory literature**
- Barwick et al. 2025 (shipbuilding): profit gains about 18 percent of subsidies, excess capacity
  [barwick2025industrial-f3] (S).
- Pack and Saggi 2006: no faster TFP in promoted Japanese and Korean sectors [pack2006case-f1] (R), conflicting with
  Lane.
- Juhász et al. 2024 citing Blonigen 2016 (outside corpus): steel policies hurt downstream exports
  [juhasz2024new-f6] (R*).
- Probst et al. 2020: India's LCR did not close the cost gap or create exports [probst2020shortterm-f5] (D).

**Qualifications**
- French gains faded to zero after 1896 [juhasz2018temporary-f4] (C); TVA agricultural gains reversed
  [kline2014local-f2] (C).
- Shipbuilding share rose over 40 percent [barwick2025industrial-f1] (S), but 70 percent was business stealing
  [barwick2025industrial-f2] (S); a localisation rule raised Chinese supplier profits at global cost
  [barwick2025drive-f5] (S).
- Gains modest even under best-case assumptions, about 0.6 percent of GDP for the US [bartelme2025textbook-f2] (S).
- Correlational studies cannot separate developmental from rent-seeking states [juhasz2024new-f3] (R); infant-industry
  episodes are mixed (protected North American shipbuilders never became competitive) [juhasz2024new-f1] (R).
- Path dependence in innovation requires large, sustained price signals [aghion2016carbon-f4] (A),
  [aghion2016carbon-f5] (M*); part of the subsidy-export association is selection [rotunno2024trade-f1] (A^);
  capability built at escalating cost [grubler2010costs-f1] (D); static solar model cannot test advantage creation
  [wang2026incidence-f2] (S).

**Boundary conditions.** Follower economies adopting known technologies, with prerequisites present, growing world
demand, and time-limited support. Not shown for frontier technologies or advanced economies.

**Implications for NEIS methodology.** "Catch Up" and "Accelerate" should require evidence of prerequisites and track
productivity and unit cost, not only share or RCA. A rising share with falling returns should be read as a warning.

**Recommended language.** "In follower economies with the prerequisites in place, time-limited industrial policy has
shifted comparative advantage in targeted sectors, though the gains may partly reflect latent advantage planners
anticipated. Whether this transfers to advanced economies and cleantech is untested, and share bought with subsidy is
not comparative advantage."

**Research requirements.** Extract Irwin 2000, Kalouptsidi 2018, Beason and Weinstein 1996, Lee 1996 and Lashkaripour
and Lugovskyy 2023 (outside corpus, not extracted). Read Choi and Levchenko and Rotunno and Ruta in full.

## C04. Narrowly targeted security interventions outperform broad self-sufficiency

Pillar: sectors. Product: Yards & Fences (small yards, high fences). **Confidence: very_low. Verdict: weak; the
comparative claim is untested.**

**Supporting literature (all on the cost of broad measures only)**
- Fajgelbaum et al. 2020: 2018 tariffs cost US buyers about 0.27 percent of GDP [fajgelbaum2020return-f4] (S).
- Flaaen and Pierce 2026: input tariffs and retaliation cut employment, net about -1.4 percent relative
  [flaaen2026disentangling-f2, flaaen2026disentangling-f3] (C).
- Helveston et al. 2022: national PV supply chains would have raised 2020 module prices 54-107 percent and 2030 prices
  20-25 percent [helveston2022quantifying-f1, helveston2022quantifying-f2] (M).
- Bonadio et al. 2021: renationalisation gives no resilience gain and lowers consumption [bonadio2021global-f1] (M),
  [bonadio2021global-f5] (M*).
- Theory: diversification subsidies dominate reshoring under CES [grossman2023supply-f1] (T*); uniform promotion has no
  first-order gain [liu2019industrial-f1] (T).

**Contradictory literature.** None directly; but see the qualifications, which show narrow measures failing too.

**Qualifications**
- Single-sector renationalisation also changes shock response negligibly [bonadio2021global-f3] (M).
- Product-specific solar duties gave negligible producer gains [wang2026incidence-f2] (S); a sector whitelist lowered
  global welfare [barwick2025drive-f5] (S).
- The stockpile, a narrow tool, released nothing two years after authority was delegated [gao2024national-f3] (D*).
- Markets adjusted to the rare earth embargo [gholz2021market-f1] (Q^); a diversified vaccine portfolio ended
  concentrated [eca2022eu-f2] (D); innovation support can be over-concentrated [garciamacia2025industrial-f5] (M);
  self-sufficiency goals drove nuclear cost escalation [grubler2010costs-f3] (Q*).
- Context: exposure is concentrated in specific inputs with low substitutability [boehm2019input-f2] (S*).

**Boundary conditions.** Cost evidence is short-run (2018-2019) or modelled. Nothing tests export controls, investment
screening or narrow fences.

**Implications for NEIS methodology.** Present "small yards, high fences" as a design hypothesis. Fence recommendations
should carry a cost estimate and an execution-capacity check, and the trade-fence work should evaluate its own narrow
measures ex post.

**Recommended language.** "Broad self-sufficiency has been costly in the cases studied, mostly in the short run or in
models. Whether narrow security measures do better has not been tested; narrow measures can also fail."

**Research requirements.** Evaluations of export controls, outbound investment screening and targeted stockpiles (none in
corpus). Extract Mancheri et al. 2019 and Amiti, Redding and Weinstein 2019 (outside corpus, not extracted).

## C05. Industrial policy instruments should match underlying investment barriers

Pillar: tools. Product: NEIS policy framework; IPS binding-constraint fit. **Confidence: moderate** (for the
heterogeneity version below). **Verdict: supported with qualifications.**

**Supporting literature**
- Howell 2017: DOE Phase 1 grants raised VC by 9-10 points, mostly for young firms and immature technologies
  [howell2017financing-f1] (C); larger Phase 2 grants had no effect [howell2017financing-f5] (C).
- Zwick and Mahon 2017: bonus depreciation response twice as large for small firms [zwick2017tax-f2] (C), none for
  firms without taxable income [zwick2017tax-f3] (C*).
- Criscuolo et al. 2019: employment effects confined to small firms [criscuolo2019causal-f2] (C*).
- Barwick et al. 2025 (shipbuilding): entry subsidies wasteful, production and investment subsidies raised industry
  revenue by more than their cost (revenue, not welfare) [barwick2025industrial-f4] (S).
- Kline and Moretti 2014: national return came from infrastructure [kline2014local-f5] (S); Li et al. 2017: charging
  subsidy twice as effective as purchase credit [li2017market-f3] (S^).
- Weaker: Lazzarini et al. 2015 [lazzarini2015state-f2] (A); Aghion et al. 2016 [aghion2016carbon-f3] (A); theory
  [hausmann2003economic-f2, grossman2023supply-f1] (T).

**Contradictory literature.** None against the principle. Wallsten 2000 reports dollar-for-dollar crowding out of firm
R&D [wallsten2000effects-f1] (S^), which conflicts with Howell on additionality (different outcome and estimand).

**Qualifications**
- Evidence is ex-post heterogeneity, not a test of ex-ante diagnosis.
- Instrument choice for the same barrier changes outcomes: wind grants cut output about 10 percent versus the credit
  [aldy2023investment-f1] (C); additionality depends on assumptions [aldy2023investment-f4] (M*).
- Size-based R&D preferences mismatch the spillover rationale [bloom2013identifying-f3] (S*); elastic subsidies still
  buy few EVs on a small base [muehlegger2022subsidizing-f3] (M*); two distortions need two instruments
  [grossman2023supply-f3] (T); capacity also limits instrument choice [juhasz2024political-f1] (R^).

**Boundary conditions.** Finance and tax constraints on firms in the US and UK; capacity subsidies in one Chinese
industry. Not tested for demand, coordination, permitting or skills constraints.

**Implications for NEIS methodology.** The IPS fit matrix (`fit_instrument_constraint.csv`, handbook judgements with
review_status draft) should cite these studies for finance and tax cells and mark the rest as judgement. Add a
recipient-constraint test (size, cash, tax position) for grants and tax instruments.

**Recommended language.** "Instruments work best where the constraint they relax actually binds for the recipient, and
do little where it does not. Matching instruments to diagnosed barriers is a sound design principle; its ex-ante
application has not been evaluated."

**Research requirements.** Extract Lach 2002, David, Hall and Toole 2000, Yagan 2015 and Ottaviano and Sousa 2014
(outside corpus, not extracted). Read Wallsten 2000 in full.

## C06. Policy effectiveness varies with technological and commercial maturity

Pillar: tools. Product: IPS maturity fit; GABRIEL playbook. **Confidence: low. Verdict: supported with
qualifications.**

**Supporting literature**
- Barwick et al. 2025 (batteries): the whitelist applied in 2021-2024 would have caused a net Chinese loss
  [barwick2025drive-f6] (S).
- Howell 2017: grant effects concentrated in immature technologies [howell2017financing-f1] (C); no effect of later
  Phase 2 awards [howell2017financing-f5] (C), which varies firm stage rather than technology maturity.
- Barwick et al. 2025 (shipbuilding): no learning in mature segments [barwick2025industrial-f6] (S).
- Li et al. 2017: launch-phase charging leverage [li2017market-f3] (S^); Kavlak et al. 2018: cost drivers shift from R&D
  to scale [kavlak2018evaluating-f3] (M*); Acemoglu et al. 2012: temporary support suffices once clean technology is
  advanced [acemoglu2012environment-f1] (T).

**Contradictory literature.** None.

**Qualifications.** Substitutability, not maturity, decides whether temporary support works in theory
[acemoglu2012environment-f2] (T). A late entrant kept pace on cost but did not catch up [probst2020shortterm-f5] (D).
LPO defaults clustered in merchant-risk manufacturing [gao2015doe-f3] (D*). Firms distrusted mission-agency support for
near-term products [fuchs2010rethinking-f4] (Q).

**Boundary conditions.** Batteries, ships, early-stage energy firms, PV. Works through learning-curve slope and
information problems.

**Implications for NEIS methodology.** Label IPS `fit_instrument_maturity` and the GABRIEL stage table as untested design
guidance. Check learning-curve slope at the current stage before using learning arguments.

**Recommended language.** "The returns to some instruments change as a technology matures: learning-based and
early-stage finance rationales weaken. Stage-specific instrument prescriptions remain judgement."

**Research requirements.** Extract Nemet 2006 and 2009, Peters et al. 2012 and Hoppmann et al. 2013 (outside corpus,
not extracted). A cross-technology comparison of the same instrument is the missing design.

## C07. Complementary policy packages can outperform isolated interventions

Pillar: tools. Product: NEIS policy framework; sectoral compacts. **Confidence: very_low. Verdict: unsupported
empirically; contradicted for subsidies stacked on overlapping margins.**

**Supporting literature.** Acemoglu et al. 2012: carbon tax plus research subsidy beats the tax alone by about 1-3
percent of consumption in calibration [acemoglu2012environment-f3] (M). This is the only support, and it is modelled.

**Contradictory literature.** Barwick et al. 2025 (shipbuilding): combining instruments lowered the return because
distortions are convex [barwick2025industrial-f4] (S). This is the only empirical evaluation of a real package in the
corpus.

**Qualifications**
- The complements found are markets or endowments, not policies: subsidies with steep learning
  [barwick2025drive-f3] (S); SBIR with VC ecosystems [lerner1999government-f2] (A^); protection with prerequisites
  [juhasz2018temporary-f1] (C); loans with offtake contracts [gao2015doe-f3] (D*); purchase and charging support
  interact through network effects [li2017market-f1] (S^).
- R&D subsidies showed no clean-patent effect alongside prices [aghion2016carbon-f3] (A).
- Bundled programmes cannot separate components [busso2013assessing-f1, wang2013economic-f1] (C).
- EU procurement ran ahead of capacity analysis [eca2022eu-f5] (Q*).

**Boundary conditions.** The contradiction applies to subsidies on overlapping margins (entry, capacity, output) in one
industry. Packages addressing distinct constraints are untested.

**Implications for NEIS methodology.** The NEIS policy framework and sectoral compacts should drop the assertion that
packages outperform. Build packages from instruments addressing distinct constraints and check for overlapping subsidies
on the same margin. Record Barwick et al. as a negative interaction in `policy_interactions`.

**Recommended language.** "Stacking subsidies on the same margin can make a package worse than its best single
instrument. Packages that pair instruments addressing different binding constraints may do better, as theory suggests,
but this has not been shown empirically."

**Research requirements.** Evaluations of combined push-pull programmes and structural models with several instruments
(none in corpus). Peters et al. 2012 and Hoppmann et al. 2013 are leads (outside corpus, not extracted).

## C08. Trade restrictions should be coordinated with capacity development

Pillar: tools. Product: trade fence work; IPS sequencing rules. **Confidence: low. Verdict: weak.**

**Supporting literature**
- Flaaen and Pierce 2026: 2018 tariffs did not raise output [flaaen2026disentangling-f4] (C) and input tariffs cut
  employment [flaaen2026disentangling-f2] (C).
- Wang and Houde 2026: duties cut residential solar demand 17-18 percent [wang2026incidence-f1] (S) with negligible
  producer gains in a model that assumes no capacity response [wang2026incidence-f2] (S).
- Bartelme et al. 2025: industrial policy without trade policy can lose welfare [bartelme2025textbook-f5] (S).
- Weaker: [aghion2015industrial-f3] (A), [pack2006case-f1] (R).

**Contradictory literature.** None directly. Juhász 2018 is a counter-example to the necessity of coordination (below).

**Qualifications**
- Protection alone built capacity where prerequisites existed [juhasz2018temporary-f1] (C).
- India's LCR, tied to auctions, still raised bids 5-6 percent [probst2020shortterm-f1] (C); imports outgrew domestic
  output [probst2020shortterm-f6] (D*); output rise not attributable [probst2020shortterm-f4] (D*).
- Protection rewards copycats [hausmann2003economic-f2] (T); the whitelist worked domestically only with subsidies and
  steep learning [barwick2025drive-f5] (S); cost penalties may be scale-, not location-specific
  [helveston2022quantifying-f1] (M), [helveston2022quantifying-f3] (M*); subsidies spill into trade
  [rotunno2024trade-f3] (A^).

**Boundary conditions.** Cost evidence is short-run (to 2019), US-focused, or from a short Indian window.

**Implications for NEIS methodology.** Label IPS sequencing rules `demand_before_protection` and
`learning_before_protection` as handbook rules without direct test. Trade-fence work should estimate downstream
input-cost exposure before recommending restrictions.

**Recommended language.** "Trade restrictions imposed without domestic capacity or demand have raised costs without
raising output in the cases studied. Coordinating them with capacity development is plausible but untested;
prerequisites appear to matter more than the restriction."

**Research requirements.** Extract Flaaen, Hortaçsu and Tintelnot 2020, Handley, Kamal and Monarch 2020 and Head, Mayer
and Melitz 2024 (outside corpus, not extracted). Long-run evaluation of 2018 tariffs and of tariff-plus-subsidy
combinations.

## C09. Deployment support can create industrial capabilities

Pillar: tools. Product: AIB deployment case; US memo. **Confidence: low. Verdict: mixed; capability is created, mostly
outside the subsidising country.**

**Supporting literature**
- Gerarden 2023: German subsidies raised firms' investment in efficiency; 32 percent of efficiency-driven adoption
  would not have occurred without them [gerarden2023demanding-f2] (S).
- Barwick et al. 2025 (batteries): subsidies and learning together raise EV sales 60 percent beyond the sum
  [barwick2025drive-f3] (S).
- Grubler 2010: France built 50 GW and a full domestic industry [grubler2010costs-f1] (D); Kavlak et al. 2018 attribute
  about 60 percent of PV cost decline to market-stimulating policy by assumption [kavlak2018evaluating-f4] (M).

**Contradictory literature.** Grubler 2010: unit costs rose 3.4-3.5 times [grubler2010costs-f2] (D).

**Qualifications**
- Most induced adoption and innovation was outside Germany [gerarden2023demanding-f3] (S*); 28 percent of US subsidy
  gains went to Japanese and Korean suppliers [barwick2025drive-f4] (S).
- Firm innovation explains 3-32 percent of panel cost decline [gerarden2023demanding-f5] (S*); learning-by-doing about
  7 percent of PV decline [kavlak2018evaluating-f2] (M).
- Duties cut deployment [wang2026incidence-f1] (S); India's output rise not attributable [probst2020shortterm-f4] (D*).
- GAO did not assess additionality [gao2015doe-f1] (D); AMC evidence lacks a counterfactual [kremer2020advance-f1]
  (D^); nuclear cost trends vary [lovering2016historical-f1] (D^).

**Boundary conditions.** Capability accrues where production is and where learning is steep.

**Implications for NEIS methodology.** The AIB deployment case tag and US memo should not present deployment support as
building domestic capability without a production-side mechanism. Frame deployment benefits as climate and cost; credit
capability to producing countries, which fits the AIB allied framing.

**Recommended language.** "Deployment support can drive global cost reduction and manufacturer innovation, but the
capability locates where production is cheapest, often abroad. Domestic capability from domestic deployment has not
been shown."

**Research requirements.** Extract Nemet 2009, Hoppmann et al. 2013, Johnson 2015, Escobar Rangel and Leveque 2015 and
Berthelemy and Escobar Rangel 2015 (outside corpus, not extracted).

## C10. Place-based coordination can address investment barriers

Pillar: tools. Product: clusters and corridors research. **Confidence: low. Verdict: mixed.**

**Supporting literature (local activity)**
- Criscuolo et al. 2019: area grants raised manufacturing employment about 10 percent per 10 points of subsidy, no
  large displacement [criscuolo2019causal-f1] (C).
- Busso et al. 2013: Empowerment Zones raised employment 12-21 percent [busso2013assessing-f1] (C) and resident wages
  [busso2013assessing-f2] (C*); deadweight loss about 13 percent [busso2013assessing-f4] (M).
- Kline and Moretti 2014: persistent manufacturing gains [kline2014local-f1] (C); national benefits exceeded costs
  through infrastructure [kline2014local-f5] (S).
- Greenstone et al. 2010: incumbent TFP gains [greenstone2010identifying-f1] (C); Slattery and Zidar 2020: about 1,500
  jobs in the target industry [slattery2020evaluating-f1] (C); Wang 2013: FDI creation, no domestic crowding out
  [wang2013economic-f1] (C), [wang2013economic-f2] (C*); Juhász et al. 2024 review [juhasz2024new-f4] (R).

**Contradictory literature (national and welfare effects)**
- Kline and Moretti 2014: agglomeration gains offset elsewhere [kline2014local-f4] (S).
- Slattery and Zidar 2020: no spillovers beyond the target industry or countywide [slattery2020evaluating-f2] (C);
  house prices about 4 percent lower, marginal [slattery2020evaluating-f3] (A*).

**Qualifications.** No TFP gain [criscuolo2019causal-f4] (C); none at the smallest establishments
[busso2013assessing-f5] (C); per-case spillovers often negative [greenstone2010identifying-f4] (C); cost per job
$11,500-$858,000 [slattery2020evaluating-f4] (D); later zones weaker [wang2013economic-f4] (C^); diversion from nearby
zones [wang2013economic-f6] (C*); awardee growth advantage was confined to VC-active areas [lerner1999government-f2] (A^, associational, abstract only). None of these
studies tests coordination itself: they test incentives, zones and infrastructure.

**Boundary conditions.** Local job gains recur across the causal evaluations in this purposive corpus (activity, not
productivity or welfare). National gains depend on displacement and on whether the policy
relaxes a real constraint such as infrastructure.

**Implications for NEIS methodology.** Clusters and corridors work should report local and national effects separately,
treat firm-specific deals as high-cost with uncertain spillovers, and give the clearest national case to infrastructure
that relaxes a binding constraint.

**Recommended language.** "Place-based incentives have raised local activity in every causal evaluation in this corpus. Whether they add
investment nationally or move it is contested. The clearest national gain estimated comes from infrastructure that
relaxed a binding constraint, in one 1930s programme and a structural model.
Coordination mechanisms themselves have not been evaluated."

**Research requirements.** Extract Patrick 2016, Neumark and Kolko 2010, Lu, Wang and Zhu 2019 and LaPoint and Sakabe
(cited in [juhasz2024new-f4]; outside corpus, not extracted). Evaluations of cleantech hubs and corridors.

## C11. Conditional support can improve industrial policy effectiveness

Pillar: tools. Product: IPS Delivery & discipline pillar. **Confidence: low. Verdict: mixed; depends on what the
condition targets.**

**Supporting literature**
- Aldy et al. 2023: per-MWh credit produced about 10 percent more output than the upfront grant
  [aldy2023investment-f1] (C); output subsidies more cost-effective per the published abstract
  [aldy2023investment-f6] (M^).
- Busso et al. 2013: hiring conditions channelled wage gains to residents [busso2013assessing-f2] (C*).
- Conconi et al. 2018: compliance rose with the value of preferences [conconi2018final-f3] (C*).
- Barwick et al. 2025 (shipbuilding): simulated targeted, temporary designs doubled returns
  [barwick2025industrial-f5] (S*).
- Qualitative and review: [hausmann2003economic-f3] (Q), [juhasz2024new-f2] (R), [eca2022eu-f4] (Q).

**Contradictory literature**
- Probst et al. 2020: local content conditions raised bids 5-6 percent per kWh [probst2020shortterm-f1] (C).
- Criscuolo et al. 2019: need-based approval did not stop deadweight among large firms [criscuolo2019causal-f2] (C*).

**Qualifications.** Only strict, valuable conditions change behaviour [conconi2018final-f2] (C*); job promises remain
costly [slattery2020evaluating-f4] (D); repeat awards add nothing [lerner1999government-f3] (A^); merit selection
favours incumbents [wallsten2000effects-f3] (S^); milestones changed who was funded [fuchs2010rethinking-f3] (Q*);
origin conditions shift effects on outsiders [chen2008regionalism-f3] (A).

**Boundary conditions.** Payment for measured performance has causal support; sourcing and need conditions do not.

**Implications for NEIS methodology.** The IPS Delivery & discipline pillar should split conditionality into
performance-based payment (evidence-backed), sourcing conditions such as local content (evidence of cost) and need or
job promises (weak), and should not award strength for local content conditions without a cost check.

**Recommended language.** "Paying for measured performance can improve cost-effectiveness. Conditions that restrict
sourcing or rely on stated need have raised costs or failed to secure additionality."

**Research requirements.** Evaluations of clawbacks, milestone disbursement and sunset clauses (none in corpus).
Extract Johnson 2015 and Head, Mayer and Melitz 2024 (outside corpus, not extracted).

## C12. Institutional capacity constrains feasible policy design

Pillar: institutions. Product: NEIS policy framework; country memos. **Confidence: low. Verdict: supported with
qualifications; consistent direction, weak designs.**

**Supporting literature**
- Bandiera et al. 2009: prices for identical goods up to about 40 percent higher by governance type
  [bandiera2009active-f1] (A*); at least about 82 percent of waste is passive [bandiera2009active-f3] (S); a small
  central agency saves about 28 percent [bandiera2009active-f4] (D).
- GAO 2024: stockpile lacked demand data for over 40 percent of materials and release criteria
  [gao2024national-f4] (D), [gao2024national-f3] (D*).
- ECA 2022: weak contract remedies and no benchmarking [eca2022eu-f4, eca2022eu-f6] (Q).
- Garcia-Macia and Sollaci 2025: capture weight about 0.3 turns gains to losses [garciamacia2025industrial-f2] (M);
  Barwick et al. 2025: White List favoured SOEs [barwick2025industrial-f5] (S*).
- Qualitative and review: [fuchs2010rethinking-f1] (Q), [grubler2010costs-f4] (Q*), [hausmann2003economic-f3] (Q),
  [pack2006case-f3, juhasz2024new-f2] (R), [juhasz2024political-f1] (R^).

**Contradictory literature.** None.

**Qualifications.** Several links are about capture or funding, not capacity [fajgelbaum2020return-f6] (D*),
[gao2024national-f2] (D*), [lazzarini2015state-f4] (A). Upstream targeting can be read from input-output structure,
lowering information demands [liu2019industrial-f4] (S). Institutional design matters for outputs
[goldstein2018simultaneous-f1] (A). Correlations cannot separate developmental from rent-seeking states
[juhasz2024new-f3] (R). Other notes: [gao2015doe-f5] (D*), [slattery2020evaluating-f4] (D),
[lovering2016historical-f2] (D^), [muehlegger2022subsidizing-f4] (C*).

**Boundary conditions.** Binds most for discretionary, selective instruments.

**Implications for NEIS methodology.** Country memos and IPS should treat capacity as a constraint on selective
instruments, separate capacity (data, staff, contracts) from capture (political allocation), and prefer rule-based
designs where capacity is weak.

**Recommended language.** "Weak administrative capacity is associated with higher costs and failed delivery in audits
and case studies, especially for discretionary, selective instruments. Rule-based designs are argued to reduce the
demand on capacity, but this is not tested. Causal evidence is lacking."

**Research requirements.** Extract Best, Hjort and Szakonyi 2017/2023 and Howell et al. 2021 (outside corpus, not
extracted). No causal study varies capacity.

## C13. Allied specialization can reduce economic and fiscal costs

Pillar: sectors. Product: AIB Explorer; partnership memos. **Confidence: low. Verdict: weak; the evidence is against
autarky, not for allied-only specialisation.**

**Supporting literature**
- Helveston et al. 2022: global PV supply chains saved about $67bn over 2008-2020 versus national supply
  [helveston2022quantifying-f1] (M); China was the low-cost supplier.
- Barwick et al. 2025 (batteries): the whitelist cut global welfare about $2.2bn by excluding lower-cost Japanese and
  Korean suppliers [barwick2025drive-f5] (S).
- Amiti and Konings 2007: cheaper imported inputs raised importer TFP [amiti2007trade-f1] (C).
- Garcia-Macia and Sollaci 2025 [garciamacia2025industrial-f3] (M); Grossman et al. 2023 [grossman2023supply-f1] (T*).

**Contradictory literature**
- Chen and Mattoo 2008: club harmonisation and restrictive mutual recognition divert trade from outsiders
  [chen2008regionalism-f2, chen2008regionalism-f3] (A).
- Bagwell and Staiger 1999: FTAs conflict with efficient multilateral cooperation [bagwell1999economic-f4] (T*).

**Qualifications.** Rules of origin move sourcing to members, efficiency unknown [conconi2018final-f1] (C); gains
depend on partners' shocks [bonadio2021global-f2] (M); savings may be overstated [helveston2022quantifying-f3] (M*);
subsidy gains leak across allies [barwick2025drive-f4] (S); uncoordinated subsidies steal business from allies
[barwick2025industrial-f2] (S). Fiscal costs are not measured anywhere in the corpus.

**Boundary conditions.** Savings are shown against autarky. Relative to open sourcing, allied-only specialisation is
likely costlier by an unknown amount.

**Implications for NEIS methodology.** AIB Explorer and partnership memos should present allied specialisation as
cheaper than autarky but costlier than open trade, and should not claim fiscal savings without estimates. Choices about
the scope of the trusted network imply a cost trade-off the AIB should quantify.

**Recommended language.** "Specialising across countries lowers costs relative to national self-sufficiency (mostly
modelled evidence). Limiting it to allies may give up some of those savings; closed club arrangements have been
associated with trade diversion from outsiders (associational). The cost of allied-only sourcing and any fiscal
savings are unmeasured."

**Research requirements.** Extract Caselli et al. 2020 and Bagwell and Staiger 2011 (outside corpus, not extracted).
An AIB counterfactual (allied-only versus open versus national) for two or three technologies.

## C14. International interoperability can improve collective strategic outcomes

Pillar: institutions. Product: interoperable industrial strategy; sectoral compacts. **Confidence: very_low. Verdict:
weak; no strategic outcome is measured.**

**Supporting literature**
- Chen and Mattoo 2008: harmonisation and open mutual recognition are associated with higher trade
  [chen2008regionalism-f1, chen2008regionalism-f4] (A).
- Conconi et al. 2018: rules of origin moved Mexican sourcing to NAFTA partners [conconi2018final-f1] (C).
- Cross-border spillovers give a coordination rationale: [gerarden2023demanding-f3] (S*),
  [barwick2025industrial-f2] (S), [coe1995international-f3] (A^), [rotunno2024trade-f3] (A^),
  [bagwell1999economic-f1] (T*).
- ECA 2022: pooled procurement secured enough vaccine for all adults [eca2022eu-f1] (D), with no counterfactual.

**Contradictory literature.** None directly.

**Qualifications.** Pooling did not prevent a late start and early shortfalls [eca2022eu-f3] (D) and ended concentrated
on one supplier [eca2022eu-f2] (D). Restrictive designs divert trade [chen2008regionalism-f2, chen2008regionalism-f3]
(A). Efficient cooperation needs non-discrimination [bagwell1999economic-f3] (T*). Subsidy gains cross borders
[barwick2025drive-f4] (S); coordination value is largest for small open economies [garciamacia2025industrial-f3] (M).

**Boundary conditions.** Trade gains hold for open designs. The procurement case was an emergency with one supranational
negotiator.

**Implications for NEIS methodology.** Interoperable industrial strategy and sectoral compacts should present the
strategic benefit as a hypothesis, and AIB should track a measurable strategic outcome (supply concentration,
disruption exposure) for each compact so the claim can be tested.

**Recommended language.** "Interoperability measures such as harmonised standards and mutual recognition are associated
with higher trade among participants (associational, one study), and national subsidies spill across borders in ways coordination could internalise. Effects on
collective strategic outcomes have not been measured."

**Research requirements.** Extract Bagwell and Staiger 2011 and Head, Mayer and Melitz 2024 (outside corpus, not
extracted). Evaluations of joint stockpiling, the Minerals Security Partnership and EU joint procurement beyond vaccines.

## Changes after waves 2-3 (2026-12-10)

The corpus grew from 57 to 177 studies and from 242 to 735 findings (285 source-checked, 399 draft, 51 abstract-only;
nothing researcher-verified). Many new studies are US audits (GAO, DOE and Commerce inspectors general, CRS) and
European audits: these are implementation and fiscal evidence, not effectiveness evidence. Two confidence levels rose
(C07, C14); none fell. The registry history line for each claim records the change.

- **C01** (low, unchanged). Disruption rationale strengthened by causal network evidence: links more than doubled the
  GDP cost of the Tohoku shock [carvalho2021supply-f4] (M from a causal model), and propagation runs through specific,
  hard-to-switch inputs [barrot2016input-f2] (C). New audits show strategic labels used without analysis (EU hydrogen
  targets from a lobby paper [eca2024eu-f1] (D*); Hinkley's unquantified strategic benefits [nao2017hinkley-f5] (D*)).
  Security measures carry measured domestic costs: about $130bn in US supplier market value from entity listings
  [crosignani2026securing-f3] (C).
- **C02** (low, unchanged). Chip learning is small and cross-border [goldberg2024industrial-f1,
  goldberg2024industrial-f2] (S); Korean HCI plant gains without industry TFP gains [kim2021plantlevel-f3] (C); nuclear
  shows negative learning (A). About 40 percent of PV and wind LCOE decline came from finance [egli2018dynamic-f3] (D*).
- **C03** (low, unchanged). Airbus is the first advanced-economy entrant case (modelled viability)
  [neven1995european-f2] (M*); no average cross-country effect [rotunno2024trade-f4] (A*); early CHIPS/IRA capacity data
  are descriptive and track pre-existing trends [brandsaas2025plans-f1] (D*). Seven extraction "contradicts" links
  downgraded to "qualifies" because they bear on targeting or net benefit, not on whether advantage can be created.
- **C04** (very_low, unchanged). Narrow measures spread beyond their targets [crosignani2026securing-f1,
  eichenauer2024mild-f3] (C) and bind only with allied reach [bown2024semiconductors-f3] (Q*). Still no comparison of
  narrow and broad.
- **C05** (moderate, unchanged). Causal heterogeneity now covers loan guarantees (more jobs where credit is scarce
  [brown2017finance-f2] (C)) and spatial tax adders (worked for ITC solar, not PTC wind
  [keuzenkamp2026effectiveness-f2] (C)). Non-financial barriers (grid connection, skills, demand) appear in associational
  and audit evidence [johnston2026grid-f2, crs2026semiconductor-f2, crs2026semiconductor-f3] (A*, Q*).
- **C06** (low, unchanged). Demonstration base rate of about one third cancelled [nemet2018valley-f1] (D); FOAK
  overruns (D*); offshore wind CfD subsidy falling towards zero [jansen2020offshore-f2] (M*); solar more inframarginal
  than wind [bistline2025inframarginal-f2] (A, fragile).
- **C07** (raised to low). Causal negative interaction: the 45W lease credit undid 30D content rules
  [allcott2024effects-f1] (C). Several independent qualitative and associational sources show isolated instruments
  failing without a complement (carbon price for CCS [gao2021carbon-f5] (Q); transmission for generation
  [johnston2026grid-f4] (A*); workforce for fabs [crs2026semiconductor-f2] (Q*); stable market for localisation
  [lewis2007fostering-f4] (Q)). Still no package-versus-component evaluation; the comparative claim is unsupported.
- **C08** (low, unchanged). Export controls leaked to Chinese and allied suppliers with no domestic replacement
  [crosignani2026securing-f2, crosignani2026securing-f5] (C); historical cases of restriction without capacity
  (semiconductors 1986, GOES, rare earths, German PV trade defence) all point the same way (D, Q). Coordination remains
  untested.
- **C09** (low, unchanged). German PV collapse [ergen2026industrial-f2] (D) and nuclear deployment-learning limits
  against; content-tied EV credits raised domestic assembly modestly (12-15k auto jobs) [allcott2024effects-f3] (C) for.
  IRA deployment evidence measures construction activity, not capability [shimberg2026employment-f1] (C^).
- **C10** (low, unchanged). First tests of coordination programmes: R&D inputs rise, outputs and productivity mostly
  do not [bellego2014impact-f1, bellego2014impact-f3, martin2011public-f2] (C, C*). Spatial adders redirect investment
  [balkir2026green-f1] (C) without detectable jobs [keuzenkamp2026effectiveness-f3] (C).
- **C11** (low, unchanged). Content conditions raise domestic benefit per dollar [allcott2024effects-f4] (S) but leak
  and cut climate benefit [allcott2024effects-f6] (S); rules of origin work only up to an opt-out threshold
  [head2024laffer-f1] (T*); milestone conditions renegotiated or unenforced in audits.
- **C12** (low, unchanged). A large, consistent body of audits (OCED, GDO, LPO, IRS, NEVI, CHIPS, DPA, EU Chips Act)
  shows capacity limiting delivery (all D or Q). Confidence held at low because none is causal and administrative
  capacity is confounded with the 2025 political reversals [gao2026department-f2, jct2025estimated-f1].
- **C13** (low, unchanged). Cross-border learning spillovers [goldberg2024industrial-f2] (S) and sourcing-restriction
  costs [allcott2024effects-f6] (S) for; specialisation raising volatility in two thirds of countries
  [caselli2020diversification-f3] (M*) and allied subsidy duplication [bown2024semiconductors-f4] (R*) against.
- **C14** (raised to low). First causal evidence on a strategic outcome: unilateral entity listings were offset by
  allied suppliers until allies aligned [crosignani2026securing-f5] (C); a joint WTO case removed China's formal rare
  earth quotas [mancheri2019effect-f3] (Q). Commodity agreements collapsed over price defence and gain-sharing
  [gilbert1996international-f1, gilbert1996international-f4] (Q*).

**Audit of the 339 new links.** 309 kept; 6 removed as off-topic (C02 Frondel f5; C04 Allcott f2 and Gilbert f3; C09
Xing f2 and f4; C14 GAO 2025 electric f4); 24 restanced or re-noted (mostly C03 and C10 "contradicts" to "qualifies",
Airbus to "supports" for C03, C09 Hitaj f1 to "context"). Changed links carry `linked_by: ai_synthesis`.

---

## Audit of the claim links

The 220 AI-generated links were re-read against each finding's principal result on 2026-12-09.

| Action | Count | Examples |
|---|---|---|
| Kept unchanged | 164 | |
| Removed as not bearing on the claim | 15 | C02 Lazzarini profitability; C06 zone waves and nuclear costs (not maturity); C07 Aghion dispersion (design, not a package); C11 timing, dispersion and procurement mandates (not conditionality); C13 Javorcik ownership and Grubler design |
| Stance changed | 16 | C01 Gholz f2 contradicts to qualifies, Bloom f2 qualifies to supports; C02 Gerarden f3 and Grubler f3 contradicts to qualifies; C03 Wang 2013 f1 and Liu f3 supports to context, Wang and Houde f2 contradicts to qualifies; C04 Grubler f3 supports to qualifies; C06 Acemoglu f2 supports to qualifies; C07 Barwick batteries f3, Lerner f2, GAO 2015 f3 supports to qualifies; C11 Criscuolo f2 qualifies to contradicts; C12 Fajgelbaum f6, Goldstein f1, GAO 2024 f2 supports to qualifies |
| Note rewritten, stance kept | 25 | Design and verification caveats added (for example, the Wang and Houde model assumes no US capacity response) |
| Added | 47 | Mostly contradicting and qualifying links: C03 Blonigen via Juhász et al. 2024, Barwick shipbuilding f2; C04 Bonadio f3, Wang and Houde f2, GAO 2024 f3; C10 Slattery and Zidar f4, Greenstone f4, Wang 2013 f6; C13 Chen and Mattoo f2 |

New or changed links carry `linked_by: ai_synthesis`.

## Limits of this assessment

- The corpus is purposive. Absence of contradicting evidence for C05, C06, C12 and C14 reflects what was extracted.
- Structural (S) results are causal only within their models; several (Barwick et al. on shipbuilding, Wang and Houde)
  have strong modelling assumptions that decide the answer.
- Of 965 findings, 72 are abstract-only and 608 unchecked drafts (2026-12-12); both are marked and should count for less.
- Literature named as "outside corpus, not extracted" is a lead, not evidence.

## Re-assessment after waves 4-5 (2026-12-12)

Waves 4 and 5 added 58 studies (235 in total, 965 findings): mostly null or contradictory citation leads (enterprise
zones, R&D-grant crowding out, FDI spillovers, cluster policy), the IRA electoral and green-ARRA employment studies,
Buy American costs, nuclear cost overruns, the Gavi AMC evaluations, and US audits (DOE inspector general; GAO on Buy
America, Opportunity Zones, OCED and tax expenditures). Nearly all new findings are draft extractions.

The 191 extraction links (`ai_extraction_wave4`, `ai_extraction_wave5`) were audited: 160 kept, 21 restanced or
re-noted (now `ai_synthesis`), 10 removed as off-topic. Most corrections move links to `qualifies` or `context`: for
example, Lach 2002 on C05 moved from contradicts to qualifies, because a null R&D-grant additionality result does not
show an instrument matched to its barrier failing; recession-stimulus cost-per-job benchmarks on C10 moved to context.
Removed: government VC patenting and exits (C02, C03), a FIT-patenting finding on C02 (kept on C09), IRA electoral effects (C10), an economy-wide workforce
projection (C12), a liability-cap subsidy (C05), open-topic defence R&D (C04) and a duplicated hydrogen forecast (C06,
C07). One confidence level rose (C12); none fell; the C10 verdict weakened. Each claim's registry history records the
change.

- **C01** (low, unchanged). Lockdown harm concentrated in inputs where China supplies over 60 percent of world exports
  [lafrognejoussier2022supply-f4] (C*), which supports a concentration screen; transformer import dependence is
  descriptive [bis2021effect-f3] (D*). Nothing tests "strategic importance" as such.
- **C02** (low, unchanged; mixed). FDI-spillover studies cut against within-industry spillovers
  [aitken1999domestic-f1] (A*), [gorg2004much-f1] (R*) but find gains through supplier linkages to firms with absorptive
  capacity [gorg2004much-f3, gorg2004much-f2] (R*). Chinese zones raised productivity only through entry
  [lu2019place-f3] (C*). The revised formulation now rules out inward investment as a spillover proxy.
- **C03** (low, unchanged). Limiting evidence only: no robust link between Japanese targeting and 1990s growth
  [pinkovskiy2009growth-f1] (A^), Japan's chip lead lost under over-coordination [negrine2025chips-f4] (Q*), and the
  1986 chip agreement opened the US market to Korean entrants [bown2020united-f4] (Q*). 45X has no ex-post evaluation
  [crs2026section-f2] (R*).
- **C04** (very low, unchanged). Still no comparison of narrow and broad measures. Inventory buffers protected French
  firms in the 2020 lockdown while multi-sourcing did not [lafrognejoussier2022supply-f3,
  lafrognejoussier2022supply-f2] (C*); narrow controls were routed around or induced substitution
  [bown2020united-f1, bown2020united-f5] (Q*).
- **C05** (moderate, unchanged). The recipient-constraint pattern repeats: BNDES loans were additional only for
  credit-constrained repeat borrowers [lagedesousa2018relaxing-f1, lagedesousa2018relaxing-f4] (A*, C*) and Hermes
  guarantees mattered most for cash-poor firms [heiland2021export-f2] (A*). Relieving the constraint brought firms to
  par, not above [lagedesousa2018relaxing-f2] (C*). R&D-grant crowding-out results [lach2002subsidies-f2] (C*),
  [busom2000empirical-f2] (S*) qualify additionality but do not test matching.
- **C06** (low, unchanged). The first same-instrument comparisons across stages, both qualitative: KfW concessional
  debt was useful early and unnecessary once solar matured [geddes2018multiple-f2, geddes2018multiple-f3] (Q*); the AMC
  scaled late-stage products but did not speed development [dalberg2021gavi-f1] (Q*).
- **C07** (low, unchanged; unsupported as a comparison). Green spending created jobs only where green skills existed
  [popp2021employment-f3] (C*) and correlated with job growth only where training funds were added
  [chen2020green-f4] (D*); training pays off after 2-3 years [card2018what-f2] (R*). Suggestive of complementarity; no
  package is evaluated against its components.
- **C08** (low, unchanged). Another case of restriction without capacity: the GOES tariff left cores uncovered,
  processing moved to Canada and Mexico and the protected producer lost its market [bis2021effect-f1,
  bis2021effect-f2] (D*). Higher Buy American content shares cost about $238,000 per job
  [bombardini2024increasing-f3] (M*). Coordination is still untested.
- **C09** (low, unchanged; now "mixed, leaning against" for domestic capability). German deployment co-moves with
  patenting [bohringer2017impact-f1] (A*) but subsidy top-ups above market value do not [bohringer2017impact-f2] (A*);
  the AMC scaled capacity without accelerating development [dalberg2021gavi-f1, dalberg2021gavi-f2] (Q*, D*); nuclear
  overruns are pervasive [gilbert2017cost-f2] (D*).
- **C10** (low, unchanged; verdict weakened to "mixed, weakened"). Causal nulls: California enterprise zones
  [neumark2010enterprise-f1], ZFU displacement within 300 m [givord2013placebased-f4], the Energy Community RD
  [ashenfarb2024placebased-f1] and ARRA net of pre-trends [popp2021employment-f1] (all C*). Chinese zones remain a large
  positive [lu2019place-f1] (C*); cluster policies mostly show no benefit [nathan2013agglomeration-f1] (R*). The
  statement that every causal evaluation finds local gains is withdrawn from the revised formulation.
- **C11** (low, unchanged). Buy American conditions preserve jobs at about $132,000-238,000 per job
  [bombardini2024increasing-f2, bombardini2024increasing-f3] (M*); DOE did not enforce cost-share conditions
  [doeoig2013department-f2] (D*); local-content and technology-transfer requirements have no shown transfer effect
  [gorg2004much-f6] (R*).
- **C12** (raised from low to moderate). A domestic-preference rule lowered procurement prices mainly under ineffective
  bureaucrats and not under effective ones [best2023individuals-f3] (C*), and procurers explain 39 percent of price
  variation [best2023individuals-f1] (A*): the first causal evidence of the capacity-design interaction the claim
  asserts. About 25 new audits are consistent, e.g. 2 of 10 DOE project officers certified
  [doeoig2012department-f2] (D*) and no agency charged with evaluating Opportunity Zones [gao2020opportunity-f1] (D*).
  Caveats: the causal study is outside industrial policy and draft-extracted, and audits select problem programmes.
- **C13** (low, unchanged). Little new: allied co-location in Japan (TSMC) built capacity fast
  [negrine2025chips-f1] (D*), which is not specialisation.
- **C14** (low, unchanged). Qualitative repeats of the leakage mechanism: the Huawei controls were routed around
  through allied fabs [bown2020united-f1] (Q*) and Japan-Korea controls induced substitution [bown2020united-f5] (Q*).

## Claim types and tested formulations (2026-12-12)

**Why this section.** The earlier sections judged each registry statement, sometimes in a stronger form than NEIS's
own methodology uses it. This review reads what NEIS actually does (`docs/strategic_position.md`,
`docs/aib_methodology.md` sections 2, 6, 9 and 16, `docs/industrial-policy-strength-methodology.md` sections 1-3 and 8,
`docs/yards_fences.md`), records that proposition, and judges the evidence against a precise tested formulation of it.
Each claim now has `claim_type`, `neis_proposition`, `tested_formulation` and `verdict` in `claims.yml`; the full text is
there and abridged below. This section supersedes the confidence and verdict columns of the Summary table; the earlier
sections are kept as history. AI-provisional; not researcher-verified.

**Claim types** (vocab `claim_type`). An *empirical claim* can be supported or contradicted directly. A *theoretical
mechanism* is assessed by whether the mechanism is observed to operate. A *methodological hypothesis* is a NEIS design
rule; it is assessed through its testable premises. A *normative principle* (for example "instruments should match
barriers") is neither confirmed nor contradicted; only its empirical premises are judged.

**Genuine contradiction or qualification** (vocab `claim_stance_strength`, field `strength` in `claim_evidence.yml`).
A link stays `contradicts` with `strength: genuine_contradiction` only when the finding shows the opposite of the tested
formulation in a setting that meets the conditions NEIS itself sets, with a design that could show it. Findings about a
different outcome (welfare instead of activity, national instead of local), a setting NEIS already excludes (mature
commodity nodes, no capability anchor), an unconditioned average, a short horizon, or overlapping instruments are
qualifications: restanced to `qualifies` with `strength: qualification`. A qualification is not harmless. Several (cost
per job, displacement, business stealing) are the main limits on how NEIS should use a claim. Absence of positive
evidence is recorded as a gap, never as a contradiction.

**Package-level findings.** Barwick et al. (shipbuilding entry, production and investment subsidies)
[barwick2025industrial-f3, barwick2025industrial-f4] and the IRA EV credits [allcott2024effects-f1,
allcott2024effects-f4, allcott2024effects-f6] are read as evidence about bundles, not single instruments. Instrument
attribution in the findings table is being audited separately.

| Claim | Type | NEIS proposition (abridged) | Tested formulation (abridged) | Confidence | Verdict |
|---|---|---|---|---|---|
| C01 Strategic importance establishes a rationale for assessing intervention | normative principle | Strategic significance is measured per node: supply-chain need (dependence, concentration, risky suppliers, no trusted alternatives: a security and disruption externality) and Strategic Industrial Value (commons and option value: spillovers; market size alone capped). It triggers assessment; Position decides; policy never enters (strategic_position.md decision chain, Principles, sections 1-2; IPS section 2) | Premises: (P1) concentrated dependence on hard-to-substitute inputs has disruption costs that propagate beyond the firms choosing suppliers; (P2) some nodes generate spillovers (C02); so (P3) such nodes merit assessment, not automatic intervention | **moderate** (was low) | Premises supported for disruption (causal: disasters, lockdowns); spillover premise mixed; Need-indicator validity and coercive cut-offs untested |
| C02 Domestic manufacturing can generate spillovers | empirical claim | Commons = one third of the prize, from curated node attributes (process knowledge, workforce and suppliers, adjacent innovation); mature commodity nodes go to the large-yard case (section 2) | In some nodes domestic production benefits other domestic firms, with incidence varying by node as the attributes assume | low | Existence supported (causal); magnitudes small, partly cross-border; nuclear contradicts the "yes" process-knowledge attribute; Korean HCI no industry-region gain |
| C03 Industrial policy can create new comparative advantages | empirical claim | Catch Up only with a high prize and a credible pathway: a capability anchor plus corroboration (section 4) | Where an anchor exists, targeted, time-limited policy can raise position (share or RCA with falling cost or rising productivity) in some settings | low | Supported with qualifications for follower economies; costly; untested for advanced economies and cleantech; consistent with the anchor rule |
| C04 Narrow security interventions outperform broad self-sufficiency | methodological hypothesis | Secure is scoped to the node or sensitive layer with an acute vulnerability; delivery follows trusted supply, not reshoring; AIB nodes are HS6-level (Principles, section 4 Step 1; AIB sections 2, 9, 16) | Node-scoped measures via trusted supply meet the security goal more cheaply than sector-wide self-sufficiency; premises (a) broad is costly, (b) node measures cut the exposure, (c) their spillovers stay small | **low** (was very low) | Indirectly supported: (a) yes, (b) one causal buffer study plus input-specificity evidence, (c) qualified (spillover and leakage); comparison untested |
| C05 Instruments should match investment barriers | normative principle | IPS binding-constraint fit, 20 of 100 points; gateway caps; fit matrix is judgement (IPS sections 3, 5, 8) | Premise: effects are larger where the relaxed constraint binds; ex-ante diagnosis and fit values tested separately | moderate | Premise supported (causal, finance and tax); diagnosis and fit values untested |
| C06 Effectiveness varies with maturity | empirical claim | IPS maturity fit, 15 points; wrong maturity caps at 50 (IPS sections 3-4) | Same instrument differs across stages, in the directions the IPS matrix assumes | low | Variation supported; IPS directions only qualitative |
| C07 Complementary packages can outperform isolated interventions | theoretical mechanism | IPS: same-mechanism instruments substitute; across mechanisms noisy-OR (diminishing returns); conflicting bundles score 0 (IPS sections 3, 8, tests G and H) | (a) same-margin instruments do not add; (b) distinct-constraint instruments are complements | low | (a) supported, and stronger than IPS assumes (overlap can lower returns); (b) only as necessary prerequisites; no package evaluated against its parts |
| C08 Trade restrictions should be coordinated with capacity development | normative principle | IPS sequencing rules and bundle coherence; negative spillovers reported (IPS sections 3, 8) | Premises: (a) restriction without capacity is costly and leaks; (b) coordination does better | low | (a) supported (causal, short run); (b) untested; protection alone built capacity where prerequisites existed |
| C09 Deployment support can create industrial capabilities | empirical claim | Accelerate says nothing about where equipment is made; deployment case tags never change a choice; deployment enters industry only via the home-market lift in the market prize (sections 2, 4) | Deployment support builds capability somewhere; a large stable home market raises the chance some locates domestically | low | Global capability supported (structural); domestic capture mixed (German PV against; wind, French nuclear for, descriptive) |
| C10 Place-based coordination can address investment barriers | empirical claim | Clusters and corridors and sub-national research; not scored in the posture engine or IPS | Place-based programmes can raise investment and activity in targeted places; national effects separate | low | Mixed: many causal local gains (often displaced) against four genuine nulls; national gains only via infrastructure |
| C11 Conditional support can improve effectiveness | empirical claim | IPS conditionality, 4 points: performance-linked 1.0, eligibility only 0.5; content rules are instruments (IPS section 3) | Enforced performance-linked conditions improve (cost-)effectiveness; eligibility-only less | low | Supported in narrow form (one causal comparison, simulations); no causal test of clawbacks or milestones; sourcing conditions are a separate instrument with costs |
| C12 Institutional capacity constrains feasible design | empirical claim | IPS implementation capacity, 4 points; country memos (IPS section 3) | Weaker administrative capacity means worse delivery and conditions design effects; capture and durability separate | moderate | Supported with qualifications (audits plus one causal interaction outside industrial policy) |
| C13 Allied specialization can reduce costs | empirical claim | Partner where need is high and no pathway; partner cells need 0.3 of catch-up strength; AIB costless-diversification frontier (section 4; IPS section 9; AIB sections 6, 9) | Relying on trusted partners' specialised capacity costs less than national capacity in every node | low | Directionally supported against self-sufficiency (modelled; global not allied data); allied-only likely costlier than open trade; fiscal savings unmeasured |
| C14 Interoperability can improve collective strategic outcomes | theoretical mechanism | AIB COORDINATE (modelled coordination dividend), Strategic Sectoral Compacts, aligned fences (AIB sections 9, 16) | For some instruments (controls, screening, joint procurement, stockpiles) coordinated allied measures achieve what unilateral ones do not | low | Leakage mechanism supported (one causal study plus cases); resilience and coercion unmeasured |

**Contradicting links re-judged.** All 54 links that were `contradicts` now carry a strength: 10 genuine contradictions
remain, 43 were restanced to `qualifies` and 1 to `context`. The genuine contradictions:

| Claim | Finding | Why it is genuine | Weight |
|---|---|---|---|
| C02 | [grubler2010costs-f2] (D) French reactor costs rose about 3.5-fold as the programme scaled | NEIS scores nuclear Refining, Components and Assembly `process_knowledge: yes` | descriptive, source-checked |
| C02 | [escobarrangel2015revisiting-f2] (A) fleet-wide experience went with higher cost per MW | same node attribute; industry-level, not firm-level, experience | associational; cost data disputed [koomey2017reply-f2] |
| C02 | [kim2021plantlevel-f3] (C) no industry-region TFP gain in targeted Korean HCI cells | against within-industry-region spillovers in a promoted setting | causal; Lane finds downstream gains [lane2025manufacturing-f5] |
| C03 | [pack2006case-f1] (R) promoted Japanese and Korean sectors showed no faster TFP | promoted sectors had existing bases | weak: correlational studies, conceded counterfactual gaps |
| C09 | [ergen2026industrial-f2] (D) the largest PV home market lost its makers | contradicts the home-market leg as `io_home_market` uses it | descriptive, source-checked |
| C09 | [frondel2010economic-f4] (R*) German PV demand leaked to imports | same case | draft synthesis |
| C10 | [neumark2010enterprise-f1] (C*) no employment effect of California zones | a spatial incentive with no local effect | causal, draft |
| C10 | [martin2011public-f4] (A*) French cluster programme attracted no firms | a coordination programme with no location effect | associational, draft |
| C10 | [nathan2013agglomeration-f1] (R*) Porter-type cluster policies typically show no benefit | coordination programmes in general | review, draft |
| C10 | [ashenfarb2024placebased-f1] (C*) no queue-entry shift at Energy Community thresholds | spatial adder, investment outcome | causal, draft, 14 months; conflicts with [keuzenkamp2026effectiveness-f1] |

**Supports audit.** A sample of supports links (C01, C04, C07, C09, C11, C12, C13, C14) was re-read against the tested
formulations; 17 that supported a stronger or different reading were restanced (14 to `qualifies`, 3 to `context`):
bundle attribution caveats and a descriptive queue statistic on C07; finance-sector learning on C09; content and
rules-of-origin findings on C11; capture, political durability and market structure on C12 (8 links); trade-flow
outcomes on C14. C05, C06, C08 and C10 supports were not re-audited in this pass.

**Counts after this review** (links; causal or structural in brackets): C01 11 (6) supports, 0 contradicts, 22 qualifies;
C02 12 (8), 3 (1), 38; C03 9 (6), 1 (0), 42; C04 15 (5), 0, 26; C05 42 (13), 0, 32; C06 25 (5), 0, 18; C07 12 (1), 0,
32; C08 19 (8), 0, 23; C09 8 (2), 2 (0), 46; C10 20 (18), 4 (2), 55; C11 11 (5), 0, 42; C12 77 (3), 0, 35; C13 9 (4), 0,
20; C14 13 (5), 0, 23. 766 links in all.

### What changed, claim by claim

- **C01** (low to moderate). The earlier verdict ("specific failures, not importance, give the rationale") answered a
  reading NEIS does not make: its Need and Prize are already built from named rationales (dependence and concentration
  for a security externality; commons for spillovers) and only trigger assessment. Against that proposition the
  disruption premise has causal support [boehm2019input-f1, carvalho2021supply-f4, barrot2016input-f2] (C, S, C) and
  [khanna2022supply-f1, lafrognejoussier2022supply-f4] (C*). Still open: whether the Need indicators (import share,
  HHI, China share) pick out hard-to-substitute inputs, since generic inputs do not propagate [barrot2016input-f2]; no
  evidence on coercive cut-offs; no valuation of security benefits.
- **C02** (low). Read as an existence claim applied node by node. Seven contradictions became qualifications (mature
  segment, recipients' own TFP, horizontal FDI, an abstract-only policy result). Three stand, two of them against
  NEIS's own nuclear attributes: the nuclear `process_knowledge: yes` values should be reviewed against the cost
  evidence, or the attribute's meaning (capability to build at all, not cost learning) stated.
- **C03** (low). Against the anchor-conditioned Catch Up rule, most nulls are unconditioned averages, short horizons or
  cost results; the DRAM case [irwin1996trade-f2] failed where US firms had already left, which fits the anchor rule.
  One weak genuine contradiction [pack2006case-f1]. The cost evidence [barwick2025industrial-f3] (S, package) remains
  the main limit: Catch Up says a position can be built, not that it is worth the subsidy.
- **C04** (very low to low). Typed as NEIS's node-scoping hypothesis. Premise (a) is supported
  [fajgelbaum2020return-f4, flaaen2026disentangling-f2] (S, C) and [helveston2022quantifying-f1, bonadio2021global-f1]
  (M); premise (b) by [lafrognejoussier2022supply-f3] (C*) and [barrot2016input-f2] (C); premise (c) is qualified by
  spillovers and leakage [crosignani2026securing-f3, crosignani2026securing-f5] (C). The comparison remains untested.
- **C05** (moderate). Typed as a normative principle; its empirical premise keeps causal support. Unchanged.
- **C06** (low). Tested against the IPS maturity matrix's directions, which only qualitative evidence supports
  [geddes2018multiple-f3, dalberg2021gavi-f1] (Q*). Unchanged.
- **C07** (low). IPS already treats same-mechanism instruments as substitutes, so overlap findings
  [barwick2025industrial-f4] (S, package), [bistline2025inframarginal-f3] (A) and [allcott2024effects-f1] (C) qualify
  rather than contradict. But Barwick shows overlap can *lower* returns, and IPS counts production and investment
  subsidies as different mechanisms that add: worth testing whether producer subsidies on one capacity margin should
  share a substitution group. The complement leg rests on necessary-prerequisite evidence
  [popp2021employment-f3] (C*), [johnston2026grid-f4] (A*), [gao2021carbon-f5] (Q), which is not the same as a
  demonstrated complementarity.
- **C08** (low). Typed as a normative principle; premise (a) supported, (b) untested. Unchanged.
- **C09** (low). NEIS's Accelerate posture makes no domestic-manufacturing claim, so most nuclear cost findings
  qualify. The German PV case is a genuine contradiction of the home-market lift in the market prize, which assumes
  domestic demand makes domestic production more valuable; wind [lewis2007fostering-f1] (D) points the other way.
- **C10** (low). Tested on local investment and activity. National-effect, welfare and productivity findings became
  qualifications; four nulls on the tested outcome stand, all draft and three causal.
- **C11** (low). IPS scores performance-linked conditions, not content rules. All seven contradicting links concerned
  sourcing conditions, self-asserted eligibility or compliance costs, so they qualify. The narrow claim rests on one
  causal comparison [aldy2023investment-f1] (C) and simulations [xing2021what-f5, barwick2025industrial-f5] (S*). IPS's
  half credit for eligibility-only conditions has weak support [criscuolo2019causal-f2] (C*).
- **C12** (moderate). Capture, durability and market-structure findings now qualify rather than support; the claim is
  about administrative capacity. IPS scores durability separately but has no capture sub-score.
- **C13** (low). Trade-diversion and FTA-theory findings measure allied clubs against open trade; NEIS's Partner
  posture compares them with national self-sufficiency. Qualifications, not contradictions; the open-trade
  comparison is still the main caveat for AIB messaging.
- **C14** (low). The tin agreement collapse [gilbert1996international-f1] (Q*) is a design lesson for joint
  arrangements (adjustment rules), not evidence against coordination. Harmonisation trade flows no longer count as
  strategic outcomes.

**Methodology flags from this review** (for NEIS decision, not applied): review nuclear process-knowledge attributes
(C02); consider wider IPS substitution groups for producer subsidies on one margin (C07); add an input-specificity test
to supply-chain need or the Secure engine (C01); state that the home-market lift assumes domestic capture and cite
the German PV counter-case (C09); revisit the 0.5 credit for eligibility-only conditions (C11).
