# NEIS claim assessment (brief section 24)

**Status: AI-provisional; not researcher-verified.** Review date 2026-12-09; re-assessed 2026-12-10 after extraction
waves 2-3 (177 studies, 735 findings; see 'Changes after waves 2-3' below). Evidence Base v0.1.0.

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
| C01 | Strategic importance establishes a rationale for assessing intervention | low | 9 (5) | 0 (0) | 22 | supported with qualifications: specific failures, not "importance", give the rationale |
| C02 | Domestic manufacturing can generate innovation and learning spillovers | low | 12 (8) | 8 (3) | 26 | mixed; firm-level learning small and often cross-border |
| C03 | Industrial policy can create new comparative advantages | low | 9 (6) | 8 (2) | 28 | supported with qualifications, for follower economies only; no average effect across countries |
| C04 | Narrowly targeted security interventions outperform broad self-sufficiency | very_low | 13 (4) | 0 (0) | 17 | weak: the comparison is untested; narrow measures spill beyond targets |
| C05 | Instruments should match underlying investment barriers | moderate | 35 (12) | 0 (0) | 20 | supported with qualifications |
| C06 | Effectiveness varies with technological and commercial maturity | low | 20 (5) | 0 (0) | 13 | supported with qualifications (mostly descriptive and modelled) |
| C07 | Complementary packages can outperform isolated interventions | low (was very_low) | 11 (0) | 3 (2) | 22 | unsupported as a comparison; interactions real, often negative; isolated instruments fail without complements |
| C08 | Trade restrictions should be coordinated with capacity development | low | 15 (8) | 0 (0) | 18 | weak: restriction without capacity is costly; coordination untested |
| C09 | Deployment support can create industrial capabilities | low | 8 (2) | 6 (1) | 28 | mixed: capability is created, mostly abroad; German PV a counter-case |
| C10 | Place-based coordination can address investment barriers | low | 18 (16) | 5 (3) | 25 | mixed: activity redirected; coordination programmes raise inputs more than outputs |
| C11 | Conditional support can improve effectiveness | low | 12 (6) | 6 (4) | 26 | mixed: depends on what the condition targets and whether it is enforced |
| C12 | Institutional capacity constrains feasible policy design | low | 57 (2) | 0 (0) | 23 | supported with qualifications; consistent audits, designs weak |
| C13 | Allied specialization can reduce economic and fiscal costs | low | 9 (4) | 3 (0) | 15 | weak: evidence is against autarky, not for allied-only |
| C14 | International interoperability can improve collective strategic outcomes | low (was very_low) | 14 (5) | 1 (0) | 16 | weak: one causal strategic outcome (control leakage without allies) |

Totals: 252 links (of the original 220: 164 kept unchanged, 16 restanced, 25 re-noted with stance kept, 15 removed as
off-topic; 47 added, mostly contradicting and qualifying links). Context links (C03: 2, C04: 1) are not counted above.

Counts updated 2026-12-10: 585 links after waves 2-3 (339 extraction links audited: 309 kept, 24 restanced or
re-noted, 6 removed). Context links: C03 2, C04 1, C09 1. The causal-or-structural share fell for most claims because
the new studies are weighted toward audits and descriptive cases (implementation evidence, not effectiveness).

## Contradictions to NEIS hypotheses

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
- 26 findings are abstract-only and 64 unchecked drafts; both are marked and should count for less.
- Literature named as "outside corpus, not extracted" is a lead, not evidence.

## Changes after wave 4 (2026-12-11)

Wave 4 added 17 studies (194 in total), mostly null or contradictory citation leads plus a few US policy items. Examples: Yagan (2015) on the dividend tax cut; Neumark and Kolko (2010) on enterprise zones; Lach (2002) and David, Hall and Toole (2000) on R&D subsidy crowding-out; Aitken and Harrison (1999) on FDI spillovers; Lu, Wang and Zhu (2019) on Chinese zones; Howell et al. (2025) on defence R&D reform; GAO on Buy America waivers; CRS on 45X; and the BIS Section 232 transformer report.
Extraction proposed 58 new claim links (linked_by `ai_extraction_wave4`). They are listed below with contradicting and qualifying links first. **Confidence levels were not re-assessed in this pass**: no new link changes the direction of a claim, but C05, C10 and C11 gain notable qualifications. All links are AI-provisional and the findings are draft (estimates source-checked).

**C01**
- supports: Over 80 percent import dependence for LPTs, and mostly imported cores, illustrate strategic importance establishing a case for assessment. Not every transformer class met the threat threshold. [bis2021effect-f3] (U.S. Department of Commerce (2021))

**C02**
- contradicts: Foreign-owned production in an industry lowers the productivity of domestic plants there (market stealing), not learning spillovers. [aitken1999domestic-f1] (Aitken and Harrison (1999))
- qualifies: Productivity gains were small and came from the composition of entrants, with negligible within-firm improvement. This is weak evidence for learning spillovers from zone-attracted manufacturing. [lu2019place-f3] (Lu et al. (2019))
- qualifies: Net economy-wide productivity effect of FDI is close to zero or negative; recipient plants capture the gains. [aitken1999domestic-f3] (Aitken and Harrison (1999))

**C03**
- qualifies: Earlier coordinated policy coincided with Japanese leadership, but over-coordination then locked firms into a homogenised structure that failed to adapt. Any comparative advantage created was not sustained. [negrine2025chips-f4] (Negrine et al. (2025))
- qualifies: Clean manufacturing investment rose after the IRA, but CRS cannot attribute it to 45X, and investment was growing fast before the IRA. [crs2026section-f1] (Congressional Research Service and Buffie (2026))
- qualifies: There is no post hoc evaluation of 45X, only ex-ante cost projections. The claim that it creates comparative advantage is untested. [crs2026section-f2] (Congressional Research Service and Buffie (2026))

**C04**
- qualifies: Capacity in commoditised legacy nodes, subsidised on security grounds, suffers weak demand and low utilisation, a cost of untargeted resilience capacity. [negrine2025chips-f2] (Negrine et al. (2025))
- qualifies: Narrowly specified government R&D topics had no adoption, investment or patenting effect, while open topics worked. Narrow specification of the solution can backfire, even if narrow targeting of the objective is right. [howell2025opening-f3] (Howell et al. (2025))
- supports: A broad steel tariff, untargeted to the binding node (cores and LPTs), had adverse downstream effects. The report itself finds most transformer classes adequately supplied. [bis2021effect-f1] (U.S. Department of Commerce (2021))

**C05**
- contradicts: Short-run DID shows no detectable net addition to private R&D from Israeli R&D grants. A grant instrument assumed to address a finance or spillover barrier showed no measurable additionality in this design. [lach2002subsidies-f2] (Lach (2002))
- qualifies: Even where credit constraints were real, loans only brought firms level with unconstrained peers; relieving the finance barrier did not raise productivity above them. [lagedesousa2018relaxing-f2] (Lage de Sousa and Ottaviano (2018))
- qualifies: A third of public R&D studies find crowding out, so whether support is additional depends on programme and context. [david2000public-f1] (David et al. (2000))
- qualifies: Selection of recipients biases additionality evidence upward; selection-corrected studies (Wallsten SBIR) find near one-for-one displacement. [david2000public-f3] (David et al. (2000))
- qualifies: R&D matching grants partly financed projects firms would have done anyway and led firms to cut unsupported projects. Additionality was well below the matching rate. [lach2002subsidies-f3] (Lach (2002))
- qualifies: The published version finds additionality only at small (likely finance-constrained) firms and none on average, because grants went mainly to large firms. [lach2002subsidies-f5] (Lach (2002))
- qualifies: CRS flags windfalls for inframarginal producers and inefficiency of intermediate-good subsidies for emissions goals. [crs2026section-f3] (Congressional Research Service and Buffie (2026))
- supports: A broad capital-tax cut aimed at the cost of capital did not move investment, so instruments that do not target the binding barrier (here, marginal investment financed from retained earnings) can fail completely. This supports matching instruments to barriers. [yagan2015capital-f1] (Yagan (2015))
- supports: Zone capital subsidies helped capital-intensive industries more than labour-intensive ones. The instrument's design determines who responds. [lu2019place-f6] (Lu et al. (2019))
- supports: Concessional loans went partly to firms without a credit constraint (one-time borrowers), where they could not be additional, which shows why instruments need to be matched to the barrier. [lagedesousa2018relaxing-f1] (Lage de Sousa and Ottaviano (2018))
- supports: No productivity effect for unconstrained one-time borrowers. [lagedesousa2018relaxing-f4] (Lage de Sousa and Ottaviano (2018))
- supports: The CEFC's debt-only offer did not address technology and revenue risk for biomass and waste-to-energy developers. The instrument did not fit the barrier. [geddes2018multiple-f4] (Geddes et al. (2018))

**C06**
- supports: The frontier leap (Rapidus) mobilises little private capital and carries high risk, while the mature-node foreign-partner model (JASM) moved fast. Effectiveness appears to vary with maturity. [negrine2025chips-f3] (Negrine et al. (2025))
- supports: Concessional KfW lending is seen as unnecessary and possibly crowding out in mature solar and wind, while early-phase support showed no major crowding out. [geddes2018multiple-f3] (Geddes et al. (2018))
- supports: Public lending helped banks learn solar risk early, and its value fell as the market matured. [geddes2018multiple-f2] (Geddes et al. (2018))

**C07**
- qualifies: A projected technical-workforce gap implies capital subsidies for fabs may need workforce complements. This is an industry-commissioned projection, not an observed shortage. [sia2023chipping-f1] (Semiconductor Industry Association and Oxford Economics (2023))
- supports: Feed-in tariffs address revenue risk and state investment banks address novelty and track-record risk. Qualitative evidence only. [geddes2018multiple-f5] (Geddes et al. (2018))

**C08**
- qualifies: A domestic procurement preference shifted contracts to domestic producers at no average price cost, but only as an activity outcome; it does not show that domestic capacity was built. [best2023individuals-f2] (Best et al. (2023))
- supports: A steel tariff on GOES that left downstream laminations and cores uncovered, with no capacity support for processors, coincided with processing moving to Canada and Mexico. Evidence that uncoordinated restrictions can erode domestic capacity. [bis2021effect-f1] (U.S. Department of Commerce (2021))
- supports: The protected upstream producer lost its domestic customer base despite a 56 percent drop in direct imports. Protection without downstream capacity did not secure the producer. [bis2021effect-f2] (U.S. Department of Commerce (2021))
- supports: Commerce's own options analysis warns that extending tariffs downstream would push transformer assembly offshore. It favours capital loans tied to demand plus partner purchase agreements. [bis2021effect-f4] (U.S. Department of Commerce (2021))

**C09**
- qualifies: R&D contracts with prospective government demand led to military adoption of new technology, but only under open topic design. [howell2025opening-f1] (Howell et al. (2025))

**C10**
- contradicts: California's state enterprise zones (hiring credits and tax benefits) had no detectable employment effect. [neumark2010enterprise-f1] (Neumark and Kolko (2010))
- contradicts: Weak evidence of fewer establishments; administrative burden tilted benefits to large firms. [neumark2010enterprise-f2] (Neumark and Kolko (2010))
- qualifies: Place-based IRA investment did not produce the expected local political feedback in 2024. Place-based coordination may attract investment without building a durable coalition. [muller2025big-f1] (Müller (2025))
- qualifies: 80-90 percent of gains came through net entry, and the authors concede that entrants may be relocations. Local gains may overstate national creation. [lu2019place-f2] (Lu et al. (2019))
- qualifies: Net benefits are positive only under accounting that counts possibly relocated local gains as benefits and leaves land, infrastructure and credit subsidies out of costs. [lu2019place-f5] (Lu et al. (2019))
- qualifies: Competitive place-based grants mobilised 529 coalitions but strained applicant capacity. There is no outcome evidence that coordination addressed investment barriers. [parilla2022future-f1] (Parilla et al. (2022))
- qualifies: Private industry contributes a small share of pledged funding (other sources 6 percent including philanthropy), so leverage is mostly public. [parilla2022future-f2] (Parilla et al. (2022))
- supports: Large local increases in capital, jobs and output from bundled zone incentives in China. [lu2019place-f1] (Lu et al. (2019))

**C11**
- qualifies: Domestic-content conditions were applied without any way to record the cost of the unreasonable-cost waivers. Conditionality cannot be assessed or tuned without monitoring capacity. [gao2023federal-f3] (U.S. Government Accountability Office (2023))
- qualifies: Conditions here are domestic-supply restrictions rather than performance conditions. The authors judge they likely inhibit competitiveness and recommend milestone- and KPI-linked funding instead. [negrine2025chips-f6] (Negrine et al. (2025))
- qualifies: OBBBA added foreign-entity and 65 percent domestic-content conditions but also cut duration and scope, a trade-off between conditionality and predictability. Effects are not assessed. [crs2026section-f4] (Congressional Research Service and Buffie (2026))
- supports: With no link to investment, the benefit went to shareholder payouts rather than capacity. This is indirect support for tying support to the objective (conditionality is not tested directly). [yagan2015capital-f3] (Yagan (2015))

**C12**
- qualifies: Gains from new green investment buy far less electoral support than local losses cost, which limits the political durability of policy designs that rely on feedback. [muller2025big-f3] (Müller (2025))
- qualifies: Chinese zones delegated approval, land, tax and finance powers to zone committees and tied officials' careers to zone performance. The result may depend on that institutional set-up, which limits transfer to other countries. [lu2019place-f1] (Lu et al. (2019))
- qualifies: The workforce constraint is economy-wide, so sector programmes compete for the same graduates. A modelled accounting gap. [sia2023chipping-f2] (Semiconductor Industry Association and Oxford Economics (2023))
- supports: Agencies could not keep a complete, correctable register of domestic-preference waivers, so the capacity to monitor domestic-content conditions was weak. [gao2023federal-f1] (U.S. Government Accountability Office (2023))
- supports: Split OMB/GSA responsibility with no agreement or metrics stalled the transparency tool. Institutional arrangements constrained implementation. [gao2023federal-f4] (U.S. Government Accountability Office (2023))
- supports: No independent cost-benefit evaluation exists; impact claims come from stakeholders. Evaluation capacity is a binding gap. [negrine2025chips-f5] (Negrine et al. (2025))
- supports: Individual procurers and organisations explain 39% of price variation for identical goods, so implementing capacity is a first-order constraint. [best2023individuals-f1] (Best et al. (2023))
- supports: The same domestic-preference rule lowers costs under weak bureaucrats and is neutral or harmful under effective ones, so the best design depends on capacity. [best2023individuals-f3] (Best et al. (2023))
- supports: Conventional SBIR topics produced lock-in of repeat award winners, an institutional failure mode. [howell2025opening-f4] (Howell et al. (2025))
- supports: Application complexity strained regional capacity and needed heavy technical assistance, which favours well-resourced regions. [parilla2022future-f1] (Parilla et al. (2022))
- supports: There was no common outcome framework at award, which limits later evaluation of the place-based programme. [parilla2022future-f4] (Parilla et al. (2022))

**C13**
- qualifies: The proposed response is negotiated USMCA purchasing of US GOES rather than unilateral tariffs. It is allied coordination aimed at keeping a domestic node, not specialization. [bis2021effect-f4] (U.S. Department of Commerce (2021))
- supports: Bringing in an allied foreign incumbent (TSMC) with domestic anchor customers delivered capacity fast and pulled in suppliers. The evidence is descriptive. [negrine2025chips-f1] (Negrine et al. (2025))

**C14**
- qualifies: Integrated North American grids and partner-country core production make a partner agreement the preferred tool. Prospective reasoning only. [bis2021effect-f4] (U.S. Department of Commerce (2021))

## Changes after wave 5 (2026-12-12)

Wave 5 extracted the 41 free items from request list 2 (235 studies in total). Among them: two new studies of the IRA's electoral effects, the green-ARRA employment study (Popp et al.), the German feed-in tariff and patenting (Böhringer et al.), the cost of Buy American rules, the nuclear cost-overrun rejoinders, foreign-investment spillover reviews, public venture capital in Canada, the second Gavi AMC evaluation, and US Buy America / DOE implementation audits.
Extraction proposed 133 new claim links (linked_by `ai_extraction_wave5`; 19 contradicting). They are listed below with contradicting and qualifying links first. **Confidence levels were not re-assessed in this pass.** The direction of C09 (deployment builds capability) and C10 (place-based coordination) is further weakened by null net-employment and patenting results. All links are AI-provisional and the findings are draft (estimates source-checked).

**C01**
- qualifies: Over a third of planned commercial projects are abandoned before construction, so announced pipelines overstate realised investment when judging whether intervention worked. The data cover commercial real estate only. [glancy2024commercial-f1] (Glancy et al. (2024))
- supports: Harm was concentrated in inputs where China dominates world supply, which supports concentration-based strategic screening; few firms were affected. [lafrognejoussier2022supply-f4] (Lafrogne-Joussier et al. (2022))

**C02**
- contradicts: Firms backed by government VC patent less than privately backed firms (associational, abstract only). [brander2010government-f2] (Brander et al. (2010))
- contradicts: Large deployment subsidies did not show innovation spillovers in domestic patent filings beyond a market-size effect. [bohringer2017impact-f2] (Böhringer et al. (2017))
- contradicts: Within-industry productivity spillovers from foreign manufacturers to domestic firms are mostly null or negative in firm-level panel studies; positive results come mainly from biased cross-sections. [gorg2004much-f1] (Gorg and Greenaway (2004))
- qualifies: Spillovers appear more often through backward linkages to local suppliers than within industries, but the evidence base was thin and some UK sectors show negative vertical effects. [gorg2004much-f3] (Gorg and Greenaway (2004))
- qualifies: Gains are concentrated in domestic firms with absorptive capacity and nearby firms; spillovers are not automatic. [gorg2004much-f2] (Gorg and Greenaway (2004))
- qualifies: Authors argue solar support needs very large learning or other non-carbon benefits to be justified. The spillover claim carries a heavy burden of proof. [abrell2019carbon-f4] (Abrell et al. (2019))

**C03**
- contradicts: Abstract reports no robust link between Japanese targeting and sector growth in the 1990s, repeating the Beason-Weinstein null. Low weight because only the abstract was read. [pinkovskiy2009growth-f1] (Pinkovskiy (2009))
- contradicts: Firms backed by government VC underperform privately backed firms on IPO and acquisition exits (associational, abstract only). [brander2010government-f1] (Brander et al. (2010))
- qualifies: China-based firms gained market share in heavily supported sectors (shipbuilding, solar, aluminium). This is descriptive, with no causal link to the subsidies. [oecd2025how-f4] (OECD (2025))
- qualifies: Trade restriction created opportunity for third-country entrants (Korea, Taiwan) rather than restoring US comparative advantage in memory. [bown2020united-f4] (Bown (2020))
- qualifies: At regional scale, subsidies struggle to create new locational advantage against agglomeration pull. [devereux2007firm-f2] (Devereux et al. (2007))

**C04**
- contradicts: Per the abstract only: even firm-targeted Entity List controls push targets toward alternative technological routes, so narrow targeting does not avoid substitution. [liu2026export-f2] (Liu et al. (2026))
- qualifies: In the model, stockpiling one rare earth lowers the prices of co-produced elements. Even narrowly targeted security measures have cross-element side effects in joint-product markets. [brown2018simulating-f1] (Brown and Eggert (2018))
- qualifies: Restraining legal Chinese output raises output from illegal producers and Mount Weld, so a dominant producer's supply leverage leaks to the fringe. [brown2018simulating-f2] (Brown and Eggert (2018))
- qualifies: Initial controls targeting chips were too broad for US firms and too narrow to deny Huawei. Narrow targeting works only if it hits the true chokepoint (tools, EDA). [bown2020united-f1] (Bown (2020))
- qualifies: Security controls imposed revenue losses on US firms and risked foreign design-out of US tools (per industry sources). [bown2020united-f2] (Bown (2020))
- qualifies: Controls on concentrated mature inputs prompt the target to substitute domestically, so security leverage from chokepoints decays. [bown2020united-f5] (Bown (2020))
- qualifies: Per the abstract only: targeted controls also redirect US suppliers' own R&D away from the incumbent US-led route, a cost to the controlling country. [liu2026export-f1] (Liu et al. (2026))
- qualifies: Broad ex-ante multi-sourcing did not protect French firms during the 2020 China lockdown, which weakens diversification-as-resilience arguments. [lafrognejoussier2022supply-f2] (Lafrogne-Joussier et al. (2022))
- supports: A targeted buffer (inventories) absorbed the shock where diversification did not, consistent with narrow, buffer-type security tools. [lafrognejoussier2022supply-f3] (Lafrogne-Joussier et al. (2022))

**C05**
- qualifies: The average association with exports is small once firm heterogeneity is controlled and marginally insignificant in linear FE. Additionality for the typical user is limited. [heiland2021export-f1] (Heiland and Yalcin (2021))
- qualifies: Government licensing is associated with more private financing deals, consistent with an instrument that addresses information asymmetry. The evidence is associational and abstract-level. [doblinger2019governments-f2] (Doblinger et al. (2019))
- qualifies: Public VC aimed at a financing gap shows suggestive crowding out of private VC and weaker treatment (abstract only). [brander2010government-f3] (Brander et al. (2010))
- qualifies: Support offered to firms already doing R&D and facing no binding finance barrier risks full crowding out. [busom2000empirical-f2] (Busom (2000))
- qualifies: Liability caps shift tail risk to the public. Risk-sharing instruments need to be priced against the construction-risk and cost-of-capital barriers they address. [gilbert2017cost-f4] (Gilbert et al. (2017))
- supports: Rising interconnection costs are driven by shared network upgrades charged project by project. That is an infrastructure and public-good barrier that tax credits do not address. [seel2023generator-f2] (Seel et al. (2023))
- supports: Public co-investment is associated with more private renewable investment, consistent with finance instruments addressing financing barriers. Associational only. [deleidi2020neither-f1] (Deleidi et al. (2020))
- supports: Export credit guarantees matter most where the financing barrier binds (small, cash-poor firms; tight interbank conditions), which supports matching instrument to barrier. [heiland2021export-f2] (Heiland and Yalcin (2021))
- supports: Argues that interventions should target the specific market failures facing firms, not a cluster outcome. [nathan2013agglomeration-f4] (Nathan and Overman (2013))
- supports: BAA protection is not aligned with sectors with scale economies, so it yields scant industrial-policy gains: an instrument mismatched to the underlying barrier delivers little. [bombardini2024increasing-f4] (Bombardini et al. (2024))

**C06**
- qualifies: EPR2 costs rose 30 percent before FID because design was immature. Support for early-series nuclear faces rising rather than falling cost estimates. [ccomptes2025filiere-f3] (Cour des comptes (2025))
- qualifies: Technical risk materialised at demonstration stage, and the payment terms did not limit federal exposure. Early-maturity support needs milestone-linked disbursement. [doeoig2013department-f4] (U.S. Department of Energy Office of Inspector General (2013))
- qualifies: Innovation responses to deployment support differ sharply by technology, with negative associations for biogas and biomass. [bohringer2017impact-f3] (Böhringer et al. (2017))
- qualifies: For long-lead, site-built technologies, financing and overrun risk dominate. Support suited to mature modular technologies may not transfer. [gilbert2017cost-f1] (Gilbert et al. (2017))
- qualifies: Less-subsidised, more mature wind abated far more cheaply than solar, and costs depended on market conditions. [abrell2019carbon-f2] (Abrell et al. (2019))
- supports: For an immature technology, the EU 2024 and 2030 electrolyser targets fall outside plausible growth paths, so maturity limits what policy can deliver. [odenweller2022probabilistic-f1] (Odenweller et al. (2022))
- supports: Green hydrogen likely stays under 1% of final energy until 2030 (EU) or 2035 (global) even at wind and solar growth rates. [odenweller2022probabilistic-f2] (Odenweller et al. (2022))
- supports: The AMC worked for scaling late-stage, licensed products but not for accelerating development. [dalberg2021gavi-f1] (Dalberg (2021))

**C07**
- qualifies: Workforce programmes show near-zero average employment effects within a year, so they cannot quickly supply labour for new plants. [card2018what-f1] (Card et al. (2018))
- qualifies: Training gains appear only 2-3 years after completion, so a workforce complement has to start well ahead of capacity. [card2018what-f2] (Card et al. (2018))
- qualifies: Instrument type matters: human-capital training pays off later, while subsidised public-sector jobs fail at every horizon. [card2018what-f3] (Card et al. (2018))
- supports: Qualitative: developers combined state RPS demand (PPAs) with federal cost support. GAO expects the effect of cutting credits to depend on state RPS status and retail price caps. [gao2015electricity-f5] (U.S. Government Accountability Office (2015))
- supports: Descriptive: clean technologies face higher interconnection costs than gas, so deployment subsidies without transmission investment or cost-allocation reform run into a grid bottleneck. [seel2023generator-f4] (Seel et al. (2023))
- supports: Green spending correlates with job growth only where paired with training funds. Suggestive, unconditional correlations. [chen2020green-f4] (Chen et al. (2020))
- supports: A three-sided chicken-and-egg problem across supply, infrastructure and end-use implies these must be developed together. [odenweller2022probabilistic-f2] (Odenweller et al. (2022))
- supports: Spending effects depend on a complementary workforce skill base, which is consistent with packaging capital support with workforce development. [popp2021employment-f3] (Popp et al. (2021))
- supports: Uptake depended on Gavi co-financing, advocacy and disease burden alongside the AMC, not on the AMC's own price signal. [dalberg2021gavi-f4] (Dalberg (2021))

**C08**
- qualifies: Efficiency gains at the dominant Chinese producer cut non-Chinese (Mount Weld) output and prices in the model. Diversified capacity is exposed to the leader's price moves unless protection or offtake sustains it. [brown2018simulating-f3] (Brown and Eggert (2018))
- qualifies: Per the abstract only: restrictions shrink markets for incumbent suppliers, which implies they need complementary support for those suppliers' capacity and R&D. [liu2026export-f1] (Liu et al. (2026))
- qualifies: Procurement trade restrictions without capacity measures raise costs when they become binding in sectors reliant on imported components. [bombardini2024increasing-f3] (Bombardini et al. (2024))
- supports: Uncoordinated trade instruments (Phase One purchase commitments versus export controls) worked against each other, illustrating the cost of failing to coordinate trade measures. [bown2020united-f3] (Bown (2020))
- supports: The 1986 STA protected US firms without rebuilding their DRAM capacity. It raised prices for US users and funded Japanese R&D and Korean entry instead. [bown2020united-f4] (Bown (2020))

**C09**
- contradicts: State-backed FOAK nuclear deployment ran 12 years late at roughly seven times the initial construction cost target, rather than demonstrating capability built. [ccomptes2025filiere-f1] (Cour des comptes (2025))
- contradicts: The more generous EEG regime and the subsidy top-up itself are not associated with additional patenting beyond market size. [bohringer2017impact-f2] (Böhringer et al. (2017))
- contradicts: Technology-specific tariffs, including the generous solar PV tariffs, show null or negative associations with patenting. [bohringer2017impact-f3] (Böhringer et al. (2017))
- contradicts: Nuclear deployment programmes show pervasive and large cost overruns (median 65 percent, over 97 percent of projects) rather than learning-driven cost declines. [gilbert2017cost-f2] (Gilbert et al. (2017))
- contradicts: A demand-pull AMC did not accelerate R&D or bring in earlier-stage entrants. [dalberg2021gavi-f1] (Dalberg (2021))
- qualifies: Section 1603 reached over 29,000 MW of projects, but that is an activity count with no additionality test. It does not show that deployment support built capability. [gao2015electricity-f2] (U.S. Government Accountability Office (2015))
- qualifies: Modelled only: the credits are large relative to developer returns for stylised projects. This is not observed evidence that credited projects were marginal. [gao2015electricity-f3] (U.S. Government Accountability Office (2015))
- qualifies: Only 21 percent of queued projects are built, and high-cost projects withdraw, so deployment support is constrained by grid access. The association is not causal, and NYISO wind withdrawals do not appear cost-driven. [seel2023generator-f3] (Seel et al. (2023))
- qualifies: Deployment spending produced employment only with a multi-year lag, and the jobs were mostly lower-paid manual work. [chen2020green-f1] (Chen et al. (2020))
- qualifies: Emergency-scale deployment could raise the odds of hitting 2030 targets and trigger manufacturing automation, but supply still stays small near term. Modelled, not observed. [odenweller2022probabilistic-f3] (Odenweller et al. (2022))
- qualifies: Disputes that the Korean programme shows nuclear learning, citing unaudited data. This weakens the main counterexample to cost escalation. [gilbert2017cost-f3] (Gilbert et al. (2017))
- qualifies: German/Spanish solar deployment support had very high static abatement costs; any capability or learning case has to outweigh this, and the study does not test it. [abrell2019carbon-f1] (Abrell et al. (2019))
- qualifies: Capacity scaled roughly 50-fold, but incumbent investments were partly pre-planned, so additionality is unproven. [dalberg2021gavi-f2] (Dalberg (2021))
- supports: Associational: FIT-driven deployment in Germany co-moves with more renewable patenting at the aggregate level, mainly for wind and hydro. [bohringer2017impact-f1] (Böhringer et al. (2017))

**C10**
- contradicts: Short-run losses in establishments in a 300 m ring around each zone were about as large as the in-zone gains, so the net local gain may be close to zero. [givord2013placebased-f4] (Givord et al. (2013))
- contradicts: Eligible incumbents received the same tax relief and showed no change in survival, jobs or finances. Support to them was a windfall. [givord2013placebased-f3] (Givord et al. (2013))
- contradicts: Reviewed evaluations typically find no benefit from Porter-style cluster policies, and cluster creation does worse still. [nathan2013agglomeration-f1] (Nathan and Overman (2013))
- contradicts: Tech City shows elastic boundaries, fragmented governance, displacement through inward investment, and rising rents. [nathan2013agglomeration-f3] (Nathan and Overman (2013))
- contradicts: RD at the Energy Community MSA thresholds finds no significant shift in queue entry or completion in the first 14 months. [ashenfarb2024placebased-f1] (Ashenfarb (2024))
- contradicts: Grants are least effective where there is no existing same-industry base, which is exactly where place-based policy aims to build one (abstract only). [devereux2007firm-f2] (Devereux et al. (2007))
- qualifies: A place-based tax incentive with no cap, broad asset eligibility and unknown take-up shows that place-based design does not by itself target a binding barrier or control fiscal exposure. [gao2020opportunity-f2] (U.S. Government Accountability Office (2020))
- qualifies: Interagency place-based coordination (303 grants re-prioritised) rested on an executive-order council set to expire in 2021, while the incentive runs to 2047. Coordination was not institutionalised. [gao2020opportunity-f4] (U.S. Government Accountability Office (2020))
- qualifies: Place-based green spending created jobs only where green skills already existed, so place targeting without local capability did not work. [chen2020green-f2] (Chen et al. (2020))
- qualifies: Zone status raised gross business entry, mostly through start-ups and relocations. This is activity drawn across the boundary, not proof the investment barrier was addressed. [givord2013placebased-f1] (Givord et al. (2013))
- qualifies: Gross employment rose in some years. Net job creation is uncertain given displacement, and other work finds no benefit to local job-seekers. [givord2013placebased-f2] (Givord et al. (2013))
- qualifies: Where cluster policy raised innovation (Bavaria), private R&D fell and the cost was high, so additionality is doubtful. [nathan2013agglomeration-f2] (Nathan and Overman (2013))
- qualifies: Place-sensitive policy may still help if it targets specific market failures and urban productivity and costs, rather than trying to build clusters. [nathan2013agglomeration-f4] (Nathan and Overman (2013))
- qualifies: Place-based IRA investment produced no electoral reward or punishment by 2024, so concentrated local benefits did not quickly build a durable political constituency. [miao2026green-f1] (Miao et al. (2026))
- qualifies: Descriptively, county employment and wage growth did not accelerate after IRA-linked investment through 2024. Effects on local labour markets are slow or small in the short run. [miao2026green-f3] (Miao et al. (2026))
- qualifies: Gross local job gains from green ARRA, but recipient places were already growing faster, so the net effect is indistinguishable from zero. Place-based green spending may pick winners rather than create them. [popp2021employment-f1] (Popp et al. (2021))
- qualifies: Green spending raised local employment mainly where green skills already existed. Place-based support works only with prior capability and may widen regional gaps. [popp2021employment-f3] (Popp et al. (2021))
- qualifies: New jobs were mostly low-wage manual jobs and manual wages did not rise, a limit on the quality of local gains. [popp2021employment-f4] (Popp et al. (2021))
- qualifies: Location incentives have small effects, cancel out when jurisdictions compete, and transfer rents to investors. General infrastructure and skills matter more for attracting investment. [gorg2004much-f5] (Gorg and Greenaway (2004))
- qualifies: Planned (queue) responses had not yet become operating capacity; activity signals should not be read as realised investment. [ashenfarb2024placebased-f4] (Ashenfarb (2024))
- qualifies: Place targeting lowers near-term abatement per MWh and raises it only after about 2030 (projection), a trade-off between distributional and environmental objectives. [ashenfarb2024placebased-f5] (Ashenfarb (2024))
- qualifies: Untargeted, fungible state aid in a recession cost about $26,000 per temporary job-year, a low benchmark that targeted place-based subsidies should be compared against (after adjusting for job duration). [chodorowreich2012does-f2] (Chodorow-Reich et al. (2012))
- qualifies: Broad ARRA spending routed through states cost about $125,000 per job (announcements basis) under recession conditions; benchmark for place-routed spending claims. [wilson2012fiscal-f1] (Wilson (2012))
- qualifies: Private-sector job effects of place-routed spending are fragile: insignificant on announcements and sensitive to the instrument set. [wilson2012fiscal-f2] (Wilson (2012))
- qualifies: Cluster members were already larger and more productive; the export premium vanishes with firm controls in two of three tiers, so naive membership comparisons overstate place-based effects. [fontagne2013cluster-f2] (Fontagne et al. (2013))
- qualifies: Selection targeted places that were already strong, which lowers the scope for additional impact. [fontagne2013cluster-f1] (Fontagne et al. (2013))
- qualifies: UK regional grants had only a small effect on plant location (abstract only). [devereux2007firm-f1] (Devereux et al. (2007))
- supports: Permanent coal-closure designations show modestly higher queue entry (project counts, 5 percent level); MW effect only at 10 percent. [ashenfarb2024placebased-f3] (Ashenfarb (2024))

**C11**
- contradicts: Conditional requirements on foreign investors (local content, technology transfer) have not been shown to deliver technology transfer; they are hard to specify and monitor. [gorg2004much-f6] (Gorg and Greenaway (2004))
- contradicts: Tightening domestic-content conditions on components adds fewer jobs at much higher cost per job (modelled). [bombardini2024increasing-f3] (Bombardini et al. (2024))
- qualifies: The 50% cost-share condition was weakened in practice: DOE counted proceeds from a federally funded unit and did not enforce shortfalls. Conditional support depends on the capacity to enforce it. [doeoig2013department-f2] (U.S. Department of Energy Office of Inspector General (2013))
- qualifies: Competitive R&D support still funded firms that would have done the R&D anyway (about 30 percent of recipients). The selection rule, not support per se, determines additionality. [busom2000empirical-f2] (Busom (2000))
- qualifies: Buy American end-product conditions sustain about 100k manufacturing jobs, but at roughly USD 130k welfare cost per job (modelled). [bombardini2024increasing-f2] (Bombardini et al. (2024))
- qualifies: Subsidy tied to volume rather than price, with no competitive discipline, produced little price competition. [dalberg2021gavi-f3] (Dalberg (2021))
- supports: The court recommends gating the investment decision on design maturity and secured financing, a form of conditional, milestone-based support. [ccomptes2025filiere-f5] (Cour des comptes (2025))
- supports: World Bank projects with fiduciary safeguards show no bribery effect and do raise night lights. This is a cross-donor comparison, not a within-programme test. [isaksson2018chinese-f4] (Isaksson and Kotsadam (2018))

**C12**
- qualifies: Capacity can improve after oversight: selection-to-award times lengthened to 7-13 months after earlier GAO criticism, and coordination met 6 of 8 leading practices. [gao2024clean-f3] (U.S. Government Accountability Office (2024))
- qualifies: District-level electoral rewards from IRA investment did not translate into Republican votes against the 2025 repeal, so local benefits alone did not make the policy politically durable. [morton2026electoral-f4] (Morton et al. (2026))
- supports: IRS collects no project-level ITC/PTC data, so a $11.5bn programme cannot be evaluated. Administrative design limits what can be known about additionality. [gao2015electricity-f1] (U.S. Government Accountability Office (2015))
- supports: No agency was given authority to collect data on or evaluate Opportunity Zones, so performance cannot be assessed. [gao2020opportunity-f1] (U.S. Government Accountability Office (2020))
- supports: Outcome data (jobs, housing) are not collected for Opportunity Zones but are collected for NMTC through CDFI's grant-like administration. The administrative channel determines whether a policy can be evaluated. [gao2020opportunity-f3] (U.S. Government Accountability Office (2020))
- supports: Tax expenditures were largely outside performance review: PART covered 607 spending programmes but only two tax expenditures. [gao2005government-f2] (U.S. Government Accountability Office (2005))
- supports: OMB rejected a framework for reviewing tax expenditures. Later GAO reports record it as still unimplemented in 2025. [gao2005government-f3] (U.S. Government Accountability Office (2005))
- supports: Interconnection costs are opaque: they are known only after queue entry, and the data took 400-500 person-hours per region to assemble. Regulators lack the information needed to design cost allocation. [seel2023generator-f5] (Seel et al. (2023))
- supports: Support skewed to politically influential sectors suggests capture limits targeting in practice (abstract only). [pinkovskiy2009growth-f2] (Pinkovskiy (2009))
- supports: Governance reforms were partly made, but the state shareholder could not get EDF to compute returns. Contracting incentives and workforce capacity remain binding constraints. [ccomptes2025filiere-f4] (Cour des comptes (2025))
- supports: Authors caution that discretionary public investment needs public-investor capacity that many governments lack. [deleidi2020neither-f4] (Deleidi et al. (2020))
- supports: A new DOE grants office focused on rapid disbursement had only 2 of 10 project officers certified, and some officers oversaw $100-200m grants. [doeoig2012department-f2] (U.S. Department of Energy Office of Inspector General (2012))
- supports: Weak in-flight cost review led to a breach of the cost-share cap and a duplicate reimbursement. [doeoig2012department-f1] (U.S. Department of Energy Office of Inspector General (2012))
- supports: Grant conditions requiring cyber plans were not enforced because the federal role was limited and staff capacity was thin. [doeoig2012department-f3] (U.S. Department of Energy Office of Inspector General (2012))
- supports: Weak financial review produced $12.3m in questioned costs, including payments for storage units that were never built. [doeoig2013department-f1] (U.S. Department of Energy Office of Inspector General (2013))
- supports: OE and ARPA-E funded overlapping work by one firm without coordinating oversight. [doeoig2013department-f3] (U.S. Department of Energy Office of Inspector General (2013))
- supports: OCED lacked goals covering all its activities and had no process for using performance information in decisions. [gao2024clean-f1] (U.S. Government Accountability Office (2024))
- supports: OCED was well below its target headcount and had no strategic workforce plan while managing about $27bn (abstract-level). [gao2024clean-f2] (U.S. Government Accountability Office (2024))
- supports: Responsibilities scattered across central government, local government and agencies weakened the Tech City design. [nathan2013agglomeration-f3] (Nathan and Overman (2013))
- supports: Agencies pursuing economic and security goals with conflicting instruments shows how institutional coordination constrains policy coherence. [bown2020united-f3] (Bown (2020))
- supports: TRIMs failed partly because they are hard to specify and monitor, an administrative-capacity constraint on conditional designs. [gorg2004much-f6] (Gorg and Greenaway (2004))
- supports: Optimistic public demand forecasts and cumbersome legal structures undermined manufacturer confidence, the lever a demand-pull instrument depends on. [dalberg2021gavi-f5] (Dalberg (2021))

**C13**
- qualifies: Support for large manufacturers is widespread but modest at the median, while the extreme tail is concentrated in China-based heavy industry and semiconductors, which shapes subsidy-race costs. [oecd2025how-f1] (OECD (2025))

**C14**
- qualifies: China's lightly conditioned development finance raised local bribery, a governance cost that a coordinated allied offer with safeguards could avoid. [isaksson2018chinese-f1] (Isaksson and Kotsadam (2018))
- qualifies: Chinese project sites show no detectable local economic gain, which tempers claims about the effectiveness of rival development finance. [isaksson2018chinese-f2] (Isaksson and Kotsadam (2018))
- qualifies: Value-based and count-based subsidy measures rank countries differently, so coordinated subsidy disciplines need a shared measurement basis. [oecd2025how-f2] (OECD (2025))
- qualifies: Export controls between partners (Japan to Korea) triggered substitution and eroded the controlling country's leverage. Coercion among allies undermines interoperability. [bown2020united-f5] (Bown (2020))
- qualifies: Per the abstract only: alternative routes gain value after unilateral controls, implying controls without wider allied alignment may move the frontier away from US-led technology. [liu2026export-f3] (Liu et al. (2026))
- supports: Unilateral US controls were routed around through Taiwanese and Korean fabs, so effectiveness required reach into allied supply chains. [bown2020united-f1] (Bown (2020))
