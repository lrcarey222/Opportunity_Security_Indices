# Method questions raised by the expert-review memos

Producing the eleven memos surfaced method issues in two places: the writers' reports and the cross-memo review.
This sheet turns each issue into a decision for you. Every question gives:
- the issue and the evidence;
- the memos it affects;
- the options;
- my recommendation;
- what acting on it would cost.

Answer on the *Your answer* line: a letter is enough, plus any condition.

Where an item already sits on the NEIS decision sheet of 16 December (`docs/EXPLORER_HANDBOOK_UPDATES_2026-12-16.md`,
section d), the sheet code is given and the question only asks whether its default still stands.

**Priority.** **P1** means a decision is needed before the memos go out. **P2** can be handled by disclosure now and
fixed in the Explorer afterwards.

**Costs.** "Memo-only" means edits to memo sources and a re-render (minutes). "Rerun" means changing the Explorer
pipeline and re-exporting: scripts 26 → 27 → 91 and the bundles, then re-approving the golden cases and re-rendering
the memos. A rerun is typically a day or more of work, and it moves choices while review round 1 is open.

---

## A. Approach

### Q1. Fix first, or send with disclosures? (P1)
Every issue below is disclosed in the memos' "Limits" paragraphs. None blocks sending on accuracy grounds once the
memos stop quoting the suspect values (Q20 and Q21). Fixing the classification issues (Section B) would move choices
that the memos quote, and that review round 1 reviewers already see on the Explorer.

- **(a)** Send now with the disclosures. Treat the experts' answers as evidence for the fixes, and apply them in
  one Explorer rerun after the review.
- **(b)** Fix the P1 classification issues first, rerun the Explorer, regenerate the memos, then send.
- **(c)** Mixed: fix only the issues that are cheap or memo-only before sending (Q20, Q21, Q22), and leave the
  rest to (a).

**Recommendation: (c).** The experts are the best test of the contested rules: Q2, Q3 and Q5 are exactly what the
reviewers were picked for. Changing those rules first would also mean the memos no longer match the round-1 Explorer.

*Your answer:*

---

## B. Classification rules (each would move choices)

### Q2. Should control-software layers be Small yard for every ally? (P1 to decide, P2 to implement)
**Issue.** Grid-control software, inverter firmware, smart-meter head-ends, connected-vehicle telematics and reactor
controls are Secure (Small yard) only where at least 25% of the carrying hardware comes from coercive suppliers. So
they read Small for Japan, South Korea and India, but Watch (Large yard) for the United States and Germany. This was
your decision on 2026-10-30, a documented departure from the Yards & Fences paper, which places these layers Small
everywhere (`docs/strategic_position.md`, "Control layers are Small only where…").

**Raised by.** The S02, S04 and S06 writers and the cross-memo review. S04 calls it "the most contestable rule in the
sector", and S04's reviewer question asks exactly this.

**Affects.** S02, S04, S06, C01 and C02. In S04, C01 and C02 the US and German grid-control calls are Large.

**Options.**
- **(a)** Keep the rule. Disclose it, and let the S04 experts weigh in.
- **(b)** Make control layers Small for every economy that deploys the equipment, as in the paper.
- **(c)** Keep the hardware test, but lower the threshold or add a vendor-access test (remote update and access by
  an untrusted vendor, whatever the hardware share).

**Recommendation:** (a) for this round, then decide between (b) and (c) on the expert answers. If you already lean
toward (b), say so: it is a contained rerun that affects layers only.

*Your answer:*

### Q3. Polysilicon reads Watch for all 59 core members and partners. Is the large-yard case reading the wrong basis? (P1)
**Issue.** Polysilicon refining is a "Large yard with a capability floor". The US cell (`c.USA.solar.refining`)
lists 6 of 8 commodity signals, one of which is "diversified world supply". But China holds 97% of operating
polysilicon capacity (Clean Investment Monitor, 2025). It holds only 9.3% of world exports in the step's trade
basket. The "diversified" signal appears to read trade or a basket that misses where polysilicon is made. The other
signals (standardized, substitutable, quick to qualify) are also debatable for solar-grade polysilicon.

**Raised by.** The S06 writer, who flags it as "the call most in need of review", and the cross-memo review.

**Affects.** S06, C01, C03, C04 and C05: polysilicon is Watch everywhere.

**Options.**
- **(a)** Keep the call and disclose it.
- **(b)** Make the "diversified world supply" signal read capacity (or the supply-control measure) wherever a
  capacity series exists. That would most likely remove polysilicon from the large-yard case.
- **(c)** Leave the rule general, and curate polysilicon's node attributes (diversification: no; quick to qualify:
  no) with a cited reason.

**Recommendation:** (b). The signal should measure where supply sits, and capacity is the better evidence wherever
the Explorer has it. Check which other large-yard cases flip before adopting it.

*Your answer:*

### Q4. Catch Up on a Competitive Position of 0 (P2)
**Issue.** Rare-earth and wind materials refining reads Catch Up for many economies on a position of 0, supported
only by adjacent steps. South Korea's export position there is also inflated by HS 2812.90 (see Q9). The memos now
caveat these calls, but readers will still question a Catch Up from zero.

**Affects.** S03, C01, C04 and C05.

**Options.**
- **(a)** Keep the rule, with the caveat.
- **(b)** Require a measured position in the step itself above a floor (for example 10) before an adjacent-step
  anchor can corroborate it.
- **(c)** Allow adjacent-step-only cases, but label them "Catch Up (leap)" as a distinct, lower-confidence reading.

**Recommendation:** (b). It is the least ambiguous rule, and the affected calls would become Partner, which is what
the evidence supports.

*Your answer:*

### Q5. The same layer gets different yards in different technologies (P2)
**Issue.** For the United States, sintered NdFeB magnets read Secure (Small) in EV drivetrain components but
Preserve (Medium) in wind components. Rare-earth separation reads Secure in the EV refining step but Catch Up in wind
materials refining. The physical capability is the same.

**Affects.** S02, S03 and C01.

**Options.**
- **(a)** Accept it: the steps differ in need and supply structure.
- **(b)** Classify a shared layer once per economy and carry the result into every technology that uses it.
- **(c)** Keep separate calls, but have the memos and pages show the stricter one as the layer's yard.

**Recommendation:** (b). A capability's fence should not depend on which product it ends up in.

*Your answer:*

### Q6. One trust screen, or the reporter's own? (P2)
**Issue.** Each economy's trusted share uses its own trust screen. India's screen treats supply differently from
South Korea's: trusted producers hold 90% of world oil supply on India's screen against 29% on South Korea's. So
India's oil and gas read Watch even though Russia supplies 38% of its crude imports. India's rare-earth refining
partner list also named Myanmar.

**Affects.** C05, and any comparison across countries.

**Options.**
- **(a)** Keep reporter-specific trust, and disclose it.
- **(b)** Use the one 64-economy trusted network for every reporter's supply shares and partner lists. This
  matches the AIB model and the 2026-11-23 rule that roles are for trusted countries only.
- **(c)** Keep reporter-specific trust for partners only, and use the 64 for the shares that decide Secure.

**Recommendation:** (b). It makes country memos comparable, and it removes untrusted partners from recommendations.

*Your answer:*

---

## C. Measures and trade baskets

### Q7. Which measure leads when the measures disagree on a step's supply? (P1 for wording; P2 for the fix)
**Issue.** Several measures disagree on the same step:
- **Extraction:** on the supply-control measure China holds about 80% and the trusted network 0%, while trade and
  production data show mostly trusted supply.
- **The division table:** its world-share fields (`allied_world_share`, `coercive_world_share`, sometimes
  `leader_share`) do not match the steps' own shares. For example, Batteries Extraction shows 0% trusted next to a
  48% Australian leader. The memos avoid these fields.
- **Rare-earth and battery-metal refining:** it shares one supply-control measure with battery materials refining,
  so the two steps show identical shares.

**Affects.** S01, S03, C01, C03 and C04.

**Options.**
- **(a)** Have the memos and pages always name the measure. Treat the supply-control measure as the security
  reading and production or capacity as the industry reading.
- **(b)** Also fix or retire the division table's world-share fields in the next export.
- **(c)** Also investigate why extraction reads 0% trusted on the control measure. It may be an ownership
  attribution of mines to Chinese parents that overrides location, or a bug.

**Recommendation:** (a) now, and (b) plus (c) in the next rerun. (c) matters most: it could be a real finding about
mine ownership, or a defect.

*Your answer:*

### Q8. HS 850790 battery parts (sheet S05). Does the default still stand? (P2)
The basket underpins the US Battery Components Preserve call. The sheet's default is to keep it with a caveat for
round 1, and to propose dropping or down-weighting it for round 2.

- **(a)** Keep the default.
- **(b)** Drop or down-weight it now.
- **(c)** Replace the components export signal with cathode, anode and cell capacity.

**Recommendation:** (a). The memos now lead with the US export share and the Competitive Position, with the
caveat.

*Your answer:*

### Q9. HS 2812.90, mostly nitrogen trifluoride (sheet S11). Bring forward? (P2)
The code sits in the Solar, Wind and Grid Refining baskets and inflates South Korea's refining exports. The sheet's
default is (b), to drop it from those baskets at the next basket rebuild.

- **(a)** Keep the default.
- **(b)** Bring it forward into the next rerun, whatever else that rerun includes.
- **(c)** Move it to a semiconductor and industrial-gases basket.

**Recommendation:** (b). It is a known defect with a clear fix.

*Your answer:*

### Q10. Chip codes in the solar wafers and cells step (new) (P2)
**Issue.** The step's basket includes HS 3818 (doped wafers, mostly semiconductor) and HS 8486 (chip-making
machinery). Japan shows a 12% world export share with almost no solar wafer capacity. The recorded "over
prioritized" policy reading for Japan probably reflects chip policy.

**Affects.** S06, C03 and C04.

**Options.**
- **(a)** Disclose only.
- **(b)** Remove HS 8486 and split HS 3818 by a solar share, or drop it.
- **(c)** Read Competitive Position at this step from capacity, which exists for wafers and cells, rather than
  from trade.

**Recommendation:** (c) where capacity exists, plus (b) for the trade signal.

*Your answer:*

### Q11. Other baskets broader than their technology (P2)
**Issue.** Three steps:
- EV assembly includes non-plug-in hybrids (HS 870340) and general converters and switchboards.
- Rare-earth refining trade is led by Myanmar concentrates (HS 2846.90, read at the refining step).
- The transformers step spans switchgear, cables and parts.

**Options.**
- **(a)** Disclose only.
- **(b)** Basket clean-up for these three in the next rebuild.
- **(c)** A general basket audit: the share of each step's trade value in codes that are mostly outside the
  technology. Publish it as a basket-purity indicator.

**Recommendation:** (b) now, and (c) as a standing QC check. The review keeps finding these one at a time.

*Your answer:*

### Q12. Which cell-capacity basis do the memos headline? (P1, memo-only)
**Issue.** South Korea holds 4.7% of world cell supply on the Explorer's supply measure, but plants located in
Korea hold 1.1% of operating capacity (0.8% on announced projects). The United States shows 4.6% against 6.4%. The
memos now give both. Should one lead?

- **(a)** Lead with operating capacity by plant location (Clean Investment Monitor), and add the supply measure as
  a cross-check.
- **(b)** Lead with the supply measure, which the choices use.
- **(c)** Keep giving both, as now.

**Recommendation:** (c) for this round, since the difference is itself informative. Long term, ownership-based
capacity (Q17) is the figure experts want.

*Your answer:*

---

## D. Model scope

### Q13. Add a Russia-removal shock to the AIB model? (P2)
**Issue.** The shock test removes Chinese supply only. For enrichment and conversion, Russia is the supplier of
concern: 22% of world supply on the control measure and 44% of South Korea's imports. The test shows 0% loss there.

**Affects.** S05 and C04, and parts of C05 (crude oil).

**Options.**
- **(a)** Disclose only.
- **(b)** Add a Russia shock (and "China plus Russia") as scenarios in the next AIB run.
- **(c)** Generalize the shock to a configurable set of coercive suppliers.

**Recommendation:** (b). It is a scenario addition, not a rule change.

*Your answer:*

### Q14. Nuclear evidence: add plant capacity for conversion and enrichment? (P2)
**Issue.** Conversion and enrichment positions are read from trade in uranium compounds. Nuclear need is capped at
the floor for several economies, and the Explorer has no reactor-design or HALEU-demand inventory.

**Affects.** S05, C01, C03 and C04.

**Options.**
- **(a)** Disclose only.
- **(b)** Add a curated, sourced table of conversion and enrichment capacity by plant and owner (public company
  and agency figures). Use it for position and supply structure at this step.
- **(c)** (b), plus a HALEU demand layer from published scenarios.

**Recommendation:** (b). This is a small, high-value curation task. Choose a licence-safe source before starting.

*Your answer:*

### Q15. Policy measure scope (sheet I04 and P01) (P2)
**Issue.** The policy measure ranks steps within one economy, so it cannot compare effort across countries. It omits
stockpiles and long-term contracts (the main fuel-security tools) and EU-level policy. The 103 Institutional Atlas
corrections to US mappings (I04) are not applied, and program status is not mapped to durability (P01). Sheet
defaults: I04 (b), NEIS triage in batches; P01 (b), in IPS records 0.10.x.

- **(a)** Keep the sheet defaults, and disclose the scope.
- **(b)** Also add a cross-country level, using the Policy Strength module, beside the within-economy rank in the
  memos.
- **(c)** Also record stockpile and contract instruments, and EU-level measures.

**Recommendation:** (a) and (b). (c) is a larger data task. Say whether NEIS wants it this cycle.

*Your answer:*

---

## E. Data gaps

### Q16. Production costs (P2, the experts' likely first question)
**Issue.** The Explorer has no comparable cost series for cells, materials, modules, magnets, grid equipment or
enrichment. The cost-premium test uses ETP 2024 relative costs (sheet S04, whose default is to keep them for round
1, then decide on the ETP 2026 Figure 7.19 data file or tariff-inclusive price premiums).

- **(a)** Keep the gap disclosed.
- **(b)** Obtain the ETP 2026 Figure 7.19 data file (CC BY 4.0) and use it for the cost premium and as memo facts.
- **(c)** (b), plus a curated table of published cost ranges by step and region. Licensed sources such as BNEF
  would stay out of committed code.

**Recommendation:** (b). It is open-licensed and already planned.

*Your answer:*

### Q17. Ownership of capacity (P2)
**Issue.** The supply-control measure re-attributes capacity to majority owners only where a curated register has
sourced entries, mainly battery cells in foreign-built hosts. Korean and Japanese plants abroad, Chinese-invested
Indonesian nickel, and mine and refinery ownership are therefore only partly visible. This is the largest gap for
S01, S03, C03 and C04.

- **(a)** Disclose only.
- **(b)** Extend the register to refining (nickel, lithium, cobalt, graphite, rare earths) and to Korean and
  Japanese overseas cell plants. Then expose owner-based capacity shares as memo facts.
- **(c)** License a plant-level database.

**Recommendation:** (b) for the nodes the memos rely on. (c) only if the budget allows. The repository is public,
so licensed rows would need the restricted-folder treatment.

*Your answer:*

### Q18. Plant capacity for steps read only from trade (P2)
**Issue.** The Explorer has no capacity series for rare-earth separation, magnets, transformers or grid equipment
(enrichment is Q14). These steps are read from HS baskets, with no lead-time or backlog data for grid equipment.

- **(a)** Disclose only.
- **(b)** Curate capacity for magnets and separation (S02 and S03 need these most).
- **(c)** (b), plus transformer capacity and lead times (S04).

**Recommendation:** (b). Then decide (c) after the S04 reviewers comment.

*Your answer:*

---

## F. Suspect values and smaller items

### Q19. Two "suspect" share matches look like coincidences. Restore them to the memos? (P1, memo-only)
**Correction to the cross-memo review.** Two share pairs were flagged as likely errors:
- the US share of world battery-component supply equals China's share of US component imports (both 0.301);
- Japan and South Korea have identical China import shares (0.766).

A check across all 3,874 country cells finds the home-share and China-share match in only 2 cells. That is about
what chance predicts at three-decimal rounding. Japan and South Korea's identical share is likewise plausible, since
both buy separators from the same Chinese suppliers. The memos currently avoid these values, and S01, C01 and C04
carry a data-error caveat.

- **(a)** Keep the values out of the memos, and drop the "data error" caveat (it is probably wrong).
- **(b)** Restore the values, with the HS 850790 caveat only (Q8).
- **(c)** Trace them in the pipeline first.

**Recommendation:** (a) for the US share, because HS 850790 still makes it a weak headline. (b) for the
Japan/Korea import shares.

*Your answer:*

### Q20. Mexico solar deployment investment (P1 to keep excluded; P2 to trace)
**Issue.** The Sector page shows Mexico's solar deployment investment rising from US$9.4 billion (2021) to US$23.1
billion (2024) and US$40.6 billion (2025). That is above Spain's and Brazil's and close to the United States'
US$53.7 billion. It looks like a Clean Investment Monitor mapping problem, for example a regional total assigned
to Mexico. S06 no longer uses it.

- **(a)** Keep it excluded, and check the raw CIM file and our mapping.
- **(b)** Also add a QC check that flags any economy whose deployment investment exceeds a plausible share of its
  capacity additions.

**Recommendation:** (a) and (b).

*Your answer:*

### Q21. Confirm the remaining sheet defaults (P2)
**Manganese demand (S07).** Default: keep the IEA base year, documented as a year choice. The memos avoid building
on it.

**FORGE and the agreements crosswalk (I01/I02).** Default: build the crosswalk now; credit FORGE only once a primary
source is found.

**Electrolyser shares (sheet item 9).** Default: keep the ETP "Europe" share filed as the EU, with a note. The
United States is counted as the only allied holder.

**USGS mine fill (S13).** Default: extend the fill to every economy where USGS reports output and the EI data give
zero.

- **(a)** Keep all four defaults.
- **(b)** Change one or more of them: name which.

**Recommendation:** (a).

*Your answer:*

### Q22. Investment series the source does not split (P1, memo-only)
**Issue.** The Clean Investment Monitor gives identical figures for battery cells and components, and for EV
assembly and components. The battery-chemicals processing series is split between the Batteries and EV refining
steps by demand share, and contains no rare-earth separation. The memos now describe these correctly.

- **(a)** Keep the series as they are, and always name what they cover.
- **(b)** Show each such series once, at the step it belongs to, on the Sector page and in the memos.

**Recommendation:** (b) in the next Sector export. It stops the same dollars appearing at two steps.

*Your answer:*

---

## Summary of recommendations

| Before sending (memo-only, minutes) | Next Explorer rerun | Curation or data tasks |
|---|---|---|
| Q1 (c), Q12 (c), Q19, Q20 exclusion, Q22 wording | Q3 polysilicon signal; Q4 anchor floor; Q5 shared layers; Q6 one trust network; Q7 division fields and extraction check; Q9 HS 2812.90; Q10 and Q11 baskets; Q13 Russia shock; Q20 QC check; Q22 de-duplication | Q14 enrichment capacity; Q16 ETP 2026 costs; Q17 ownership register; Q18 magnets and separation capacity |
| | Decide after the experts reply: Q2 control layers; Q8 HS 850790; Q15 cross-country policy level | |
