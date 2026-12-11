# What changed after November 25

USTR's 25 November 2026 determinations in 14 Section 301 structural-excess-capacity investigations, and the tariffs it
proposes, added to the trade-fence package as **proposed policy**: determination -> proposed action -> not in force (comments due
5 January 2027, hearings from 25 January 2027). The observed (August 2026) and current statutory (4 December 2026) regimes, the
blocs, baskets, TRI, postures and audit thresholds are unchanged; all existing outputs reproduce byte for byte. Detail:
TRADE_FENCE_EXPLAINER_CHARTS.md, "What the November 25 USTR action changes"; assumptions: DATA_GAPS.md rows 28-35.

**Core answer.** Both, depending on where you look. In the electro-industrial stack the proposals are another layer on the existing
architecture: they sharpen the China and coercive-supplier fence, carve out the Section 232 goods behind today's allied burden,
add almost nothing for trusted partners and change no Yards & Fences verdict. Across the economy they point to a shift in kind:
market access would depend on a partner's whole industrial-policy model, decided economy by economy, and country identity drives the
new layer (77% of its explained variation, against a third for today's tariffs). But the layer is small outside China, so for now it is
a direction of travel rather than a new system: the tariff structure as a whole stays mostly product-driven.

## Analysis changes

- Built a structured database of the 14 notices: rates, netting rule, alternative and deal rates, exemptions, dates, agreements,
  sources (`ustr_301_excess_capacity_2026-11-25.csv`), one row per economy x rationale, and the third-country Chinese/NME rationale.
- Parsed the 14 annexes into 30,620 HTS provisions (`ustr_301_excess_capacity_hts.csv`), reconciled to every code in each annex:
  a common list of 2,122 provisions, 44-156 extras for seven economies, and China's Annex A (10%) and Annex B (exempt).
- Added three scenarios to the engine (`proposal_base`, `proposal_high`, `proposal_deal`) on top of the Dec 4 regime, with each
  notice's netting (all-in for framework partners, net of existing Section 301 for others, forced-labour only for China), the
  Section 232 carve-out (not for China) and the annex exemptions; AD/CVD and Section 338 unchanged. 10 new QC checks (U1-U10, U12)
  pass, 28/28 in all.
- Recomputed bloc, USTR-status, country, technology, technology x stage and HS6 TRIs, increments and import exposure (`16_*`).
- Re-ran the Yards & Fences audit (4 scenarios x open gates 5/10/15%) and the dollar-weighted mismatch (`05_ustr_*`, `06_ustr_*`).
- Extended the TRI regression to the Dec 4 level, the proposal level and the proposal increment (`regression/ustr_*`, script 17).
- Added a USTR vs Yards & Fences design table (`ustr_vs_yards_fences_design.csv`) and the event to the timeline and snapshot.

## Charts that must change

| Chart | Change |
|---|---|
| 00a what America trades, 00b rewiring, 00d world exports, 00e distortive policies | unchanged |
| 00c policy timeline | data update (25 Nov event, hollow "proposed" marker; Datawrapper status column) |
| 01 fence rising | data update (hollow proposal diamonds and a Dec 4 tick; Datawrapper now a dot plot) |
| 02 tariff map | unchanged; **new companion 4b `02b_ustr_proposal_delta`** (delta heatmap, preferred) and appendix `02c` (level map) |
| 03 who gets through the gate | unchanged; **new companion `03b_ustr_partner_gate`** (better sidebar than chart 3 for the proposal story) |
| 04 multi-tool fence | annotation only |
| 05 audit, 05b verdict summary, 05c-05e lenses | unchanged (no verdict changes); new compact companion `05f_ustr_verdict_shift` |
| 06 dollar-weighted | unchanged; comparison `06b` kept in the appendix (no material difference) |
| 07 why allies pay | data update (proposal scenario added; title unchanged: +0.0-0.3 points in its six cells) |
| 08 trade response, 09 stated objectives | unchanged (third-country rationale table supports chart 8's text) |
| 10a-10d regression | unchanged; new REPORT section 8; a variance-share companion chart (A/B/C) is recommended but not built |

## Strongest new findings

1. **The new layer is country-driven, but small and China-heavy.** Today product explains two-thirds of the explained tariff
   variation (Shapley 67% product, 33% supplier); the proposal's increment is 77% supplier (within products 61%), and the USTR
   designation explains about half of that country effect. But the increment averages +1.25 points, a China indicator alone explains
   42% of it, and without China it splits 58% product / 42% supplier; the proposal level as a whole stays 54% product.
2. **The proposals widen the China/trusted gap and barely touch allies' clean-energy trade.** China 28.4% -> 40.8%, trusted
   14.0% -> 14.5% on all goods; in the electro-industrial basket trusted partners gain 0.1 points and $11.8bn of $338bn (3.5%) of
   their imports would newly face a duty, against China's +10.9.
3. **No Yards & Fences verdict changes and no dollar share moves** at the 5% line (12 aligned, 17 tax trusted partners, 16 above, 1
   below); the allied burden comes from Section 232, which the proposals leave alone. The high case would close the one missing
   Secure fence (EV refining).
4. **The gate is drawn by economy, not by relationship:** 60% of trusted-partner imports come from targeted economies (the EU,
   Japan, Korea), 37% of nonaligned, 93% of coercive; Canada, the UK, Mexico, Australia and Israel face nothing.
5. **The exemption design is more disciplined than today's stacking but product-generic:** 65% of target-economy imports are
   exempt (46% annex, 19% Section 232), yet polysilicon derivatives are not, and the criteria never distinguish who supplies a good.

## Substack implications

1. Every reference to the 25 November action must say "proposed" and separate determination, proposed action and tariffs in
   force; never fold the proposal into "today's" numbers.
2. Keep "the US raised the fence against China, and sharply raised the floor under its allies" as the historical (2024 -> August
   2026) claim, but do not extend it to the proposal: the next step mainly raises the China and coercive-supplier fence (+12.4 and
   +12.7 points), not the allied floor (+0.6).
3. "Section 232 metals duties drive the allied burden in clean-energy equipment" is reinforced, not weakened: the proposals carve
   those goods out, so the burden is unchanged.
4. "Product, not partner, explains US tariffs" remains true, including under the proposals as a whole (54/46), but add the
   forward-looking contrast: the new layer itself is driven by country identity (77%, much of it China). Avoid "the proposal makes
   country the main driver of US tariffs"; say "of the new tariffs".
5. Do not suggest the proposals fix (or worsen) the misalignment with Yards & Fences in the electro-industrial stack: the audit is
   unchanged. The sharper claim is about architecture: an economy-level excess-capacity test does not reproduce a technology x
   stage x relationship gate.
6. Use the partner-gate sidebar (03b) for the "doesn't map onto China vs trusted" point: the EU, Japan and Korea are targeted,
   Canada, the UK and Mexico are not.
7. Credit USTR's exemption criteria (raw materials, supply disruption, no stacking on Section 232) as a framework, and note where it
   diverges (solar wafers, cells and modules not exempt; criteria blind to the supplier).
8. "Allies are merely caught" now needs a qualifier economy-wide: the EU, Japan and Korea would be deliberately targeted, though in
   this stack the effect is small.

## Remaining uncertainties before publication

- **Proposed, "up to" rates:** final rates may be lower; the base case uses the ceilings. India, Singapore and Vietnam's lower deal
  rates (17, 10, 20%) are a separate sensitivity; the high case is an upper bound (China's 40% read as applying to all goods).
- **Netting interpretation:** "net of MFN" read as the applied rate (KORUS preferences included); existing Section 301 taken from the
  engine on the basket and from the forced-labour rule elsewhere; China's Annex A read as net of the forced-labour duty.
- **HTS interpretation:** Section 232 carve-out mapped by category (semiconductors, heavy vehicles and all pharmaceuticals included as
  an upper bound); "Ex", "Aircraft" and "Pharma" scope limits treated as wholly exempt; polysilicon derivatives not exempt.
- **5 January comments and 25 January hearings** may change rates, annexes and the effective date (none is given).
- **Pending agreements:** India, Singapore and Vietnam's rates hinge on agreements; framework partners' rates on their commitments.
- **Pre-publication notices:** Federal Register citations are pending; the forced-labour duty these rates net against is itself a
  2026 action.
- **Datawrapper:** the four new drafts (w4VlG, pic5G, s9MGs, SdlHy) and the updated ones (L688W, xNeBV, RExwJ) have not been
  checked visually in the app (the API token cannot read charts back).
