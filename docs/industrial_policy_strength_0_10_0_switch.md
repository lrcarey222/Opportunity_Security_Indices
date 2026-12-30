# Industrial Policy Strength: the published sets move to methodology 0.10.0 (2026-12-28; draft for NEIS review)

All 19 country sets on the dashboard now use methodology 0.10.0. They used 0.9.0 before. The project lead chose the switch on
28 December 2026. The method is still a draft: the questions in `industrial_policy_strength_0_10_0_review.md` are open.

Only the method changes. Every record, stage tag, maturity call, competitive position and need is the same in both versions, and
so is support intensity. The records include the Canadian corrections of 28 December (#475).

## What the new method does

- **Maturity no longer scores a policy.** It helps decide which barriers matter in a cell instead.
- **Stacking earns nothing.** Each barrier counts only its best policy. A mix of policies gains only by covering different
  barriers.
- **Delivery has six parts:** administrative capacity, political durability, conditions tied to performance, additionality,
  evaluation and exit, and enforcement.

## Effect on country scores

Mean policy strength over 66 cells, 0 to 100. No country moves more than one place.

| Country | 0.9.0 | 0.10.0 | Rank |
|---|---|---|---|
| United States | 30.8 | 29.4 | 1 |
| Canada | 19.5 | 19.9 | 2 |
| France | 18.2 | 17.8 | 3 |
| India | 16.8 | 17.0 | 4 |
| Japan | 15.0 | 16.3 | 6 -> 5 |
| Germany | 15.4 | 15.5 | 5 -> 6 |
| Italy | 13.1 | 14.2 | 8 -> 7 |
| Korea | 13.5 | 13.6 | 7 -> 8 |
| Brazil | 12.1 | 12.8 | 9 |
| China | 10.8 | 12.2 | 11 -> 10 |
| United Kingdom | 11.0 | 10.8 | 10 -> 11 |
| Australia | 10.0 | 9.6 | 12 |
| Türkiye | 8.3 | 9.0 | 13 |
| Russia | 7.5 | 7.6 | 14 |
| Mexico | 6.3 | 7.2 | 15 |
| South Africa | 5.2 | 6.4 | 16 |
| Indonesia | 4.6 | 5.4 | 18 -> 17 |
| Saudi Arabia | 5.0 | 5.1 | 17 -> 18 |
| Argentina | 3.5 | 4.2 | 19 |

These are the scores at the switch. Record corrections on 29 December then moved Germany to 15.4 and France to 18.0, with no change of
rank (`industrial_policy_strength_deu_fra_corrections.md`).

## Effect on cells

Of 672 cells with records, 147 move by 5 points or more, and 8 of those by 20 or more.

- **Largest falls:** Gas Recovery in Germany, France and Italy (41 -> 18) and the United Kingdom (33 -> 17). In the United States,
  Wind Components falls 66 -> 52 and Electric Vehicles Extraction 70 -> 56.
- **Largest rises:** Batteries Recovery in South Africa (0 -> 25), Geothermal Deployment in Mexico (42 -> 66) and Electric Grid
  Extraction in Germany, France and Italy (0 -> 24).

The competitiveness class changes in 19 cells:

| Change | Cells |
|---|---|
| Needed but missing -> partly met | Canada Gas Assembly; France Nuclear Components; India Batteries Assembly; Korea Electric Grid Components; Türkiye Wind Assembly |
| Partly met -> needed but missing | United States Electric Vehicles Assembly; France Wind Components; United Kingdom Electric Vehicles Assembly |
| Met -> partly met | United States Wind Components |
| Not needed -> beyond need | China Electric Grid Refining; Italy Oil Refining; Japan Green Hydrogen Components |
| Beyond need -> not needed | France and Italy Solar Components; Japan Green Hydrogen Assembly |
| Not needed -> security-led | Japan Electric Vehicles Refining and Wind Refining; Korea Electric Vehicles Refining |
| Security-led -> not needed | France Batteries Extraction |

The support label changes in 31 cells: 20 from weak fit to matched, 11 the other way.

## What was rebuilt, and what was not

- **Rebuilt:** the 19 policy files, their index, the policy module and the Country and Sector policy sections. The pages that explain
  the scoring now describe the new rules.
- **Not rebuilt:** the country briefs, the posture data and the Country page's measure lists. They stay on the December files until
  review round 1 closes. A brief can therefore quote an older policy score than the page beside it.
- **Older documents** keep their 0.9.0 figures, including the December decision sheets, the Year in Review charts, and the correction
  notes for the EU, US batteries and Canada. The draft battery note says that the public dashboard uses 0.9.0. That stays true
  until the public site is published again.
- **Reported but not yet shown:** 0.10.0 also reports conflicts between policies, gateway requirements, effects on partner countries
  and the strength of the evidence. These are in the build outputs, not on the dashboard.

## How to rebuild

Run `scripts/44_build_industrial_policy_strength.R --set <set>` for each set with `OPSI_IPS_NEED_TABLE` pointing at the strategic
need table, one set at a time or in separate copies, because the sets share one index file. Then run
`scripts/46_build_policy_module.R`. To go back to 0.9.0, revert this change; the 0.9.0 code is at commit 31a37f63.

## Open for NEIS

- Accept or change the 0.10.0 rules: 15 on which barriers bind, 8 on conflicts between policies and 7 on gateway requirements.
- Decide whether the instrument-by-stage table should still score. It causes the falls in Gas Recovery.
