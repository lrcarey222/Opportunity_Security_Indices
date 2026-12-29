# Output L: do US auto capabilities reach other industries?

Results of the tests fixed in `docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md` before any result was computed. Written by `scripts/capability_space/diag_spillover_report.R`; every test result comes from the `L*.csv` files in this folder. The tests describe patterns. They do not show what caused them.

Labels and verdicts follow the plan's rules and have not changed. Points marked "after seeing results" come from checks chosen once the results were known, most of them suggested by two reviews. They qualify the labels but cannot reset them.

## 1. The answers

**Do auto capabilities carry over to batteries, storage, robotics or defense? Mixed or unsettled for all four.**

- One of the two main tests supports the claim for batteries and defense. US auto inventors were 1.8 and 1.7 times as likely as inventors from seven comparison industries to start patenting there. The other test, on firms, can't tell for any target. For grid storage and robotics, both tests can't tell.
- **The excess depends on who autos are compared with** (after seeing results). Auto inventors move to batteries and defense more often than computing, chemicals and medical inventors. They move no more often than other hardware inventors (metalworking, aerospace, electrical equipment and semiconductors): the ratios are 0.91 and 0.98.
- **The battery result is not evidence of carry-over to another industry** (after seeing results). About half of the battery movers (50%) appear only on battery patents held by carmakers or large auto suppliers. Without carmaker-held patents the excess disappears: 1.03 (0.78 to 1.36).
- Moves are rare. In five years, 0.9 of every 100 auto inventors started patenting in batteries and 0.5 in defense, counting those who kept patenting and had no earlier patent in the field.
- "Defense" here means patents on weapons, ammunition, armour and naval vessels. It includes civilian firearms and sporting weapons, and leaves out defense electronics and aircraft.

**Does auto R&D keep other US industries competitive? The claim is not supported. Its label under the plan is mixed or unsettled.**

- The plan made use of auto knowledge by other fields a necessary condition for this claim. It was not met. Other US fields cite US auto patents about half as often as patents from the comparison industries (ratio 0.54), or about two-thirds as often when the seven industries count equally (0.63).
- The label stays "mixed or unsettled" only because the second main test, on the 2008-09 collapse, could not be run as a test. US auto patenting barely fell relative to foreign auto patenting (0.4%).
- The supporting productivity test is too weak to add anything.

## 2. Verdict table

How the plan reads a result:

- **Supports**: ratio at least 1.25; 95% interval above 1; reaches 1.25 in three of four windows (A1, A2) or two of three cohorts (B1); autos in the top three of eight; clearly smaller ratios for pharmaceuticals and food.
- **Counts against**: the whole interval is below 1.
- **No difference from other industries**: the interval includes 1 and rules out 1.25.
- **Can't tell**: anything else, including failed checks.

Carry-over to a target is supported only if both main tests support it, and contradicted only if both count against it. The R&D claim is supported only if both of its main tests support it.

| Claim | First main test | Second main test | Verdict |
|---|---|---|---|
| Carry-over to batteries | Supports | Can't tell | **Mixed or unsettled** |
| Carry-over to grid storage | Can't tell | Can't tell | **Mixed or unsettled** |
| Carry-over to robotics | Can't tell | Can't tell | **Mixed or unsettled** |
| Carry-over to defense | Supports | Can't tell | **Mixed or unsettled** |
| R&D spillover | Counts against | Uninformative | **Mixed or unsettled** |

A ratio of 1 means no difference from the comparison industries, except in B2 (percent change; 0 = none). The adjusted intervals allow for testing four targets at once (Holm). A2 ratios can be negative because they are 1 plus a change divided by a small average rate.

| Claim or target | Test | Ratio (95% interval) | Interval adjusted for four targets | Auto cases | Label | Main reason |
|---|---|---|---|---|---|---|
| Batteries | A1 inventors | 1.77 (1.41 to 2.22) | 1.33 to 2.37 | 320 of 2,871 | **Supports** | Meets every condition: ratio at least 1.25, interval above 1, holds in 3 of 4, 3rd of 8, unrelated fields clearly smaller |
| Batteries | A2 firms | 2.29 (-0.06 to 4.63) | -0.70 to 5.27 | 2 of 131 | **Can't tell** | Interval includes 1; reaches 1.25 in 2 of 4 windows (3 needed); food not clearly smaller |
| Grid storage | A1 inventors | 1.03 (0.69 to 1.54) | 0.65 to 1.64 | 32 of 461 | **Can't tell** | Ratio under 1.25; interval includes 1; reaches 1.25 in 2 of 4 windows (3 needed); food not clearly smaller |
| Grid storage | A2 firms | 2.00 (-6.30 to 10.30) | -7.50 to 11.49 | 1 of 32 | **Can't tell** | Interval includes 1; reaches 1.25 in 0 of 4 windows (3 needed); pharmaceuticals not clearly smaller; food not clearly smaller |
| Robotics | A1 inventors | 0.99 (0.72 to 1.36) | 0.72 to 1.36 | 121 of 1,882 | **Can't tell** | Ratio under 1.25; interval includes 1; reaches 1.25 in 1 of 4 windows (3 needed); autos rank 7th of 8 |
| Robotics | A2 firms | 0.68 (-2.39 to 3.75) | -2.39 to 3.75 | 3 of 101 | **Can't tell** | Ratio under 1.25; interval includes 1; reaches 1.25 in 2 of 4 windows (3 needed); autos rank 4th of 8; food not clearly smaller |
| Defense | A1 inventors | 1.66 (1.33 to 2.07) | 1.27 to 2.18 | 171 of 1,467 | **Supports** | Meets every condition: ratio at least 1.25, interval above 1, holds in 4 of 4, 3rd of 8, unrelated fields clearly smaller |
| Defense | A2 firms | -1.05 (-6.11 to 4.01) | -7.24 to 5.13 | 0 of 53 | **Can't tell** | Ratio under 1.25; interval includes 1; reaches 1.25 in 0 of 4 windows (3 needed); autos rank 4th of 8; pharmaceuticals not clearly smaller; food not clearly smaller |
| R&D spillover | B1 use of auto knowledge | 0.54 (0.45 to 0.64) |  | 39,132 of 497,126 | **Counts against** | The whole interval is below 1 |
| R&D spillover | B2 the 2008-09 collapse | +3.7% (+0.1% to +7.5%) |  | 618 CPC subclasses | **Uninformative** | First stage failed: US auto applications fell 12.0% against US comparison fields but only 0.4% against foreign autos (10% needed on both) |

"Auto cases" are auto inventors who moved (A1), entries by firms with more than half of their patents in autos (A2), or US auto patents (B1), out of all such cases in the eight industries. Every condition, and the versions with vehicle patents included, is in `L0_verdicts.csv`. The two supporting tests (A3, B3) are in the appendix.

**Small counts:** all of A2 (2 batteries, 1 grid storage, 3 robotics and 0 defense entries by auto firms), A1 for grid storage (32 auto movers), and all of A3 (6 to electrical equipment, 14 to aerospace and 27 to machinery).

## 3. The tests

### A1. Inventors (main test)

**Compared:** US inventors with more patents in autos than in any of the seven comparison industries, against inventors placed in those industries the same way. The question is how many get a first patent in the target field in the next five years, among inventors who keep patenting.

- **"Auto inventor" is a loose term.** Patents outside the eight industries are ignored when inventors are placed. Of the auto inventors at risk of a first battery patent, 26% had under half of their patents in autos and 52% had a single auto patent. Among the battery movers 47% had under half, among the defense movers 32% (after seeing results).
- **Patents with a vehicle code do not count.** This does not remove all car-battery work: many carmaker battery patents carry no vehicle code and still count as moves.

![Rate of moving into each field, by industry](L_carryover_ratios.png)

**Result:**

- **Batteries: Supports.** Ratio 1.77 (1.41 to 2.22), on 320 auto movers.
- **Grid storage: Can't tell.** Ratio 1.03 (0.69 to 1.54), on 32 auto movers.
- **Robotics: Can't tell.** Ratio 0.99 (0.72 to 1.36), on 121 auto movers.
- **Defense: Supports.** Ratio 1.66 (1.33 to 2.07), on 171 auto movers.

**What the two "Supports" labels rest on:**

| Check | Chosen | Batteries | Grid storage | Robotics | Defense |
|---|---|---|---|---|---|
| Main version | fixed beforehand | 1.77 (1.41 to 2.22) | 1.03 (0.69 to 1.54) | 0.99 (0.72 to 1.36) | 1.66 (1.33 to 2.07) |
| Against the four hardware industries | after seeing results | 0.91 (0.72 to 1.15) | 0.45 (0.30 to 0.67) | 0.66 (0.47 to 0.93) | 0.98 (0.77 to 1.25) |
| Target patent not held by a carmaker | after seeing results | 1.03 (0.78 to 1.36) | 0.98 (0.64 to 1.50) | 0.82 (0.54 to 1.25) | 1.65 (1.32 to 2.06) |

- **The comparison group.** Computing (44%), chemicals (18%) and medical inventors (15%) make up 78% of the comparison, and they rarely move to these fields. Without computing, batteries still gives 1.34 but reaches 1.25 in only two of four windows. Without chemicals and medical, defense gives 1.37, also in two of four (after seeing results).
- **Checks fixed beforehand.** Both ratios stay above 1.25 under the changes of controls and sample chosen before the results. With the seven industries given equal weight, defense is 1.32 and reaches 1.25 in only one of four windows.
- **Batteries is mainly a within-firm result.** Moves to a different firm alone give 1.16 (0.88 to 1.54), which includes 1. Of 320 auto movers, at least 211 stayed in the same firm; the true number is higher, because the source splits GM, Ford, Toyota and others over several ids. GM and Ford alone account for 37% of the battery movers (after seeing results). Leaving out carmaker-held patents is harder on autos than on other industries; the different-firm check treats all industries alike and points the same way.
- **Defense is the reverse:** different firm 1.86 (1.46 to 2.37), same firm 1.27 (0.75 to 2.15). For 43 of 171 movers the defense patents name no organization.
- **The defense label is fragile on two conditions.** If each window's interval also had to be above 1, defense would hold in two of four windows and read "Can't tell"; batteries would still hold in three. Third place is uncertain too: autos and fourth-placed electrical equipment cannot be told apart (1.08 (0.81 to 1.43)). The chance that autos are truly in the top three is about 73% for defense and 89% for batteries (after seeing results).
- **The unrelated fields are clearly lower, as the rule requires:** pharmaceuticals 0.16, food 0.62. Much of that gap comes from chemicals and medical inventors in the comparison. Without them the ratios are 0.74 and 0.84 (after seeing results).
- **Grid storage and robotics** are below the four hardware industries (0.45 and 0.66). For grid storage that is due to electrical equipment; without it the ratio is 1.55 (after seeing results). With vehicle patents included, grid storage reads "Supports" (1.73 (1.26 to 2.38)), which reflects vehicle-related storage work and sets no verdict. Robotics' rank is fragile (7th of 8, or 3rd when inventors count in every field), but its ratio is near 1 either way.

### A2. Firms (main test)

**Compared:** US firms with at least 10 patents in a window and none in the target. The question is whether firms with a larger share of auto patents are more likely to get two or more target patents in the next five years than firms with a larger share in the comparison industries.

**Result: Can't tell for all four targets.** This is an absence of evidence, not evidence of no carry-over. Only 367 of 19,218 US firm-windows have more than half of their patents in autos, and these produced 2 batteries, 1 grid storage, 3 robotics and 0 defense entries. For 72% of firm-windows no single origin industry reaches half, so "a firm fully in autos" is largely extrapolation.

Any battery difference appears only in the two later windows, and is imprecise. For robotics, the raw rate of firms mostly in autos is 1.91 times that of the comparison but the model gives 0.68; the raw figure rests on 3 auto entries.

### A3. Workers (supporting, sets no verdict)

**Compared:** people in the Census annual survey who worked in motor vehicles last year and in another industry now, against people who left other manufacturing industries, 2003-2026. Only 489 auto leavers have clean records.

**Result: Can't tell under the plan's full rule.** Auto leavers moved more often to aerospace (2.36 (1.45 to 3.84), 14 movers) and machinery (2.12 (1.42 to 3.18), 27 movers). Both meet the ratio, interval and rank conditions. The check on pharmaceuticals cannot be done, because no auto leaver in the sample went there. Electrical equipment shows no clear difference (0.96 (0.33 to 2.79), 6 movers).

- Batteries, storage and robotics cannot be separated in these data. All the aerospace movers went to aerospace and none to ordnance.
- Machinery is not robust: its interval includes 1 without clustering, without survey weights, or with stayers in the denominator. Aerospace stays above 1 in all of these.
- Autos do not stand apart: electronics leavers move to aerospace about as often (2.31 (1.08 to 4.94)), and metals leavers to machinery (2.09 (1.37 to 3.17)).

### B1. Use of auto knowledge (main test)

**Compared:** citations received within ten years by 39,132 US-invented auto patents granted 1995-2012, against patents from the seven comparison industries. Only citations from US-invented patents in a different field and held by a different firm count. The plan treats this test as necessary for the R&D claim but not enough for it.

![Outside citations to US auto patents, relative to other industries](L_knowledge_use.png)

**Result: Counts against.** Ratio 0.54 (0.45 to 0.64); autos rank 8th of 8. The ratio is below 1 in every cohort (1995-2000: 0.51 (0.45 to 0.58); 2001-2006: 0.48 (0.40 to 0.58); 2007-2012: 0.62 (0.48 to 0.82)) and in every version.

- **The size depends on the comparison.** Computing and medical device patents receive the most outside citations (3.4 and 3.5 per patent, against 1.4 for autos), which lowers autos' ratio against the pooled group. With equal weights it is 0.63 (0.53 to 0.75). Against the four hardware industries it is 0.67 (0.55 to 0.81); for patents granted 2007-2012 alone it is 0.80 (0.60 to 1.06), which includes 1 (after seeing results).
- **Auto patents are cited less in general, not only by outsiders** (after seeing results). With all citations counted, their own field and firm included, the ratio is 0.50 (0.42 to 0.61).
- They are used less by other fields, not unused: 32% receive at least one outside citation, against 33% to 47% in the other industries.
- Against single industries the ratio runs from 0.41 (computing) to 0.81 (aerospace). Only the aerospace interval includes 1 (0.81 (0.62 to 1.06)).
- The four carry-over targets make 1.3% of the outside citations to US auto patents. 62% of the outside citations come from patents with no vehicle code; the rest are partly vehicle work filed under another field.

### B2. The 2008-09 auto collapse (main test)

**Compared:** the idea was to see whether US fields that cited US auto patents most lost ground to foreign inventors after US auto R&D fell. The plan required one thing first: US auto patent applications must have fallen at least 10% relative to both US comparison fields and foreign autos.

![US auto patent applications against US comparison fields and foreign autos](L_first_stage.png)

**Result: Uninformative.** The first condition failed. US auto applications went from 2,948 to 2,816 a year, a fall of 4.5%. That is 12.0% down against US comparison fields, but only 0.4% against foreign autos, which fell almost as much.

- **Even the 12.0% is mostly growth elsewhere.** Taken one industry at a time, US autos fell 25.9% against medical devices, 12.6% against computing and 15.9% against aerospace, a small field. Against the other four the fall is 2.2% to 8.4%. Without computing and medical devices the fall is 4.6%, so the condition would fail on both comparisons (after seeing results).
- US motor-vehicle R&D spending did fall over the same years, by 26% in current dollars and 31% after inflation (BEA). The drop was real but did not show up as a drop specific to US auto patents.
- **For the record only, not evidence on the claim:** fields one standard deviation more exposed to US auto patents changed by +3.7% (+0.1% to +7.5%) against foreign inventors in 2009-17. Had the first condition been met, the script's rule would have read this as counting against the claim. The trend before 2008 is flat (p = 0.15). Electrical equipment and semiconductors show a decline of their own when used as the exposure, but those declines began before 2008. Exposure is tiny: on average 0.6% of a field's citations go to US auto patents.

### B3. Industry productivity (supporting, sets no verdict)

**Compared:** productivity growth in 83 US manufacturing industries that buy more or less from the auto industry, as auto R&D grew faster or slower, 1998-2023.

**Result: too weak to say anything.** The elasticity is -0.15 (-0.43 to 0.13) with 1-year, -0.14 (-0.31 to 0.04) with 3-year and -0.10 (-0.29 to 0.08) with 5-year changes. The smallest effects these three designs could detect are 0.39, 0.24 and 0.25, against 0.1 chosen as a generous plausible size. There is one national auto R&D series, and the link to autos differs across only about 1.9 industry groups in effective terms.

- **Against the other R&D industries**, the plan's comparison, autos' coefficient less the others' average is -94 (-191 to 2), -72 (-172 to 28) and -19 (-227 to 188) for 1-, 3- and 5-year changes (in the model's own units, not elasticities). All three intervals include zero.
- **One check could have detected 0.1** (links from 2007, overlapping 3-year changes; smallest detectable 0.08). It gives -0.02 (-0.08 to 0.04). It still rests on one national R&D series and about two effective industry groups.

## 4. What this does not show

- **Not cause.** None of the tests shows that auto experience caused a move, or what would happen if US auto manufacturing disappeared.
- **Not know-how outside patents.** Production skills and defense work are often never patented. A1, A2, B1 and B2 miss them.
- **Not benefit.** A1 to A3 show movement, and B1 shows use of knowledge. Neither shows that the receiving industry was better off.
- **Not evidence of no effect.** A2 and B3 had very little power, and B2 did not work as a test. Their silence should not be read as a finding.
- **Not only independent industries.** A move into batteries can still be car makers preparing for electric vehicles, even with vehicle patents left out.
- **Not only military work.** The plan's defense field is weapons, ammunition, armour and naval vessels by patent class. It includes civilian firearms and sporting weapons: firearms, bows and air guns are 46% of its patents, naval vessels 2%. It misses defense electronics and aircraft.
- **Not much about the electricity grid.** The plan's grid storage field is small, and 57% of its patents cover general battery and solar charging circuits.
- **Not exact identities.** Inventor ids are assigned by an algorithm. Some different people with the same name are probably merged, which creates false moves for every industry.

## 5. Deviations from the plan

The plan file was not edited. Items marked *open* are choices the plan leaves open; items marked *change* depart from its text. All were decided **before** results were seen unless marked **after**. The timing is as recorded by the people and scripts that ran each test.

**Patent data (A1, A2, B1, B2)**

1. *Change.* H02J 15/ fits two rows of the plan's field table. It is counted as grid storage, not electrical equipment.
2. *Open.* Code ranges follow CPC order, so H02J 3/28 to 3/32 includes 3/322 (batteries on board vehicles). Of those patents, 40 of 58 carry a vehicle code and drop out of the main version.
3. *Open.* Patents without a primary code are kept apart as "no primary code", not counted as "other". Withdrawn patents are left out.
4. *Open, after seeing data-quality counts but no test result.* Citation pairs repeated in the source are counted once, and marked as the examiner's if any copy is.
5. *Limit.* The source's firm ids were not corrected. It splits GM, Ford, Toyota, Delphi and Tesla over several ids and appears to merge Samsung Electronics into Samsung Display. B1 has a check with merged names; A1 and A2 do not.

**A1 and A2**

6. *Change.* Each inventor belongs to one origin per window: the one of the eight origin fields with most of the inventor's US patents, ties split. Patents in all other fields are ignored in that choice. The plan's text would count the inventor in every origin; that version is in the checks table.
7. *Open.* "Holds in a window" means the window's ratio is at least 1.25. The stricter reading would change the defense label in A1 but no verdict.
8. *Open.* "Clearly smaller" means the 95% interval of the gap excludes zero, for both pharmaceuticals and food, treating the estimates as independent.
9. *Open.* "None ever before" runs to the end of the origin window. In the main version only earlier target patents without a vehicle code exclude an inventor or firm. An inventor counts in an origin through patents made in the US; later patents count wherever they were made.
10. *Change.* The plan's A2 statistic is centred on 0, but its rules are written for ratios centred on 1. The rules are applied to 1 plus the statistic. The model is a logit; a linear model is the check.
11. *Open.* A2 includes every type of organization, universities and government bodies too, and does not require a firm to patent in the next window. Its control for the number of fields counts the plan's fields plus "other".
12. *Open.* A2 windows with fewer than 10 entries are not estimated and count as not holding. This affects grid storage in 2001-05 and 2006-10, and robotics and defense in 2001-05.
13. ***After** the first run had started, before any result was seen.* The software crashed; models were refitted on one processor thread with saved steps. No model or rule changed.
14. ***After** seeing results.* Auto movers were counted by firm, to look for concentration. GM and Ford account for 37% of the battery movers and 11% of the defense movers. Without inventors at the two firms the ratios are 1.54 and 1.79.
15. ***After** seeing results, following two reviews.* The comparisons with fewer industries, the carmaker filter, the shares of movers and the ranking chance were added, as were the extra B1 and B2 checks marked "after". All are in `L7_postreview_checks.csv`. Carmakers and large suppliers are found by a list of names in the code. The only suppliers listed are Bosch, Denso and Delphi, so the share of battery movers inside the car industry is, if anything, understated. The list includes Tesla, Rivian, Lucid, Fisker and Faraday & Future but leaves out other small electric-vehicle firms, and it misses two misspelled GM and Ford names (three battery inventors in one window). No label or verdict changed.

**A3**

16. *Open.* The main years are 2003-2026. Older codes put batteries and semiconductors together, so 1992-2002 is a check only. People under 18 are left out.
17. *Change.* 1994 is left out, because the file does not show who was employed.
18. *Limit.* From 2003 the file does not mark imputed values of the current industry. A flag for the same block of questions is used instead and misses some, so some false moves probably remain.
19. *Open.* Records with imputed job information are dropped in the main version. The model is a logit; linear and Poisson models are checks.
20. *Limit.* Standard errors are clustered by state, because the survey's replicate weights are not in the dataset. For aerospace and machinery with state controls, clustering gave narrower intervals, so both are shown.
21. *Open.* Unrelated destinations, a ranking of origins and four periods were added, following the plan's general rules.
22. *Limit.* The logit drops years or states with no mover to a destination, so samples differ by destination. The 2014 file holds a smaller sample and is kept.
23. ***After** the first run had started, before any ratio was seen.* A slow fitting routine was replaced by an equivalent faster one.
24. ***After** seeing results.* The movers' occupations, states, households and weights were looked at. No specification was added.
25. ***After** seeing results, in this report.* The plan does not say how its rule table applies to A3. It is applied as written, without the window count, which the plan sets only for A1, A2 and B1. The missing pharmaceuticals check then gives "Can't tell" for aerospace and machinery. A3 sets no verdict.

**B1 and the R&D verdict**

26. *Open.* "Outside the field" uses the primary code, as the plan says, so vehicle work filed elsewhere counts as outside. Leaving it out lowers autos' ratio further.
27. *Open.* "A different firm" needs an organization on both patents. A version without any firm condition is in the table.
28. *Limit.* Examiner citations cannot be left out for citing patents granted before 2002, because the source does not mark them. The version with known categories only gives the same answer.
29. *Open.* The industries that use auto patents are shown as patent classes and citing organizations, because no patent-to-industry table is available.
30. *Open.* The three cohorts are 1995-2000, 2001-2006 and 2007-2012. The unrelated check counts citations that come from pharmaceuticals and from food.
31. *Open.* For the R&D claim the plan only says when it is supported. The "contradicted" and "mixed or unsettled" wording is taken over from the carry-over claim. The plan has always called B1 necessary for the claim; an earlier draft of this file did not say so.

**B2**

32. *Open.* The plan does not list the fixed effects. Year effects for US against foreign patents were added to those in the instructions for this test. Without them, any general decline in US patenting would be blamed on exposure to autos. The version without them has the opposite sign and is in the table.
33. *Change.* Exposure is a share of citations to patents whose field and location are known (1976 on), not of all citations. The all-citations version is in the table.
34. *Limit.* "Applications" are granted patents by application year, because applications never granted are not in the data. Only patents granted within eight calendar years count, so that years are comparable.
35. *Open.* Electric propulsion classes (B60L and the rest of B60K) are left out along with the auto classes.
36. *Open.* A patent is US-invented if more than half of its located inventors are in the US. "Flat before 2008" needs both a linear and a joint test. A "similar break" is a negative effect, with an interval below zero, at least half the size of the auto effect; checks without their own comparison runs use those of the main model.
37. *Open.* The period after the collapse is 2009-2017.
38. *Open.* The year 2008 has its own term and counts as neither before nor after.
39. *Open.* The plan defines only "supports" for B2. The script also reads "counts against" when the interval is entirely above zero.
40. ***After** B1 results existed, before any B2 estimate was viewed.* Three code errors were fixed. No rule or specification changed.

**B3**

41. *Change.* The plan's text describes levels of productivity and R&D stocks. The models use 1-, 3- and 5-year changes, with industry and year effects. No levels model was run.
42. *Open.* R&D stocks lose 15% a year and enter with a one-year lag. Checks use 10% and 20%, and lags of zero and two years.
43. *Limit.* Own R&D is that of a broad industry group, because BEA publishes none for detailed industries. The main model has five R&D sources, because the 1997 tables cannot separate more.
44. *Change.* Supplying industries and technologically close industries are tested in separate models, not one. Technological closeness uses a hand-made table that covers only part of the industries, and same-firm citations are not removed from it.
45. *Open.* Links come from the 1997 input-output table, so they predate the growth years 1998-2023. Purchases the table does not show count as zero. The productivity data end in 2023.
46. *Open.* The plan sets no reading rule for B3. One was set before estimation, with an elasticity of 0.1 as the largest plausible effect. That size is a judgement, not a sourced figure.
47. ***After** seeing the first full run.* The check that swaps R&D series was extended to more models, two models without the most linked industry group were added, and a column on the strength of the design was added. No earlier model changed.

## 6. Sources and licences

Patent fields, inventor groups, counts and ratios are this module's own calculations from the PatentsView tables; PatentsView does not endorse them.

- **PatentsView Granted Patent Disambiguated Data (PVGPATDIS)** (`uspto_patentsview`). Licence: PatentsView data are released under CC BY 4.0; underlying USPTO grant records are US Government works. USPTO PatentsView (2026). Granted Patent Disambiguated Data, release of 2026-03-12 (grants 1976-01-01 to 2025-12-31). Tables g_patent, g_application, g_cpc_current, g_inventor_disambiguated, g_location_disambiguated, g_assignee_disambiguated, g_us_patent_citation. Retrieved 2026-12-15 from the USPTO Open Data Portal.
- **Current Population Survey, Annual Social and Economic Supplement (March supplement): person records with last year's and current industry** (`census_cps_asec`). Licence: Public domain (US Government work). U.S. Census Bureau (1992-2026). Current Population Survey, Annual Social and Economic Supplement, 1992-2026, via the Census Data API (cps/asec/mar). Retrieved 2026-12-28.
- **BLS Total Factor Productivity for Detailed Industries, 4-digit manufacturing (BLS Public Data API)** (`bls_tfp_detail`). Licence: Public domain (US Government work). US Bureau of Labor Statistics, Industry Productivity and Costs, total factor productivity index (2017=100), series IPUEN[naics]__M000000000, via the BLS Public Data API. Retrieved 2026-12-28. US Bureau of Economic Analysis, NIPA Table 5.6.4, price indexes for private fixed investment in research and development, via the BEA API. Retrieved 2026-12-28.
- **BLS Productivity and Costs by Industry and Total Factor Productivity for Detailed Industries (FRED mirror)** (`bls_ip_via_fred`). Licence: Public domain (US Government work); FRED terms of use for the mirror. US Bureau of Labor Statistics, Labor Productivity and Costs / Total Factor Productivity for Detailed Industries, retrieved from FRED, Federal Reserve Bank of St. Louis, series IPUEN[naics][measure]0000000. Retrieved 2026-12-15.
- **NIPA Table 5.6.5. Private Fixed Investment in Intellectual Property Products by Type (R&D by business industry)** (`bea_nipa_rd_investment`). Licence: Public domain (US Government work). US Bureau of Economic Analysis, National Income and Product Accounts Table 5.6.5, Private Fixed Investment in Intellectual Property Products by Type, via the BEA API. Retrieved 2026-12-21.
- **Input-Output Accounts, summary level (71 industries / 73 commodities), BEA Industry Economic Accounts** (`bea_io_summary`). Licence: Public domain (US Government work). US Bureau of Economic Analysis, Input-Output Accounts: Make, Use, Direct and Total Requirements (AllTablesIO.zip; io-annual xlsx), and InputOutput API dataset TableIDs 57, 59, 61, 259, 262. Retrieved 2026-12-15.
- **Input-Output Accounts, detail level (~400 industries), benchmark years 2007, 2012, 2017, BEA Industry Economic Accounts** (`bea_io_detail`). Licence: Public domain (US Government work). US Bureau of Economic Analysis, Input-Output Accounts, detail tables (IOUse/IOMake Before/After Redefinitions 2017 Detail, CxI_DR_2017_Detail, CxC/IxC/IxI_TR_2017_PRO_DET, ImportMatrices_Before_Redefinitions_DET_2017, Use_SUT_Detail, Supply_Detail). Retrieved 2026-12-15.

## 7. The plan file and the output files

sha256 of `docs/capability_space/AUTO_SPILLOVER_TEST_PLAN.md`, recomputed when this file was written: 58d97f06ad9b952a4420c4e7dda77faa9c4b1a0ca93bfb1ef4c0d97da46bd064. It matches the frozen version, so the plan is unchanged. The file was not yet under version control when the tests ran, so its date rests on its time stamp.

| File | Content |
|---|---|
| `L0_verdicts.csv` | Every rule applied, condition by condition |
| `L1_*.csv`, `L2_*.csv`, `L12_carryover_reading.csv` | A1 and A2: rates, every model run, readings |
| `L3_*.csv` | A3: moves and every model run |
| `L4_*.csv`, `L5_*.csv`, `L45_knowledge_reading.csv` | B1 and B2: citations, first stage, exposure, every model run, readings |
| `L6_*.csv` | B3: every model run and the strength of the design |
| `L7_postreview_checks.csv` | Checks chosen after seeing results, and what the defense and grid storage fields hold |

## Appendix: check tables

"Chosen" says whether a check was fixed before the results or added after seeing them.

### A1. Inventors

By origin window (ratio; the plan needs 1.25 in three of four):

| Window | Batteries | Grid storage | Robotics | Defense |
|---|---|---|---|---|
| 2001-05 | 1.10 | 0.87 | 2.03 | 1.52 |
| 2006-10 | 2.03 | 1.34 | 1.20 | 2.23 |
| 2011-15 | 1.58 | 1.42 | 1.09 | 1.41 |
| 2016-20 | 1.95 | 0.67 | 0.82 | 1.45 |

The eight industries, each against the other seven:

- Batteries: Electrical equipment 2.73, Semiconductors 2.05, Autos 1.77, Metalworking and machinery 1.50, Chemicals and polymers 1.12, Aerospace 0.96, Medical devices 0.42, Computing 0.40.
- Grid storage: Electrical equipment 9.71, Aerospace 1.96, Autos 1.03, Computing 0.81, Semiconductors 0.63, Metalworking and machinery 0.39, Medical devices 0.23, Chemicals and polymers 0.22.
- Robotics: Metalworking and machinery 2.80, Aerospace 1.55, Semiconductors 1.09, Computing 1.05, Medical devices 1.02, Electrical equipment 1.00, Autos 0.99, Chemicals and polymers 0.25.
- Defense: Aerospace 5.45, Metalworking and machinery 1.77, Autos 1.66, Electrical equipment 1.55, Semiconductors 0.93, Computing 0.79, Medical devices 0.77, Chemicals and polymers 0.43.

For batteries, autos cannot be told apart from metalworking (1.15 (0.90 to 1.46)) or semiconductors (0.93 (0.69 to 1.25)), and are below electrical equipment (0.68 (0.53 to 0.88)). For defense, they are far below aerospace (0.31 (0.22 to 0.43)) and level with metalworking (0.95 (0.73 to 1.22)).

Checks, four windows pooled:

| Check | Chosen | Batteries | Grid storage | Robotics | Defense |
|---|---|---|---|---|---|
| Main version | before | 1.77 (1.41 to 2.22) | 1.03 (0.69 to 1.54) | 0.99 (0.72 to 1.36) | 1.66 (1.33 to 2.07) |
| No controls except the window | before | 1.74 (1.31 to 2.32) | 1.03 (0.72 to 1.48) | 0.95 (0.74 to 1.23) | 1.81 (1.42 to 2.30) |
| Controls fully interacted | before | 1.76 (1.40 to 2.20) | 1.03 (0.69 to 1.55) | 0.98 (0.71 to 1.34) | 1.64 (1.31 to 2.06) |
| Inventor counted in every origin field | before | 1.63 (1.33 to 2.00) | 1.13 (0.78 to 1.62) | 1.15 (0.88 to 1.51) | 1.67 (1.37 to 2.04) |
| Earlier vehicle patents in the target also exclude | before | 1.73 (1.36 to 2.20) | 0.95 (0.63 to 1.43) | 0.98 (0.71 to 1.34) | 1.66 (1.33 to 2.07) |
| Seven origins given equal weight | before | 1.55 (1.24 to 1.94) | 1.31 (0.88 to 1.95) | 0.97 (0.71 to 1.32) | 1.32 (1.06 to 1.63) |
| Vehicle patents included | before | 2.29 (1.87 to 2.81) | 1.73 (1.26 to 2.38) | 1.14 (0.85 to 1.53) | 1.93 (1.49 to 2.49) |
| Moves within the same firm | before | 2.57 (1.91 to 3.46) | 1.01 (0.53 to 1.91) | 1.07 (0.70 to 1.64) | 1.27 (0.75 to 2.15) |
| Moves to a different firm | before | 1.16 (0.88 to 1.54) | 1.05 (0.56 to 1.96) | 0.88 (0.58 to 1.34) | 1.86 (1.46 to 2.37) |
| Against the four hardware industries | after | 0.91 (0.72 to 1.15) | 0.45 (0.30 to 0.67) | 0.66 (0.47 to 0.93) | 0.98 (0.77 to 1.25) |
| Without computing | after | 1.34 (1.08 to 1.66) | 0.92 (0.60 to 1.43) | 0.97 (0.68 to 1.40) | 1.51 (1.17 to 1.95) |
| Without chemicals and medical devices | after | 1.60 (1.26 to 2.03) | 0.73 (0.50 to 1.06) | 0.83 (0.61 to 1.13) | 1.37 (1.11 to 1.69) |
| Target patent not held by a carmaker | after | 1.03 (0.78 to 1.36) | 0.98 (0.64 to 1.50) | 0.82 (0.54 to 1.25) | 1.65 (1.32 to 2.06) |
| The same, against the four hardware industries | after | 0.53 (0.42 to 0.68) | 0.42 (0.28 to 0.64) | 0.55 (0.36 to 0.84) | 0.97 (0.77 to 1.24) |
| Target patent not held by a carmaker or large supplier | after | 0.98 (0.74 to 1.30) | 0.88 (0.56 to 1.38) | 0.82 (0.54 to 1.25) | 1.65 (1.32 to 2.06) |
| The same, against the four hardware industries | after | 0.51 (0.40 to 0.66) | 0.38 (0.25 to 0.59) | 0.55 (0.36 to 0.84) | 0.97 (0.77 to 1.24) |
| Without inventors at GM or Ford | after | 1.54 (1.28 to 1.85) | 1.13 (0.75 to 1.69) | 1.17 (0.89 to 1.54) | 1.79 (1.45 to 2.21) |

The checks chosen after seeing results, by window (ratio):

| Check | Target | 2001-05 | 2006-10 | 2011-15 | 2016-20 |
|---|---|---|---|---|---|
| Four hardware industries only | Batteries | 0.71 | 1.02 | 0.73 | 1.07 |
| Four hardware industries only | Defense | 1.00 | 1.08 | 0.86 | 0.94 |
| Without computing | Batteries | 0.91 | 1.59 | 1.09 | 1.56 |
| Without computing | Defense | 1.45 | 1.93 | 1.28 | 1.35 |
| Without chemicals and medical devices | Batteries | 1.01 | 1.70 | 1.43 | 1.80 |
| Without chemicals and medical devices | Defense | 1.23 | 1.71 | 1.19 | 1.27 |
| Not held by a carmaker | Batteries | 1.00 | 1.13 | 0.84 | 1.13 |
| Not held by a carmaker | Defense | 1.52 | 2.20 | 1.41 | 1.45 |

### A2. Firms

By origin window (ratio; "not estimable" means fewer than 10 entries):

| Window | Batteries | Grid storage | Robotics | Defense |
|---|---|---|---|---|
| 2001-05 | -0.99 | not estimable | not estimable | not estimable |
| 2006-10 | 0.06 | not estimable | 3.19 | -14.66 |
| 2011-15 | 3.28 | -0.32 | -6.26 | -0.51 |
| 2016-20 | 4.87 | -7.75 | 2.68 | -0.57 |

Checks, all fixed beforehand; every interval includes 1:

| Check | Batteries | Grid storage | Robotics | Defense |
|---|---|---|---|---|
| Main version | 2.29 (-0.06 to 4.63) | 2.00 (-6.30 to 10.30) | 0.68 (-2.39 to 3.75) | -1.05 (-6.11 to 4.01) |
| Linear probability model | 1.57 (-0.19 to 3.33) | 1.92 (-2.06 to 5.91) | 0.84 (-1.60 to 3.28) | -0.15 (-2.79 to 2.49) |
| Only firms still patenting | 2.19 (-0.09 to 4.48) | 1.87 (-6.34 to 10.09) | 0.68 (-2.28 to 3.64) | -1.06 (-6.01 to 3.89) |
| Earlier vehicle patents in the target also exclude | 1.42 (-0.24 to 3.08) | 2.62 (-6.23 to 11.47) | 0.51 (-2.93 to 3.94) | -1.02 (-6.08 to 4.05) |
| Vehicle patents included | 2.13 (0.03 to 4.23) | 5.78 (-4.46 to 16.03) | 1.39 (-2.09 to 4.87) | -0.30 (-5.00 to 4.41) |

### Supporting tests: labels

In B3 the figure is an elasticity (0 = no effect), and the plan sets no rule. The label in quotation marks is the one the script's own rule gives.

| Claim or target | Test | Ratio (95% interval) | Auto cases | Label | Main reason |
|---|---|---|---|---|---|
| Electrical equipment (includes batteries) | A3 workers, education, age, sex, year | 0.96 (0.33 to 2.79) | 6 of 69 | **Can't tell** | Ratio under 1.25; interval includes 1; autos rank 5th of 8; pharmaceuticals check not estimable; food not clearly smaller |
| Aerospace and ordnance | A3 workers, education, age, sex, year | 2.36 (1.45 to 3.84) | 14 of 88 | **Can't tell** | Pharmaceuticals check not estimable |
| Machinery (includes robots) | A3 workers, education, age, sex, year | 2.12 (1.42 to 3.18) | 27 of 202 | **Can't tell** | Pharmaceuticals check not estimable |
| Electrical equipment (includes batteries) | A3 workers, the same and state | 0.80 (0.29 to 2.22) | 6 of 69 | **Can't tell** | Ratio under 1.25; interval includes 1; autos rank 5th of 8; pharmaceuticals check not estimable; food not clearly smaller |
| Aerospace and ordnance | A3 workers, the same and state | 2.64 (1.56 to 4.45) | 14 of 88 | **Can't tell** | Pharmaceuticals check not estimable |
| Machinery (includes robots) | A3 workers, the same and state | 1.54 (1.09 to 2.19) | 27 of 202 | **Can't tell** | Pharmaceuticals check not estimable |
| R&D spillover | B3 productivity, 1-year changes | -0.15 (-0.43 to 0.13) | 83 industries; one national auto R&D series | **Cannot tell: too weak** (script's rule: "cannot tell") | Too weak: smallest detectable elasticity 0.39, against 0.1 set as a generous plausible effect |
| R&D spillover | B3 productivity, 3-year changes | -0.14 (-0.31 to 0.04) | 83 industries; one national auto R&D series | **Cannot tell: too weak** (script's rule: "no sizeable effect") | Too weak: smallest detectable elasticity 0.24, against 0.1 set as a generous plausible effect |
| R&D spillover | B3 productivity, 5-year changes | -0.10 (-0.29 to 0.08) | 83 industries; one national auto R&D series | **Cannot tell: too weak** (script's rule: "no sizeable effect") | Too weak: smallest detectable elasticity 0.25, against 0.1 set as a generous plausible effect |

### A3. Workers

Checks (6 of 19; the rest are in `L3_worker_ratios.csv`):

| Check | Electrical equipment (includes batteries) | Aerospace and ordnance | Machinery (includes robots) | Food (unrelated) |
|---|---|---|---|---|
| Main controls | 0.96 (0.33 to 2.79) | 2.36 (1.45 to 3.84) | 2.12 (1.42 to 3.18) | 0.91 (0.55 to 1.50) |
| And state | 0.80 (0.29 to 2.22) | 2.64 (1.56 to 4.45) | 1.54 (1.09 to 2.19) | 0.87 (0.55 to 1.36) |
| Unclustered errors (with state) | 0.80 (0.32 to 2.02) | 2.64 (1.34 to 5.18) | 1.54 (0.94 to 2.53) | 0.87 (0.47 to 1.60) |
| No survey weights (with state) | 1.17 (0.48 to 2.88) | 2.75 (1.70 to 4.42) | 1.47 (0.92 to 2.36) | 1.04 (0.60 to 1.83) |
| Stayers in the denominator (with state) | 0.68 (0.30 to 1.54) | 2.22 (1.13 to 4.36) | 1.46 (0.96 to 2.23) | 0.88 (0.50 to 1.56) |
| Imputed values kept (with state) | 0.77 (0.41 to 1.45) | 1.75 (1.31 to 2.35) | 1.45 (1.17 to 1.79) | 1.14 (0.98 to 1.33) |

- By six-year period the ratios swing widely on 2 to 11 movers: aerospace 0.74 to 3.55, machinery 0.41 to 3.86.
- The narrower intervals with imputed values kept are not real precision: many of those "moves" are created by the imputation.

### B1. Use of auto knowledge

Every version reads "Counts against" where the plan's rule is applied, and every interval is below 1.

| Version | Chosen | Ratio | Autos' rank of 8 |
|---|---|---|---|
| Main version | before | 0.54 (0.45 to 0.64) | 8 |
| No citing patents with a vehicle code | before | 0.34 (0.29 to 0.40) | 8 |
| The same, for autos only | before | 0.33 (0.28 to 0.39) | 8 |
| Citing patents in named fields only | before | 0.63 (0.51 to 0.78) | 7 |
| Citations with a known category only | before | 0.54 (0.45 to 0.64) | 8 |
| Examiner citations kept | before | 0.58 (0.50 to 0.68) | 8 |
| Firm names merged | before | 0.54 (0.45 to 0.64) | 8 |
| Same-firm citations kept | before | 0.58 (0.49 to 0.69) | 8 |
| Citing patent has no code of the cited field | before | 0.61 (0.52 to 0.71) | 8 |
| Seven industries given equal weight | before | 0.63 (0.53 to 0.75) |  |
| Against the four hardware industries | after | 0.67 (0.55 to 0.81) |  |
| Without computing and medical devices | after | 0.70 (0.59 to 0.83) |  |
| All citations, own field and firm included | after | 0.50 (0.42 to 0.61) |  |
| Any outside citation at all | after | 0.80 (0.74 to 0.86) |  |

### B2. The 2008-09 collapse

For the record only; the first condition failed, so none of these tests the claim.

| Check | Change per standard deviation of exposure |
|---|---|
| without side-year effects | -9.5% (-13.1% to -5.7%) |
| no cap on the grant lag | +3.8% (+0.1% to +7.6%) |
| application years to 2014 only | +2.9% (-0.8% to +6.7%) |
| patents without any vehicle code only | +4.2% (+0.1% to +8.4%) |
| without subclasses in the auto CPC classes (B60, B62, F01, F02, F16) | +3.2% (-1.7% to +8.3%) |
| subclasses with 500+ patents filed 2000-07 | +3.7% (+0.4% to +7.0%) |
| subclasses with 100+ classifiable citations | +3.8% (+0.1% to +7.7%) |
| exposure over all citations, including pre-1976 patents | +3.3% (-0.1% to +6.8%) |
| exposure without citations marked as the examiner's | +3.7% (+0.1% to +7.4%) |
| all inventors US against all inventors foreign | +3.9% (+0.2% to +7.8%) |
| every subclass weighted equally | -0.2% (-4.8% to +4.7%) |
| log US/foreign ratio, unweighted | -0.7% (-3.5% to +2.2%) |
| log US/foreign ratio, weighted by patents | +2.9% (-1.1% to +7.1%) |
| against 2005-2007 only | +2.5% (-1.2% to +6.3%) |
| without the 1% most exposed subclasses | +2.9% (+0.2% to +5.7%) |
| with subclass-side linear trends | +0.2% (-4.0% to +4.5%) |
| all eight exposures together | +2.3% (-1.3% to +5.9%) |

The one clearly negative figure, without US-against-foreign year effects, is negative for all seven comparison industries too. That points to a general decline of the US share of patents, not to autos.

### B3. Industry productivity

The auto coefficient is negative in all 30 models that include it. By the script's own rule, 13 read "cannot tell", 14 "no sizeable effect" and 3 "counts against". The last group should not be taken at face value: they reuse overlapping years, and swapping the R&D series between industries gives results as large in 19% to 46% of cases.
