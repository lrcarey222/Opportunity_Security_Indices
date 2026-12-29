# Test plan: do US auto capabilities reach other industries?

Written 28 December 2026, before any result below was computed. This file is frozen. Anything done differently is recorded under "Deviations from the plan" in `outputs/capability_space/diagnostics/L_auto_spillovers/README_L.md`, never by editing this file.

## The two claims

1. **Carry-over.** Auto capabilities carry over to batteries, storage, robotics or defense.
2. **R&D spillover.** Auto R&D keeps other US industries competitive.

The brief `briefs/us_auto_capabilities.html` rates the first "untested" and the second "not measured". The existing capability maps cannot test the first claim: they were built around autos, so overlap is partly built in.

Each claim is only interesting if autos do *more* than other industries of similar size and activity would. Every test therefore has comparison industries, and a field where autos should show nothing.

## Definitions

**Patent fields.** Each US utility patent belongs to one field, by its primary CPC (the lowest-sequence inventional code). Codes are checked against the PatentsView title table before use.

| Role | Field | Primary CPC |
|---|---|---|
| Tested origin | Autos (conventional) | B60G, B60J, B60K (not 1/ or 6/), B60N, B60R, B60T, B60W, B62D, F01L, F01N, F02B, F02D, F02F, F02M, F02N, F02P, F16H |
| Comparison origin | Aerospace | B64 |
| Comparison origin | Metalworking and industrial machinery | B21, B22, B23, B24, B29, B30, B65G |
| Comparison origin | Electrical equipment | H01B, H01F, H01H, H01R, H02 (not H02J 3/ or 7/) |
| Comparison origin | Semiconductors | H01L, H10 |
| Comparison origin | Computing | G06 |
| Comparison origin | Chemicals and polymers | C07, C08, C09 (primary in none of the targets) |
| Comparison origin | Medical devices | A61B, A61F, A61M |
| Target | Batteries | H01M (not 8/) |
| Target | Stationary and grid storage | H02J 3/28 to 3/32, H02J 7/34 to 7/35, H02J 15/ |
| Target | Robotics | B25J |
| Target | Defense | F41, F42, B63G |
| Unrelated check | Pharmaceuticals | A61K, A61P |
| Unrelated check | Food | A23 |

EV propulsion (B60L, B60K 1/ and 6/) is neither origin nor target: it is auto work by definition.

**Outside autos.** The main version of every target counts only patents with *no* vehicle code of any kind (none of the auto codes above, nor B60L, B60K 1/, B60K 6/, Y02T 10/, Y02T 90/). A battery patent for a car does not show carry-over to another industry. The version with vehicle patents included is reported beside it.

**US.** Inventors are US if their location on that patent is the US. Firms are US by the majority of their inventors' locations in the window.

**Windows.** Five-year grant windows: 2001-05, 2006-10, 2011-15, 2016-20, each followed by the next five years as the outcome.

## Claim 1: carry-over

### A1. Inventors (primary)
Among US inventors with at least one patent in origin field O in a window and none ever before in target T, the share who patent in T in the next five years. Only inventors who patent in any field in the next window are counted, so that leaving patenting is not confused with not moving.

- **Statistic:** autos' rate divided by the pooled rate of the seven comparison origins, from a model with the inventor's number of patents (binned), years since first patent (binned), firm size (binned) and window. Standard errors are clustered by firm.
- **Also reported:** the same ratio with each comparison origin in turn; whether the move was within the same firm or to a different one; and the count of movers.

### A2. Firms (primary)
Among US firms with at least 10 patents in a window and none ever before in target T, whether the firm gets at least two patents in T in the next five years. The variable of interest is the share of the firm's patents that are auto patents, against the share in each comparison field.

- **Controls:** log patents, number of fields, share of US inventors, window. Standard errors clustered by firm.
- **Statistic:** the change in entry probability for a firm fully in autos against the average of the comparison fields, as a ratio to the mean entry rate.

### A3. Workers (supporting)
Census CPS annual supplement, all years with consistent detailed industry codes. Among people who worked in motor vehicles and parts last year and now work in a different industry, how often they moved to electrical equipment, aerospace and defense-related products, and machinery, against leavers from other manufacturing industries, with controls for education, age, sex and year, and then also state. Batteries and robotics cannot be separated in these data, so this test is supporting only.

## Claim 2: R&D spillover

### B1. Use of auto knowledge (primary)
For patents granted 1995-2012, citations received within ten years from patents that are outside the cited patent's own field, held by a different firm, and invented in the US. Examiner-added citations are excluded where the source marks them. Autos against the comparison origins, with grant year, number of claims, number of backward citations and US or foreign origin of the cited patent as controls.

- **Statistic:** ratio of expected outside citations for US-invented auto patents to those of US-invented comparison patents.
- This measures whether other industries draw on auto knowledge. It is necessary for the claim, not enough for it.

### B2. The 2008-09 auto collapse (primary)
If auto R&D supports other US fields, then fields that leaned most on US auto knowledge should have lost ground to their foreign counterparts when US auto R&D fell.

- **Exposure:** for each CPC subclass outside autos, the share of its US patents' citations in 1998-2005 that went to US-invented auto patents of other firms.
- **Outcome:** US-invented against foreign-invented patents in the same subclass, by application year 2000-2017. Comparing within a subclass removes shocks common to that technology.
- **First stage, checked first:** US auto patent applications, relative to comparison fields and to foreign auto patenting, must fall by at least 10% in 2009-11 against 2005-07. BEA auto R&D investment is reported beside it. If this fails, B2 cannot test the claim and is reported as uninformative.
- **Checks:** no difference in 2000-2007 trends between more and less exposed subclasses; the same test with exposure to each comparison field, where there should be no matching break.

### B3. Industry productivity (supporting)
BLS total factor productivity for detailed manufacturing industries, regressed on R&D stocks of supplying and technologically close industries (BEA R&D by industry), with own R&D, industry and year effects. Autos' coefficient against the other R&D-performing industries. The smallest effect the data could detect is reported, because this test may well be too weak to say anything.

## How results are read

| Result | Rule |
|---|---|
| **Supports** | The ratio is at least 1.25, its 95% interval is above 1, it holds in at least three of four windows (A1, A2) or two of three cohorts (B1), autos rank in the top three of eight origins, and the ratio for the unrelated fields is clearly smaller |
| **Counts against** | The 95% interval is entirely below 1 |
| **No difference from other industries** | The interval includes 1 and is narrow enough to rule out 1.25 |
| **Can't tell** | Anything else, including failed checks |

For B2, "supports" means more exposed subclasses fell by an amount whose 95% interval excludes zero, with flat trends before 2008 and no similar break for the comparison fields.

**Verdict for each claim.** Carry-over is judged separately for each of the four targets: supported only if A1 and A2 both support; contradicted only if both count against; otherwise mixed or unsettled. The R&D claim is supported only if B1 and B2 both support.

Six targets and seven comparisons mean some results will look notable by chance. The rules above are set on the main version only. Everything else is reported as a check, and intervals for the four targets are also shown adjusted for four tests (Holm).

## What these tests cannot show

- Patents miss know-how that is never patented, which matters most for production skills and defense work.
- They show movement and use of knowledge, not that the receiving industry was better off, except partly in B2 and B3.
- A move from autos to batteries can come from auto firms chasing EV demand. That is why the main version leaves out vehicle patents, and why moves within the same firm are shown separately.
- None of these tests says what would happen if US auto manufacturing disappeared.
