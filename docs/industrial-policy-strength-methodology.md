# Industrial Policy Strength: methodology (version 0.10.0, draft for NEIS review)

*Status: prototype. The architecture, ontology and scoring rules are built and tested; the matrices and need
profiles are first drafts and every score shown in the prototype is illustrative. Nothing here has been
calibrated. A United States pilot (section 12) comes before any international use.*

## What changed in 0.10.0

Version 0.10.0 revises the method against the NEIS Industrial Policy Evidence Base (commit `14e8f039`). The audit, the
evidence behind each decision, the uncertainties and the 19-set comparison with 0.9.0 are in
`docs/industrial_policy_strength_0_10_0_review.md`. In brief:

1. **Maturity, competitive position and geography inform the diagnosis, not the instrument choice** (section 6b). They
   change which constraints bind in a cell. The instrument x maturity and x position tables are still reported, but
   they no longer score, cap or scale a policy's contribution.
2. **Fit and effectiveness are kept apart** (section 10). Fit stays the theoretical match of mechanism to barrier. An
   evidence layer reports what the Evidence Base found for the same instrument x constraint pair, and how far that
   evidence applies. It is never multiplied into strength, and a gap in the evidence never lowers a score.
3. **Coherence, not comprehensiveness** (section 8b). Within one constraint only the best instrument counts, so stacking
   instruments earns nothing. Interactions between the policies in a cell are reported: documented conflicts,
   substitutes and overlaps. Positive complementarity is never assumed.
4. **Conditional gateway requirements replace the sequencing rules** (section 8c). They state the commercial,
   technological, infrastructure and institutional conditions an instrument needs to succeed.
5. **Delivery and discipline cover six dimensions**: administrative capacity, political durability, performance
   conditionality, additionality, evaluation and exit, and enforcement (section 3).
6. **International interoperability** (section 8d) records where a country's policy may reinforce or undermine the
   capabilities of trusted partners. It does not assume that coordination improves outcomes.

Unchanged: strategic need, Yards & Fences, need profiles, demand base, the constraint and instrument taxonomies, the
instrument x constraint matrix, materiality, the policy and competitiveness gaps, and support intensity. Records need
no new fields.

## 1. Purpose

For a given **country x technology x supply-chain stage**, how strong is the policy architecture for building,
scaling, securing or maintaining the relevant industrial capability?

The measure is meant to replace counts with judgement that can be decomposed. A count of NIPO interventions,
a sum of subsidy dollars or an average of policy scores rewards activity, not design: a country with forty
small grants in a cell would outscore one with a single, well-aimed price floor. The proposition behind this
module is the one in the NEIS policy work:

> Good industrial policy identifies a capability worth building or securing, diagnoses the binding constraint
> preventing it from emerging, applies an instrument appropriate to both the technology's maturity and its
> position in the supply chain, and is strong, coordinated and disciplined enough to move that constraint.

Every score the module produces can be traced to: the cell's constraint need vector; the instrument archetype
and three fit matrices; the evidence items of each policy record; the scales and thresholds in one
configuration file; and the aggregation rule. A reviewer who disagrees with a score should be able to name the
assumption that is wrong.

## 2. Conceptual framework: four concepts kept apart

| Concept | Question | Where it comes from | In this module |
|---|---|---|---|
| **Strategic Need** | Should government care about this capability? | The AIB analysis (`supply_chain_need`, `deployment_need`; security, opportunity, deployment importance) | Consumed, never computed. Used only in the Policy Gap. |
| **Policy Fit** | Is this the right intervention for this problem? | The cell's binding constraints and maturity, the instrument's mechanism | The Fit pillar (60 points). |
| **Policy Strength** | Is the intervention powerful and credible enough to change behaviour or investment? | Evidence about size, reach, additionality, certainty, delivery and discipline | The Force (20) and Delivery (20) pillars; cell aggregation. |
| **Policy Effectiveness** | Did it produce the outcome? | Ex-post outcome data | An interface only (section 13). Never part of the score. |

The same separation the AIB decision framework enforces applies here in the other direction: observed policy
never enters Need, and need never enters Strength. The two meet only in the Policy Gap.

## 3. The 100-point policy score

Each policy record is scored in each cell it reaches. Since 0.10.0, twelve scored sub-scores in three pillars, plus
the maturity fit, which is reported but not scored. The score is points over the observed maximum, shown on 0-100:

| Pillar | Sub-score | Max | Reads |
|---|---|---|---|
| **Fit (45)** | Intervention rationale / objective fit | 10 | Whether the record states an objective; whether it matches the cell's objectives |
| | **Binding-constraint fit** | **20** | The cell's *diagnosed* need vector (section 6b), the constraints the policy targets, the instrument x constraint matrix |
| | Supply-chain-stage fit | 15 | Whether the policy reaches the stage (directly or indirectly), the instrument x stage matrix |
| | *Maturity and competitive-position fit* | *(15, reported)* | *The 0.9.0 instrument x maturity / position judgement, shown with a mismatch flag; since 0.10.0 maturity and position act through the diagnosis instead* |
| **Force (16)** | Materiality | 8 | Size or stringency relative to the gap, the price or the market (not spending alone) |
| | Reach / coverage | 4 | Share of the target market covered, or a coverage band |
| | Legal certainty / investment horizon | 4 | Legal form x duration (reversal risk moved to political durability) |
| **Delivery & discipline (24)** | Administrative capacity / accountable owner | 4 | Half: an owner is identified; half: its capacity |
| | Political durability | 4 | Half: stability record (stable / cliff risk / fragile); half: reversal risk (low 1.0, medium 0.85, high 0.65 = 1 minus the 0.9.0 penalty) |
| | Performance conditionality | 4 | Paid against measured performance, eligibility only, none; not applicable to tariffs, standards and similar tools |
| | Additionality / screening | 4 | Catalytic, partial or windfall (moved from Force; position defaults as before) |
| | Evaluation, review and exit | 4 | Half: metrics, review and adjustment; half: a scheduled taper, sunset or review |
| | Enforcement | 4 | Conditions enforced (compliance verified, clawbacks or penalties applied), provisions only, none; not applicable where conditionality is |

The six Delivery & discipline dimensions follow the Evidence Base: payment for measured performance has causal support
while sourcing and need conditions do not, and conditions bind only when enforced and durable (claim C11);
administrative capacity constrains feasible design and political durability is a separate constraint (C12); review and
exit are argued, not tested (Instrument Effectiveness Review section 3), so they keep the sibling weight and are not
weighted up. The 0.9.0 bundle sub-score (observed on 7 of 706 records) is replaced by the cell-level coherence
assessment (section 8b). Enforcement is a new evidence field, unknown until recorded, so it moves no current score.

**Binding-constraint fit** is the most important sub-score. For the cell's need vector *w* and an instrument
with fit *f(c)* (0-3) to constraint *c*:

> binding fit = max over needed constraints c that the policy targets of ( w(c) / max w ) x f(c) / 3

A perfect instrument for the most binding constraint earns all 20 points; a perfect instrument for a
constraint carrying half the binding constraint's weight earns 10. Cheap capital for a project blocked by
counterparty risk scores low however large the loan (test C).

The scales that turn evidence categories into fractions (for example `additionality: catalytic 1.0, partial 0.5,
windfall 0.15`) and the materiality bands are all in `config/industrial_policy/methodology.yml`.

### Hard caps

A large but badly targeted intervention must not score highly because it is large. The final score is capped
(the lowest applicable cap wins):

| Condition | Cap |
|---|---|
| Clearly wrong maturity or position (maturity fit 0): **0.9.0 only**; since 0.10.0 reported as a mismatch flag | 50 |
| Clearly wrong supply-chain stage (stage fit 0, or the policy does not reach the stage) | 50 |
| Both (0.9.0 only) | 30 |
| Announcement or strategy without an operational instrument | 40 |
| No identifiable objective, or no fit to any constraint the cell needs | 60 |

Caps are configurable and every triggered cap is reported with its reason.

## 4. Ontology

The analytical judgements live in editable tables, not in code (`config/industrial_policy/`).

**Binding constraints** (`constraint_families.csv`, `constraints.csv`, `subconstraints.csv`). The 21 problems
of *The Indian Handbook of Energy Transition Policies* (R. Jain, 2026), rationalised with CATF's nine systemic
bankability risks into nine families and 26 constraints, with sub-constraints for finer tagging:

| Family | Constraints |
|---|---|
| Economics & finance | high capital cost, counterparty credit risk, insurance and risk transfer |
| Demand & revenue | demand creation, missing forward markets / price volatility, unpriced externalities, split incentives |
| Technology & learning | learning-curve cost gap, technology performance risk, R&D underinvestment |
| Supply chain & trade | import dependence, below-cost import competition, external constraints, end-of-life circularity |
| Infrastructure & coordination | network coordination, first-mover coordination |
| Information & standards | information asymmetry / quality, public data gaps, behavioural inertia |
| Institutions & state capacity | state capacity and workforce, fiscal sustainability |
| Regulatory certainty & market governance | regulatory uncertainty, land / permits / consent, market design |
| Political economy & distribution | incumbent resistance, just transition |

Two constraints are added to the handbook's list because the AIB needs them: **below-cost import competition**
(split out of "import dependence": overcapacity is a different problem from concentration and calls for
different tools) and **technology performance risk** (CATF). Each constraint carries the handbook's problem
type (market failure, behavioural, state capacity, political economy, strategic objective).

**Regulatory uncertainty is a design attribute, not a coverage constraint** (NEIS decision D1, version 0.3.0).
No instrument "covers" it the way a grant covers capital cost; it is the durability and predictability of every
policy in the cell, which the certainty sub-score already judges (legal form x duration less reversal risk). It
therefore stays out of need profiles (`coverage_mode = design_attribute` in `constraints.csv`; the validator
rejects it in a profile) and the remaining weights of each affected profile were rescaled to sum to 1.

**Instrument archetypes** (`instruments.csv`). Thirty-one archetypes (interconnection and network access rules added in 0.4.0) reconciled with the handbook's 198-instrument
index and the GTA intervention types (`nipo_instrument_map.csv` maps every GTA type), each with its primary
mechanism, primary and secondary constraints, typical maturity and stage fit, failure modes and the design
features that matter. A 31st entry, *strategy or announcement*, is not an instrument; it exists so that
non-operational records are recognised and capped.

The **mechanism** decides substitution in aggregation: a capital grant and an investment tax credit share
`capex_cost_reduction`, so they do not stack.

**Technology maturity** (`maturity_stages.csv`): research / pre-commercial, pilot / demonstration, FOAK / early
commercialisation, scale-up, mature / competitive, transition / decline. It is the maturity of the **industrial
capability or market in that country**, not of the science. A lithium-ion chemistry can be technologically
mature while a country's cell manufacturing is at scale-up. IEA TRLs bound it (a TRL below 7 cannot be a
mature industry) but do not set it. The table maps the GABRIEL playbook's six stages (adopted as canonical), the
S-curve workbook's five and the handbook's five onto these six.

**Competitive position** (since 0.6.0; `competitive_positions.csv`): where the country's industry stands against
the global frontier: *leader*, *contender*, *lagging*, *absent or marginal*, *declining*. Technology maturity alone
marked every subsidy to an established industry as windfall, yet a mature industry that trails the frontier on cost
or scale can need subsidy to catch up (Japanese and Korean battery, solar and wind assembly; US batteries, solar and wind). So maturity
has two axes. Technology maturity decides technology-risk instruments (R&D, demonstration, advance market
commitments, standards, permitting, market rules). Competitive position decides cost-gap instruments (production
and investment credits, tariffs, trade remedies, content rules, export finance). Instruments that do both (capital
grants, concessional finance, equity, procurement, offtake, price floors, FOAK support, workforce) take the mean of
the two fits. Each instrument's basis and its fit at each position are in `fit_instrument_position.csv`.

Positions are derived from the AIB strategic position table by `scripts/utils/ips_assign_positions.R`: the mean of
two ratios to the cell leader, the competitive-position score and the world export share (leader >= 0.85,
contender >= 0.60, lagging >= 0.30, else absent). The score alone is compressed (many countries score 0.8-0.9, so it
made the US a leader in uranium enrichment); export share alone misreads industries that sell at home or produce
abroad (Korean battery makers). A contender with trade momentum below 0.25 is lagging (losing share), and a cell
whose technology maturity is transition is declining. Analysts can override a cell (`position_source = analyst`);
reruns keep overrides. The axis does not apply at Deployment, where the domestic industry's standing does not bear
on deployment instruments, nor where the AIB has no score (most Recovery, Geothermal and Green Hydrogen cells);
there every instrument falls back to technology maturity. When a cost-gap instrument's record gives no
additionality evidence, the position supplies a low-confidence default (leader windfall, contender partial, lagging
or absent catalytic, declining windfall). Discipline still decides the rest: a catch-up subsidy scores well only
with conditionality, exit logic and monitoring (the Delivery pillar).

**Sequencing rules** (`sequencing_rules.csv`): the handbook's gateway-versus-downstream rules (credit risk
before demand creation; demand and learning before protection; networks before deep deployment) and the
playbook's "prove before scaling".

## 5. Fit matrices

Three editable matrices on a 0-3 scale (0 poor / inappropriate, 1 weak, 2 useful / partial, 3 strong / directly
appropriate), each judgement with a written rationale, a confidence and a review status:

- **instrument x binding constraint** (`fit_instrument_constraint.csv`): long format, high-confidence pairs only.
  An unlisted pair is *not assessed* (unknown), not 0. Explicit 0s and 1s are recorded where they carry an
  argument (a grant creates no buyer; cheap capital does not make an unreliable buyer pay).
- **instrument x maturity** (`fit_instrument_maturity.csv`): every instrument at every stage.
- **instrument x competitive position** (`fit_instrument_position.csv`, since 0.6.0): each instrument's basis
  (technology, position or both) and its fit at each position.
- **instrument x supply-chain stage** (`fit_instrument_stage.csv`): every instrument at the six AIB stages.

Uncertain cells are left `null` and enter a review queue together with draft need profiles and constraints that
no instrument addresses strongly. The instrument table's primary / secondary constraints and typical fits are
checked against the matrices, so the two cannot drift.

## 6. Need profiles: what each technology x stage requires

The key analytical object (`need_profiles.csv`): for each technology x stage (optionally per country), a
**constraint need vector** whose weights sum to 1, with gateway constraints flagged. Example (rare-earth
separation, Electric Vehicles | Refining and Wind | Refining, the same physical node):

| Constraint | Weight | Gateway |
|---|---|---|
| Missing forward markets / price volatility | 0.25 | yes |
| Import dependence | 0.20 | |
| High capital cost | 0.15 | |
| Technology performance risk | 0.10 | |
| Demand creation | 0.10 | |
| Land, permits and consent | 0.10 | |
| State capacity and workforce | 0.10 | |

Version 0.3.0 holds NEIS-accepted profiles for all six stages of Batteries, Solar and Electric Grid (the US pilot
technologies). Version 0.5.0 adds draft, unreviewed profiles for all six stages of the other eight headline technologies
(Electric Vehicles, Wind, Nuclear, Gas, Oil, Coal, Geothermal, Green Hydrogen), so all 66 cells have one; rare-earth
separation serves Electric Vehicles and Wind Refining, and the SMR profile became Nuclear Deployment (judged on new
build). Coal Deployment is framed as a transition cell (just transition, incumbent resistance, market design). Each weight has a rationale and its evidence (the
S-curve workbook's risk fields, `policy_evidence.csv` rows, handbook chapters). A profile covers the whole
technology x stage cell as the HS6 master defines it (Grid | Refining is copper, aluminium, GOES and cable
materials, not GOES alone). They are drafts: the evidence is mostly US, and profiles are global unless a
country-specific profile is added. Open choices are in `docs/industrial_policy_strength_decision_sheet.md`.

**Demand base (since 0.7.0).** Most producing-stage profiles make demand creation the gateway. That holds where no
one yet buys the output, not where an established industry already does: Japanese and Korean carmakers, utilities
and shipyards buy batteries, transformers and gas equipment, so there the binding constraint is the cost gap with the
frontier. Each producing cell (Extraction to Assembly) carries a `demand_base` call in its context: *established*
scales demand creation's weight by 0.25, gives the freed weight to the cost-gap constraints in the profile (import
price competition, learning-curve cost, capital cost) and drops demand creation as the gateway, moving it to the first
cost-gap constraint only when the industry is lagging or absent (a leader or contender with buyers has no gateway); *partial* scales it
by 0.6 and keeps the gateway; blank leaves the global profile unchanged. The calls are per country and technology
with stage overrides (EV Assembly is partial in Japan and the US, where home EV demand is weak).

## 6b. Diagnosis: maturity, position and geography decide which constraints bind (since 0.10.0)

Need profiles are global for a technology x stage. A cell's own conditions decide which of those constraints actually
bind there. Since 0.10.0 three conditions act on the need vector, never on the instrument:

- **Technology maturity.** Before a technology is commercial there is no production cost curve and nothing to protect,
  so learning-curve cost, import price competition and plant capital cost bind less. These early-stage rules key on the
  technology's **frontier maturity**, the most advanced maturity any assessed economy has reached in the cell, because
  context maturity is the maturity of the capability *in the country*: a country starting a globally mature industry is
  "research" or "FOAK" at home but faces the full import-competition and learning gap. A mature technology's performance
  is proven, so technology performance risk and research underinvestment bind less (domestic maturity). A transition
  technology is at the end of its learning curve. On the current 19 sets no early-stage rule fires, since every cell has
  an assessed economy at scale-up or beyond; they matter for genuinely new technologies.
- **Competitive position** (producing stages). A leader has no learning-curve or import-price gap with the frontier. A
  declining industry is not catching up a learning curve.
- **Industrial geography** (field `geography` in contexts; optional). Three candidate rules (no domestic supplier base,
  remoteness from grid or port, resource endowment) are written but **inactive**: no geography calls exist yet.

A rule makes a constraint *less binding*: its weight is multiplied by 0.25, the factor already used for an established
demand base since 0.7.0. It also stops being a gateway. Weights are renormalised pro rata, and rules on the same
constraint do not compound. The demand-base rule (section 6) is unchanged and is part of the diagnosis. The 15 active
rules are in `config/industrial_policy/diagnostic_conditions.csv`, each with its basis (theory or expert judgement) and
source. Every cell reports the rules that fired and the weights before and after.

This replaces three uses of maturity in 0.9.0: the maturity sub-score, the maturity term in context fit, and the
wrong-maturity cap. A production credit in a research-stage cell now scores low because the constraint it addresses
does not bind there, not because a table says production credits are wrong at research stage. The Evidence Base rates
the instrument x maturity table "mostly untested" and suggests labelling it "untested design guidance" (Instrument
Effectiveness Review section 6; claim C06). The table is still shown beside each policy as the theoretical judgement.

## 7. Missing data is not zero

Every sub-score carries `score`, `max`, `observed_max`, `confidence`, `evidence`, `reasoning`, `missing_fields`
and `source`, and a status:

- **observed**: the evidence exists (a value of `none`, an observed absence, scores as the scale says);
- **partial**: one half of a two-part sub-score is known;
- **unknown**: the evidence is missing; the score is empty, never 0;
- **not applicable**: the sub-score does not apply to this instrument and leaves the denominator.

Each policy then has:

- an **observed-data score**: 100 x observed points / observed maximum (the headline);
- a **range**: lower bound with every unknown at 0, upper bound with every unknown at full marks;
- **completeness**: observed maximum / applicable maximum;
- **confidence**: the points-weighted level of the evidence (high, medium, low, insufficient);
- a **display status**: *insufficient evidence* when a required sub-score is unknown (binding constraint,
  maturity or stage) or completeness is below 50%; *incomplete* below 80%; else *complete*.

Fit is often observable from the ontology alone (the archetype, the cell's need and maturity), while Force and
Delivery need evidence about the policy. NEIS decided (F1) that a headline may rest on Fit alone; such a record
shows low completeness and a wide range beside its headline, and its weak Force evidence lowers its contribution
to the cell. Nothing is imputed.

## 8. Aggregation to a cell

A cell's strength is **not** a count, a sum of policy scores, a sum of dollars or an average. It is the
need-weighted coverage of the cell's constraints:

1. **Contribution** of policy *p* to constraint *c*:
   *e(p, c) = f(c)/3 x context fit x strength x cap ratio*, where *f(c)* is the instrument's fit to *c* (0 if the
   policy does not target *c*), context fit is the mean of the maturity and stage fit fractions (0 if either is
   clearly wrong), strength is the policy's Force + Delivery points over their observed maximum, and the cap
   ratio carries the policy's caps.
2. **Redundancy**: within a constraint, policies sharing a mechanism are substitutes; only the largest
   contribution counts. Five near-identical tax credits give the coverage of the best one (test G).
3. **Complementarity**: across mechanisms, coverage combines as *C(c) = 1 - prod(1 - e)*: complementary
   instruments add, with diminishing returns.
4. **Strength** = 100 x sum over c of *w(c) x C(c)*. A finance + demand + infrastructure bundle beats any of
   its parts where all three matter (test H).
5. **Gateway constraints**: while any gateway constraint is covered below 25%, the cell is capped at 50. A
   strong policy on a secondary constraint cannot compensate for an unaddressed binding one.

The same calculation with unknown factors at 0 and at their maximum gives the cell's range. Each cell reports:
strength and range, Fit / Force / Delivery (contribution-weighted), coverage by constraint with the policy
behind it, critical uncovered constraints (need weight >= 0.15, coverage < 30%), duplication, possible
over-support (high coverage of a low-need constraint), off-need policies, sequencing warnings, negative
spillovers from policies aimed elsewhere (a tariff raising deployment costs), and the full contribution trace.

*Alternatives considered*: the minimum coverage across binding constraints (too harsh, one gap zeroes the
cell); a plain weighted sum of policy scores (rewards volume); a Shapley-style attribution (more defensible
attribution, much harder to explain). The noisy-OR with mechanism groups is the simplest rule that passes tests
G and H.

**Since 0.10.0** two things change in aggregation. First, context fit is the stage fit alone, since maturity acts
through the diagnosis. Second, within one constraint the coverage is the **best contribution, whatever its
mechanism** (`revision.combine_within_constraint: max`). Two different instruments on the same constraint no longer
add. Complementarity is credited only where instruments cover *different* constraints, through the need-weighted
sum. Step 3 above is therefore 0.9.0 behaviour. The Evidence Base has no empirically established positive
complementarity between two policies, and stacking on the same margin lowered returns in the one structural test
(INT-003; claim C07; P-interaction_effects: "do not assume positive complementarity by default").

## 8b. Coherence (since 0.10.0)

Coherence is assessed at the cell, from the policies actually in it, and reported beside strength. No rule changes
strength: no interaction effect has been measured (P-interaction_effects is a data gap). The rules are in
`interaction_rules.csv`:

| Rule | Type | Basis |
|---|---|---|
| Protection on an upstream stage of the same technology while this stage is supported | negative interaction | empirically established (INT-001, INT-005; IER query 5) |
| Content rule in auction-procured deployment | negative interaction | empirically established (INT-006) |
| Output subsidy with a tariff on the same product | negative interaction | hypothesis (INT-010) |
| Export controls with support for the same suppliers | negative interaction | hypothesis (INT-034) |
| Output support with upfront support | substitution | empirically established (INT-007) |
| Several subsidies each covering at least 15% of one constraint | overlapping support | mechanism with evidence (INT-003, INT-039) |
| Credits on top of a binding mandate | overlapping support | associational (INT-027) |
| Feed-in tariff under a carbon cap | overlapping support | hypothesis (INT-028) |

Each cell gets a class: documented conflict, possible conflict (hypothesis), overlapping or substitute support, no
documented interaction, one record, or no records. Same-mechanism duplication is still flagged as in 0.9.0.

## 8c. Gateway requirements (since 0.10.0)

The five fixed before/after sequencing rules are replaced by conditions an instrument needs to work, checked for every
record (`gateway_requirements.csv`). Each is met, unmet or unknown, carries the Evidence Base basis behind it, and is
reported, not scored:

| Requirement | Applies to | Met when | Basis |
|---|---|---|---|
| Protection needs demand | tariffs, trade remedies, content rules | demand base established or partial, or demand creation covered >= 25%, or not needed | necessary, not sufficient (SEQ-002) |
| Protection needs learning potential | same | maturity pilot, FOAK or scale-up | one structural study per sector (SEQ-003); the literal order "learning before protection" is contradicted |
| Restriction needs capacity | same + export / investment controls | an industry exists (not absent) or capital or production support is in the cell | structural (SEQ-008; C08) |
| Deployment support needs network access | price floors, credits, mandates, procurement at Deployment | network coordination covered >= 25%, or not needed | implementation experience only (SEQ-017, SEQ-022); no corpus test |
| Public credit needs verifiable revenue | concessional loans, guarantees, equity | demand creation or forward-market risk covered >= 25%, or demand base established, or not needed | descriptive audit (INT-012); reverses the old "credit before demand" |
| Volume support needs a proven technology | production and investment support, procurement, mandates | maturity FOAK or later, or performance risk covered >= 25% | historical, contested (SEQ-005) |
| Stockpile prerequisites | strategic stockpiles | release rules, demand data and sustained funding recorded | audit (INST-009) |

The 25% threshold is the 0.9.0 sequencing threshold. The need-profile gateway cap (section 8, step 5) is unchanged.

## 8d. International interoperability (since 0.10.0)

For the 17 assessed economies in the AIB trusted network (all G20 sets except China and Russia), each cell reports
where its policies may reinforce or undermine capabilities that trusted partners hold. A partner is "strong" in a
cell if its competitive position there is leader or contender (`interop_rules.csv`):

- a content rule that does not admit partners, where a partner is strong in the cell or upstream: *may undermine*
  (IOP-018, causal; IOP-004, structural);
- heavy support (intensity >= 40) for a lagging or absent industry where a partner is strong: *may undermine*, a
  subsidy race risk (IOP-005, structural; IOP-019, descriptive);
- deployment support without a content rule, where partners are strong upstream: *reinforces* partner suppliers
  (IOP-003, IOP-002, structural);
- export and investment controls: *alignment-dependent* (IOP-016, one causal study);
- tariffs and trade remedies: *depends on target* until the record says whom they fall on.

Nothing here assumes that coordination improves outcomes: the Evidence Base finds that untested (claims C13, C14,
both low). The partner set is limited to the assessed economies, so strong partners outside the G20 are not seen.

## 9. Policy Gap

> Policy Gap = normalised Strategic Need x (1 - Policy Strength / 100)

Strategic need is the AIB's own score (`supply_chain_need` for producing stages, `deployment_need` for
Deployment & Use, both 0-1), joined from the strategic position table; this module does not change how it is
computed. Quadrants (need high at 0.67, the decision framework's threshold; strength high at 60):

| Strategic need | Policy strength | Reading |
|---|---|---|
| High | Low | Major policy gap |
| High | High | Priority relatively well supported |
| Low | Low | Limited need for intervention |
| Low | High | Possible over-support / misallocation |

## 9b. Competitiveness gap (since 0.8.0)

The policy gap weighs strength against AIB strategic need. It cannot tell a cell that is weak because it needs no
support from one that needs support and lacks it. The competitiveness gap does that for producing cells (Extraction to
Assembly) with a competitive position:

- **Required strength** = a level by position (leader 25, contender 45, lagging 70, absent 85, declining 15) x the
  intent implied by the AIB strategic choice (catch up, preserve and accelerate 1.0; secure, partner, watch and not
  assessed 0.3). Secure and partner cells aim at supply security, which the AIB policy gap measures; support above
  their requirement is classed *security-led*, not *beyond need*. A lagging industry the country means to keep needs a strong package; one it plans to
  source from partners needs much less.
- **Competitiveness gap** = max(0, required - strength); **excess** = strength - required.
- **Class**, in order: *security-led* or *beyond need* (excess >= 20), *not needed* (required < 35), *needed but missing* (gap >= 30),
  *partly met* (gap >= 10), *roughly met*.

The required levels are normative starting points, not estimates. NEIS should calibrate them, for example against the
measured strength of packages that achieved catch-up (Korea's battery industry in the 2010s, China's solar and
batteries). A cell with no policy records counts as strength 0 here.

## 9c. Support intensity (since 0.9.0)

Strength measures how well the instruments in force cover what a cell still needs. A world-leading industry needs
little, so the grants, cheap credit and export rebates it receives score low on fit (maturity and position fit 1 of 3,
additionality "windfall") and its strength is low even when support is heavy. China's first run scored 10.8, below
the UK. Strength is right to say those subsidies address little the cell needs, but a reader also needs to see how much
support there is. Support intensity shows that, beside strength and never mixed into it:

- **Per record** i = 0.6 x reach (indirect 0.5) x mapping confidence (high 1, medium 0.8, low 0.5) x coverage band
  (the same scale as the coverage sub-score) x legal form (the certainty scale; an announcement counts 0) x status (in
  force or awarded 1, signed 0.8, announced 0.25). An unknown factor counts 0.5. One direct, high-confidence,
  market-wide statutory instrument in force gives 60.
- **Cell intensity** = 100 x (1 - product over mechanisms of (1 - the strongest record's i in that mechanism)): the
  same no-stacking rule as coverage, so ten grant programmes count as one grant mechanism; different mechanisms (grants,
  credit, procurement, border measures) add with diminishing returns.
- **Not used**: fit to needs, maturity, position, additionality, materiality and design quality. Restrictions recorded as
  spillovers never count. Known dollar values are shown (whole records, not split across cells) but not scored; few
  records have them and they are not comparable across countries.
- **Support pattern**: *heavy, covers the remaining needs* (intensity >= 40, strength >= 25), *heavy, weak fit*
  (intensity >= 40, strength < 25: usually a leading industry, or support aimed at other constraints), *light*, *none*.

Intensity is about breadth and legal weight, not money. It inherits the record base, so a country whose support is
mostly unrecorded (land, credit and local-government equity in China) still reads low.

## 10. Evidence layer: fit is not effectiveness (since 0.10.0)

Fit is a theoretical claim: this mechanism addresses that barrier. The Evidence Base supports matching instruments to
barriers in general (claim C05, moderate, the highest confidence of its 14 claims), but says little about which
instrument works better for which barrier. Each record in a cell therefore reports, beside its fit:

- the Evidence Base category for its instrument x the constraint where it contributes most (evidence gap, theoretical
  only, adverse, null, mixed, conditional, supported), computed by the Evidence Base's own rule twice: over all
  findings, and over single-instrument policy cases only (findings that can be attributed to the instrument);
- the number of studies and causal or structural findings;
- whether any finding was observed at the cell's maturity.

The cell reports the share of its coverage resting on instruments whose evidence is favourable only, contested or
negative, theory only, or absent. None of this enters strength. A gap means a gap in a purposive, AI-provisional
corpus, not evidence of failure. No Evidence Base parameter is used (none of the 31 is approved for modelling). The
snapshot is pinned to an Evidence Base commit (`data/reference/industrial_policy/evidence/evidence_meta.yml`) and rebuilt
with `scripts/utils/ips_evidence_snapshot.R`.

## 10a. Confidence

Confidence travels with every number: per evidence item, per matrix judgement, per need weight, per sub-score
(the lowest of its inputs), per policy (points-weighted) and per cell (the lower of the policies' and the need
profile's). A cell can show a high score with low confidence; the prototype shows both.

## 11. Known limitations

- **Draft judgements.** The matrices and need profiles are first drafts by the module author from the NEIS
  sources; they need NEIS review before any score is used.
- **Record-set completeness is unknown.** An empty cell means "no records in this set", not "no policy".
  NIPO has no deployment policies, and no source lists every policy of a country in a cell.
- **NIPO gives Fit, not Force or Delivery.** A NIPO record yields the archetype, dates, values and HS6 cells;
  binding constraint, conditionality, monitoring, capacity and exit logic must be extracted from the measure's
  text (an LLM may structure the evidence; the score stays rule-based).
- **Materiality denominators** (cell market size, cost gaps, unit prices) are not yet joined, so most
  materiality comes from analyst bands at low confidence.
- **Maturity is a judgement per cell**, not yet derived from data.
- **One instrument per record.** Packages are split into records sharing a `package_id`; bundle design is
  evidence on each.
- **Spillovers are recorded, not scored.**
- **Fit is partly a function of the ontology.** A badly specified need profile moves every score in the cell;
  the pilot must test need profiles as hard as policy scores.
- **The bundle sub-score and the cell aggregation both see bundles**, from different angles (designed intent vs
  realised coverage). The pilot should check this is not double counting.

## 12. US pilot and calibration plan

The next phase scores US policy for 5-8 technologies across all six stages, then compares with expert
judgement. US policy is **not** ground truth: the pilot is for calibration and falsification.

1. Select technologies (suggested: batteries, solar, electric grid, EVs / rare earths, nuclear, wind).
2. Build need profiles for each technology x stage and settle the review queue.
3. Assemble US records (NIPO US rows enriched with structured evidence; IRA / OBBBA credits; DOE, DoD, EXIM
   programmes; trade measures from the TRI and AD/CVD work).
4. Score with methodology 0.1.x.
5. Experts review a stratified sample in the review sheet (`data/processed/industrial_policy/review_template.csv`):
   `expert_score`, `expert_comments`, a controlled `disagreement_reason` (wrong constraint mapping, need weight,
   fit matrix value, maturity, materiality threshold, evidence, aggregation rule, cap rule), a
   `recommended_adjustment`, `review_status`, `reviewer`.
6. `ips_compare_reviews()` reports agreement by sub-score and by reason; adjust weights, matrices, thresholds,
   aggregation rules and bands.
7. Freeze a methodology version (1.0.0) and only then apply it internationally.

## 13. Methodology version

`methodology_version` (now **0.10.0**) is in `methodology.yml`. Every output carries it. A fingerprint of all files
in `config/industrial_policy/` is recorded per version in `versions.csv`; the build and the tests refuse to run
when the files change without a recorded version, so ontology or matrix edits cannot silently alter outputs.
Historical scores are reproduced by checking out the commit of their version.

## Effectiveness (not scored)

`effectiveness_metrics.csv` lists the planned ex-post metrics (security: concentration, import dependence,
qualified suppliers, inventory, allied diversification; competitiveness: productivity, cost gap, utilisation,
value added, supplier depth, exports, private investment, market share; deployment: adoption, prices, project
completion, lead times, infrastructure; innovation: demonstration milestones, learning rate, patents,
commercialisation, follow-on capital) with candidate sources in the repo. Every cell carries an empty
effectiveness table. Policy Strength is an ex-ante judgement; no causal effect is assigned.

## Sources

- R. Jain, *The Indian Handbook of Energy Transition Policies* (draft, May 2026): the 21 problems, five problem
  types, eight diagnostic questions, instrument index, Section B on bundles and sequencing.
- NEIS, *GABRIEL Framework Playbook* (March 2026): S-curve stages and best-fit tools, CATF systemic bankability
  risks, design-quality criteria, weakness tags.
- NEIS, *Master policy S-curve components (audited)* workbook: component S-curve stages, existing and missing
  policies, risk severities.
- Repository evidence: `data/reference/partnership_evidence/policy_evidence.csv`.
