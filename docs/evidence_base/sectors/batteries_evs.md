# Sector evidence review: batteries and electric vehicles

**Status: AI-provisional; not researcher-verified.** Evidence Base v0.1.0 (2026-12-09), purposive seed corpus of 57
studies, not a systematic review. Findings are `source_checked` (independent AI second pass) unless marked
**(draft)** = `draft_extraction`, not yet checked, or **(abstract-only)** = `abstract_reviewed`, read from the abstract
only. Both marked kinds are weaker evidence. Design labels: QE = quasi-experimental, STR = structural model,
ASSOC = associational, DESC = descriptive, MOD = modelled/calibrated simulation, TH = theory, QUAL = qualitative.

## 1. Scope

Sub-topics: (a) learning and cost decline in cell manufacturing; (b) consumer purchase subsidies (pass-through,
elasticity, cost per added vehicle); (c) charging infrastructure; (d) local-content and supplier-eligibility rules
(whitelists, foreign-entity rules, critical-mineral content conditions); (e) public finance for vehicle and battery
manufacturing; (f) innovation: price signals versus R&D grants; (g) cross-border leakage of subsidy benefits;
(h) supply-chain disruption. Upstream minerals are covered in `critical_minerals_rare_earths.md`.

## 2. What the corpus contains

Sector-specific evidence comes from five studies and 19 findings.

| Study | Design | Findings | What it measures | Outcome type |
|---|---|---|---|---|
| Barwick et al. (2025) | STR (global battery supplier and EV demand model, 2013-2020) | barwick2025drive-f1 to f6 | Learning, subsidy x learning interaction, leakage, China's whitelist | Cost, deployment, welfare |
| Muehlegger and Rapson (2022) | QE (DiD/IV, two California districts) | muehlegger2022subsidizing-f1 to f4 | Means-tested EV purchase subsidy | Prices, deployment, fiscal cost |
| Li et al. (2017) | STR | li2017market-f1 to f3 **(abstract-only)** | Federal EV credit vs charging subsidy | Deployment |
| Aghion et al. (2016) | ASSOC (firm patent panel, global auto) | aghion2016carbon-f1 to f5 | Fuel prices and R&D subsidies vs clean patents | Patenting (innovation proxy) |
| GAO (2015) | DESC (audit) | gao2015doe-f4 **(draft)** | ATVM loan programme cost | Net fiscal cost |

Nothing in the corpus evaluates US manufacturing credits (45X), the 30D critical-mineral and component conditions,
foreign-entity-of-concern rules, gigafactory incentive deals, battery recycling support, or workforce programmes.
There are no quasi-experimental studies of battery *manufacturing* policy at all; the only QE evidence is on consumer
demand in one US state.

## 3. What the evidence says

**Learning.** The one structural estimate of supplier-level learning finds that doubling a supplier's cumulative
output cuts its battery cost by about 7.5 percent, far below aggregate industry learning curves, yet learning still
explains about 35 percent of the 2013-2020 cost decline [barwick2025drive-f1, draft]. The estimate falls from 13 to
7.5 percent as controls are added, and learning from rivals is small and imprecise [barwick2025drive-f2, draft]. So the
corpus supports *some* firm-internal learning, but the headline number is unchecked and specification-sensitive.

**Purchase subsidies.** Under a means-tested point-of-sale incentive, pass-through to buyers was statistically
indistinguishable from 100 percent and demand was elastic (about 15 percent more zip-level EV sales per $1,000;
elasticity about -3.9) [muehlegger2022subsidizing-f1, muehlegger2022subsidizing-f2] (Muehlegger and Rapson 2022, QE).
The same authors project that reaching California's 2025 target by subsidy alone would cost upwards of $9-14 billion
and suggest mandates or feebates instead [muehlegger2022subsidizing-f3, draft, MOD]. Activity effect: yes. Cost
effectiveness and additionality relative to broad credits: not tested here. The test for design differences between
the two districts is underpowered [muehlegger2022subsidizing-f4, draft].

**Subsidies and learning together.** In Barwick et al.'s model, subsidies alone raise cumulative global EV sales by
about 30 percent; with learning, the combined effect is about 170 percent, 60 percent more than the sum of the parts
[barwick2025drive-f3] (STR; no uncertainty bands). This is the only quantified interaction effect in the sector.

**Charging versus purchase credits.** An equal-cost charging subsidy is reported to be more than twice as effective
as the federal purchase credit in the 2011-2013 launch phase [li2017market-f3, abstract-only], with network effects
stronger on the EV-demand side [li2017market-f1, abstract-only]. About 40 percent of 2011-2013 sales are attributed to
the credit [li2017market-f2, abstract-only]. None of this has been read in full text.

**Local content.** China's battery whitelist raised Chinese welfare by about $3.7bn (mostly supplier profit) while
Chinese consumers lost, other regions lost about $5.9bn and the global net effect was about -$2.2bn
[barwick2025drive-f5]. The same policy applied in 2021-2024, after the learning curve flattened, would have been a net
loss for China [barwick2025drive-f6] (STR, extrapolation to 2025).

**Leakage.** US subsidies of about $13.1bn yielded about $16.5bn of global net gains, 49 percent kept by the US and
Canada and 28 percent going to Japanese and Korean suppliers; Europe kept 26 percent of gains from its own subsidies,
China about 93 percent [barwick2025drive-f4] (STR). The authors' welfare accounting is not a test of security
benefits.

**Innovation.** Higher tax-inclusive fuel prices are associated with more clean and fewer dirty auto patents
[aghion2016carbon-f1, aghion2016carbon-f2], while public R&D for efficient transport shows no significant association
with clean patenting, only with "grey" combustion-efficiency patents [aghion2016carbon-f3] (ASSOC; the null may be
measurement error in country-level budgets). Path dependence in firms' patent stocks is strong [aghion2016carbon-f4].

**Manufacturing finance.** The ATVM loan programme's estimated subsidy cost fell from about $3.2bn to about $0.4bn,
driven by one borrower's credit upgrade [gao2015doe-f4, draft] (DESC). That shows high variance in a five-loan
portfolio, not systematic performance or additionality.

## 4. Contradictions and tensions

* **Learning size.** Firm-level battery learning of 7.5 percent per doubling [barwick2025drive-f1, draft] is far below
  the industry learning rates that NEIS-style "deployment drives cost" arguments usually assume. The PV evidence does
  not help settle it (see section 5).
* **Leverage of purchase credits.** Elastic demand [muehlegger2022subsidizing-f2] coexists with a high projected
  programme cost [muehlegger2022subsidizing-f3, draft] and with abstract-level evidence that infrastructure spending
  had more leverage [li2017market-f3, abstract-only]. A cited lead (Xing et al. 2019, outside corpus, not
  extracted) reportedly finds many credit-induced buyers would have bought fuel-efficient cars anyway, which would cut
  the emission and adoption gains counted in Li et al.
* **Whitelist timing.** The same instrument is domestically positive in one phase and negative in the next
  [barwick2025drive-f5, barwick2025drive-f6]. Any claim that local content "works" or "fails" for batteries without a
  stage-of-learning qualifier is not supported.

## 5. Transferability test

| General finding | Transfers to batteries/EVs? | Why |
|---|---|---|
| Non-refundable tax incentives have no detectable effect on firms with no taxable income [zwick2017tax-f3, draft] (Zwick and Mahon 2017, QE) | **Likely yes** | The mechanism is tax mechanics, not sector-specific. New battery JVs and start-ups often have no current tax liability, so refundability or transferability decides whether a credit binds. Untested for 45X directly. |
| Small firms respond strongly, large firms weakly [zwick2017tax-f2; criscuolo2019causal-f2, draft] | **Partly** | Battery cell capacity is built by very large firms, implying high deadweight on the intensive margin. But gigafactory siting is a lumpy extensive-margin choice under policy-created demand, which neither study measures. |
| Firm-specific incentive deals: cost per job $11,500-$858,000, spillovers negative in about 40 percent of cases [slattery2020evaluating-f4; greenstone2010identifying-f4] | **Yes, as a caution** | Battery plants in the US are typically won through state megadeals of exactly this form; the evidence is about the deal form, not the technology. No study of a battery-plant deal exists in the corpus. |
| Strict rules of origin redirect sourcing only when the preference margin is large and no value-added alternative exists [conconi2018final-f1, conconi2018final-f2, draft] | **Plausibly** | The mechanism maps onto 30D component and mineral conditions, where the preference margin is the credit itself. A lead (Head, Mayer and Melitz 2024, outside corpus, not extracted) reports strict rules can push firms out of preferences altogether. |
| Demand subsidies induce innovation that leaks abroad [gerarden2023demanding-f2, gerarden2023demanding-f3, draft] | **Plausibly** | Barwick et al. independently find leakage of subsidy gains (not innovation) through battery supply chains [barwick2025drive-f4]. Two sectors, two structural models, same direction; the Gerarden leakage finding is a draft extraction, and the Barwick finding concerns gains, not innovation. |
| PV: routine learning-by-doing explains only about 7 percent of 1980-2012 cost decline [kavlak2018evaluating-f2] | **No** | Kavlak's decomposition is an accounting exercise for crystalline-silicon modules; Barwick's structural estimate for batteries attributes about 35 percent to learning [barwick2025drive-f1, draft]. Different method, technology and period. |
| Shipbuilding: no learning, entry subsidies wasteful [barwick2025industrial-f6, barwick2025industrial-f4] | **Learning: no. Entry subsidies: plausibly yes** | Battery learning is positive in the corpus, so the shipbuilding null does not transfer. The excess-capacity mechanism of entry subsidies plausibly does (battery cell overcapacity), but the corpus has no battery evidence on it. |
| Short-run substitution of disrupted specialised inputs is near zero (elasticity about 0.2) [boehm2019input-f2, draft] | **Plausibly** | Boehm et al. study Japanese auto and electronics affiliates in 2011; cathode, anode and separator inputs are similarly specific. Horizon is months, not years. |

## 6. Gaps and leads

* No evaluation of manufacturing-side instruments (45X, 48C, DOE battery grants, state megadeals for cell plants).
* No evidence on whether US EV demand policy built domestic cell or component capability (claim C09), as opposed to
  imports.
* Charging: only abstract-level evidence. Lead: Springel (2021) on Norwegian charging-station versus purchase
  subsidies (outside corpus, not extracted).
* Distribution: Borenstein and Davis (2015) on the income incidence of US clean-energy credits (citation lead, not
  extracted).
* Cost-decline leads in `candidates.csv`: "Re-examining rates of lithium-ion battery technology improvement and cost
  decline" (2021) and "Determinants of lithium-ion battery technology cost decline" (2021) (outside corpus, not
  extracted).
* Full-text extraction of Li et al. (2017) is the highest-value single step for this sector.

## 7. Bottom line

The corpus supports three provisional, conditional statements: EV demand responds to well-targeted purchase
subsidies in the short run (QE, one US state); supplier learning in batteries exists but is smaller at the firm level
than aggregate curves imply (STR, unchecked); and both subsidy benefits and local-content costs cross borders (STR).
It contains no evidence on whether US battery manufacturing support is effective, additional or net-beneficial.

## 8. Additions after waves 2-3 (2026-12-10)

After waves 2-3 the battery/EV-tagged corpus is 35 studies (143 findings, 33 causal; counts include multi-sector
studies). Same marking conventions as above. See also `../US_POLICY_EVIDENCE_REVIEW.md`.

**US EV demand credits now have national structural evidence.** The IRA credits returned about one dollar of US benefit
per public dollar relative to no credits [allcott2024effects-f4] (STR), below one at a 1.4 marginal cost of funds
[allcott2024effects-f7, draft]; roughly three-quarters of recipients were inframarginal [allcott2024effects-f2,
draft]. The unconditioned commercial-lease credit (45W) let the subsidy reach vehicles that had failed the content
rules [allcott2024effects-f1] (QE), and Buy American conditions reduced environmental benefits
[allcott2024effects-f6] (STR). For the pre-IRA credit, about 70 percent of buyers were inframarginal and the benefit was
regressive, while income-targeted designs kept sales roughly unchanged at lower cost [xing2021what-f2, f5, draft] (STR).
Credits scaled to battery capacity performed best among attribute designs, and China's range notch led firms to
downsize vehicles [barwick2024attributebased-f2, f3, abstract-only] (STR). Modelled EV-credit abatement costs exceed
mean social-cost-of-carbon values [bistline2025inframarginal-f5, draft] (MOD).

**Manufacturing support: activity only.** Announced cell capacity for 2025 was several times projected demand
[allan2026us-f3, draft] (DESC); by Q3 2026 battery manufacturing capex was down 43 percent year on year
[tavarez2026clean-f2, draft] (DESC). 45X and 48C still have no effectiveness evaluation; audits cover
administration only [tigta2024review-f1, draft; irs2025certifications-f1, draft].

**Rules of origin.** Raising USMCA auto content requirements reduced preference use and, in the authors' model, does
little for regional parts employment (a Laffer curve for content rules) [head2024laffer-f1 to f3, draft;
head2024laffer-f4, abstract-only] (STR/DESC).

**Charging.** NEVI produced 384 open ports in 3.5 years; grid connections and transformers were binding
[gao2025electric-f1, f3] (audit; implementation evidence, not effectiveness).

**Upstream.** Indonesia's nickel ore ban raised domestic value added in steel-intensive exports but shrank firms, and
generated no domestic battery demand [kee2025nickel-f1, f2; kee2025nickel-f5, draft] (QE; see the minerals review).

**Contradictions.** Domestic-content conditions raise US producer surplus but cut climate benefits
[allcott2024effects-f4, f6]; the side door through 45W shows conditions bind only if every channel carries them.

**Transferability.** Allcott et al. and Xing et al. are US-specific but transfer as design lessons to any
content-conditioned demand subsidy. Inframarginal shares should rise as EV market share rises. The Indonesian case
depends on a dominant ore position.

**Revised bottom line.** The corpus now supports, provisionally: US EV purchase credits raised adoption but mostly paid
inframarginal buyers, and their content conditions traded climate benefit for producer surplus and were partly undone
by an exempt channel. It still contains no evidence that US battery manufacturing support is effective or additional.
