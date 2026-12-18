# Chinese import competition and innovation: why the studies disagree

Draft AI synthesis (2026-12-15). Numbers are traced in `data/evidence_base/studies/` and
`data/capability_space/literature/links_competition.csv`. Neutral on whether competition or protection is good.

## The two headline results

- **Europe, positive.** Bloom, Draca and Van Reenen (2016; `bloom2016trade`) find that across 12 European
  countries (1996-2007) a 10 percentage point rise in the Chinese import share goes with about 3.2 percent
  more patenting at the firm level, plus more IT and higher TFP. The textile-quota instrument gives larger
  estimates, but only for textiles and clothing (links competition-07, -08).
- **United States, negative.** Autor, Dorn, Hanson, Pisano and Shu (2020; `autor2020foreign`) find that for
  US listed firms (1991-2007) each percentage point of Chinese import penetration lowers relative patenting
  by about 1.2 points, and R&D falls roughly one-for-one (links competition-11, -12).

## Why they can both be right

Shu and Steinwender (2019; `shu2019impact`) find effects positive in emerging economies, largely positive
in Europe, and mixed in the US and Canada, and note that no study has tested why. Candidate explanations:

1. **Where firms start relative to the frontier.** In Aghion et al. (2005; `aghion2005competition`), more
   competition raises innovation where firms are neck-and-neck and lowers it for laggards, giving an
   inverted U overall. Aghion et al. (2009; `aghion2009effects`) find that foreign entry raises incumbent
   productivity growth near the frontier (about 2 pp per SD of entry) and much less far from it (about
   0.6 pp). In both the US and Europe, initially weaker firms do worst: the US patent declines are larger
   for weaker firms, and in Europe low-tech firms shrink and exit (`bloom2016trade-f3`).
2. **Starting level of competition.** Shu and Steinwender suggest US industries may already sit on the
   right-hand, falling side of the inverted U. This is untested.
3. **Factor-market frictions.** In the "trapped factors" mechanism (Bloom et al.), competition lowers the
   opportunity cost of redeploying labour that firms cannot easily shed. That fits frictional European
   labour markets better than US ones.
4. **Measurement.** Patents vs R&D, counts vs citations, EPO vs USPTO, firm vs industry level. Without
   sector controls, US patent estimates pick up pre-trends in computers and chemicals
   (`autor2020foreign-f3`); Chakravorty et al. (cited by Shu and Steinwender) find null counts and positive
   citation-weighted effects.
5. **Selection vs within-firm change.** Part of the aggregate gain is reallocation (Melitz 2003 theory;
   Pavcnik 2002, Chile). In US plants, low-wage import exposure raised plant death, with survival tilted
   toward capital-intensive plants, not higher-TFP ones (`bernard2006survival`). Rising aggregate
   productivity can coincide with exit and job loss.

## Capability as a buffer

Hombert and Matray (2018; `hombert2018innovation`) ask whether firms with more accumulated R&D cope better.
Moving from the 25th to 75th percentile of R&D stock offsets about half of the sales-growth loss from a
one-SD China shock, via product differentiation. This is compatible with Autor et al.: competition can cut
new innovation on average while existing capability protects those that have it.

## Inputs are a separate channel

In Indonesia, cheaper imported inputs raised importers' TFP far more than output competition did
(`amiti2007trade`); Shu and Steinwender report a similar cross-country pattern, with few US studies.

## What this implies, and does not imply, for US autos and EVs

**Implies:**

- The expected sign depends on **distance to the frontier** in each capability. Near the frontier
  (perhaps vehicle design and integration), escape-competition responses are more plausible; where US
  firms lag (perhaps cell chemistry, cost-down process engineering, EV software), the evidence points to
  discouragement and exit. These positions must be measured, not assumed.
- Heterogeneity matters more than the average: stronger firms tend to upgrade, weaker ones shrink.
- Exit and reallocation are documented channels; whether they destroy capability is not answered here.

**Does not imply:**

- That autos will respond like these samples. None identifies auto effects; most variation is pre-2008
  labour-intensive goods and electronics, while Chinese EV competition is capital- and technology-intensive.
- That protection raises innovation. The US negatives are competition shocks, not tariff studies; tariffs
  on competitive sectors are associated with lower TFP in China (`aghion2015industrial`), and input-tariff
  evidence points the other way.
- That local foreign plants act like imports: frontier foreign entry differs from import penetration
  (`aghion2009effects`).

## Open questions

Where do US auto and EV segments sit on the competition curve? Do the US-Europe differences persist after
2010? Is there any auto-specific identification (for example, the 1980s Japanese VER period)?
