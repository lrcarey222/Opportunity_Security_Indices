# Brazil state subsidy ledger: methodology (draft, 2026-12-07) — PARTIAL

State (and a little municipal) support for energy and critical-minerals industrial policy at subsidy value, added to
the federal ledger as a "Brazil incl. subnational (partial)" bar (`scripts/53` adds any `<iso>_sub` ledger to its parent
and labels ledgers in `partial_sub` as partial). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py bra_sub`), `config/bra_sub_subsidies/ratios.csv` and
`overrides.csv`, and `scripts/52_build_country_subsidies.R --country bra_sub`.

**Why partial.** State ICMS breaks are the main channel, but only Rio Grande do Sul publishes item-level values that
could be read. São Paulo's item-level tables load by script (a manual download would be the biggest single
improvement); Rio de Janeiro's tax portal blocked this machine (its ICMS relief on oil and gas equipment is likely
billions of reais a year); Bahia's planning site was unreachable; Minas Gerais and Goiás publish totals only; Santa
Catarina's annex is a scrambled PDF; Paraná's download failed. Named packages (BYD in Bahia, GWM in São Paulo, Minas
Gerais lithium, Stellantis Goiana, Northeast wind factories) have no published values. **The bar therefore understates
state support substantially.**

## Sources

`data/reference/bra_sub_subsidies/awards_source.csv`: 90 researched rows (Rio Grande do Sul open data on tax benefits by
legal item, state budget annexes, state-bank reports, São Paulo IPVA estimates); research notes in `research_summary.md`
and `ratios_evidence.md`. 20 rows are memos with no amount.

| Block (BRL, 2018-2025) | Coverage and ratio |
|---|---|
| Rio Grande do Sul ICMS | Biodiesel presumed credit (4.6bn), Convênio 101/97 wind and solar equipment exemption (1.7bn, split wind / solar), Convênio 16/2015 distributed generation (0.13bn; looks low against a multi-GW fleet), small hydro and transformers; FOMENTAR / FUNDOPEM credits used by vehicle makers (1.5bn, non-EV transport); refining presumed credit and REPETRO-SPED ICMS (0.65bn, fossil) |
| State-bank loans | BRDE, Desenvolve SP, BDMG energy lending (1.9bn face): mostly BNDES / FNE on-lending, so the concession is federal (3%); Desenvolve SP's own green line 10%, municipal lines 5% |
| EV purchase incentives | São Paulo hybrid IPVA relief 2025 (state estimate), Federal District 2025 (fleet x assumed value x 3.5%), São Paulo city IPVA refund |
| Other | Bahia's repurchase of the Ford Camaçari site for BYD (upper estimate), Ceará Pecém hydrogen hub area |

## Results (2021-2025, share of GDP)

Brazil incl. subnational (partial): **0.322% of GDP, 0.149% net** (federal only 0.310% / 0.139%). Deployment and
not-stage-specific segments rise slightly; non-EV transport and fossil grow with Rio Grande do Sul's vehicle and refining
credits.

## Gaps

São Paulo, Rio de Janeiro, Bahia, Minas Gerais, Goiás, Paraná, Pernambuco, Ceará and Santa Catarina ICMS items; REPETRO
ICMS in RJ, ES and SP; named firm packages; IPVA EV relief outside São Paulo and the Federal District; Badesul, AgeRio
and Desenbahia volumes; state interest-equalisation outlays.
