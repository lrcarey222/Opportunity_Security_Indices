# Korea subsidy ledger: methodology (draft, 2026-11-29)

Korean national support for energy and critical-minerals industries at subsidy value, on the same method and engine
as the Australian and Japanese ledgers (`docs/aus-subsidy-ledger-methodology.md`, `docs/jpn-subsidy-ledger-methodology.md`;
CEEPR RC-2026-10). CEEPR does not cover Korea.

## 1. What is counted

As for Japan: grants and tax benefits at full value when awarded; loans, guarantees and equity at their below-market
part only; production-contingent contracts at what has been paid; announcements and policy-finance envelopes ("38조
for batteries 2024-28", KDB 19조, KEXIM 65조, the IRA response plan) excluded because they are not awards; national
government and national public institutions only; demand-side EV and hydrogen-vehicle purchase subsidies excluded;
assets abroad kept and flagged; 2024 USD (KRW at FRED AEXKOUS annual averages; BEA nonresidential fixed investment
deflator).

## 2. Sources

`data/reference/kor_subsidies/awards_source.csv` (74 rows, researched 2026-11-29 from NABO, MOEF, MOTIE, KOMIR and
press, export-credit-agency and law-firm sources; each row cites its source). `scripts/utils/kr_config/classify_awards.py`
writes `config/kor_subsidies/awards.csv` with cells, archetype, policy record (`data/reference/industrial_policy/kor`),
ratio and the reason a row is not counted (`excluded_because`): 32 rows count.

| Block | Treatment |
|---|---|
| National Strategic Technology investment credit (Restriction of Special Taxation Act art. 24) | Annual cost of the whole art. 24 credit from NABO (KRW 2.20tn 2022, 2.08tn 2023, 1.77tn 2024, 2.57tn 2025, provisional). No sector split is published; batteries were 1.4-4.1% of strategic-technology recognition applications (semiconductors 95-98.5%), so the battery credit is taken as 2.75% of the total (an upper-bound basis, since the share is applied to the whole credit). Counted from 2021, when batteries became a strategic technology |
| KEXIM and K-SURE battery deals | SK Hungary and Georgia, EcoPro BM Hungary, Hyundai-SK On Georgia, LG Chem Tennessee: USD 1.55bn of loans and 4.71bn of guarantees and insurance, all for plants abroad |
| Supply Chain Stabilization Fund | KRW 6.41tn approved Sept 2024 to Sept 2025 across all economic-security items, no recipients named: split 30% battery materials, 20% critical minerals, 50% out of scope (urea, logistics, semiconductors) |
| Nuclear | Doosan Heavy Industries creditor rescue loans (KRW 3.6tn, 2020; nuclear, gas-turbine and coal-boiler businesses) and the nuclear-ecosystem budget loans to suppliers (KRW 100bn 2024, 150bn 2025) |
| Critical minerals | KOMIR exploration grants (KRW 9.4bn, 2021 onward, abroad); overseas resource special loans are a budget line (not counted) |
| Hydrogen | 2024 clean hydrogen power auction (KOSPO): nothing paid; the 2025 round was cancelled |
| R&D (kept separate) | Next-generation battery programme (KRW 82.1bn), wearable solid-state (KRW 25bn), MOTIE hydrogen R&D 2024 (KRW 47.8bn); the 2024 battery R&D budget line overlaps the programme and is not counted |
| National Growth Fund (KDB, 2026) | Sinan Ui offshore wind, Futuregraph, L&F Plus, Isu Specialty: 2026, outside the 2018-2025 window |

## 3. Subsidy ratios

Korea publishes no policy-cost, concessionality or day-one-loss figures for KDB, KEXIM, K-SURE, KOMIR or the Supply
Chain Stabilization Fund (nothing like Japan's FILP policy-cost analysis). The ratios are derived from each programme's
stated pricing rule against Bank of Korea benchmark yields (ECOS, 2018-2025); see the research notes for derivations.

| Instrument | Ratio |
|---|---|
| Grants, tax credits, interest-subsidy outlays, paid contracts | 100% |
| KEXIM / K-SURE in commercial syndicates | 0% (upper bound 1-2%: about USD 63m at 1%) |
| Supply Chain Stabilization Fund loans | 0.5% (upper bound 2%) |
| KDB funding-cost programmes (National Growth Fund) | 1.5% (0-3%) |
| Nuclear-ecosystem budget loans (about half the commercial bank rate) | 10% |
| Doosan creditor rescue loans (terms unpublished) | 5%, midpoint of 0-10%: the largest uncertainty |
| Equity alongside private investors | 0% |

## 4. Results (2018-2025, 2024 USD)

| | Face value | Subsidy value |
|---|---|---|
| Domestic | USD 6.2bn | USD 0.51bn (R&D USD 0.12bn) |
| Foreign assets (battery plants abroad, exploration) | USD 6.3bn | USD 0.01bn |

Domestic subsidy: battery share of the strategic-technology credit USD 0.19bn; Doosan rescue loans USD 0.17bn (at 5%;
USD 0 to 0.34bn over the range); R&D USD 0.12bn; nuclear supplier loans USD 0.02bn; Supply Chain Stabilization Fund
USD 0.01bn. CEEPR scope (domestic battery manufacturing): USD 0.19bn, all of it the tax-credit estimate.

The result says less about the scale of Korean support than about its form: Korea backs its battery makers mainly
through export-credit and policy-bank finance on near-commercial terms for plants abroad (USD 6.3bn face value), and
its main domestic subsidy instrument, the strategic-technology tax credit, goes almost entirely to semiconductors.

## 5. Limitations

- No sector split of the tax credit; the battery share is indicative.
- Korean primary sites for KEXIM, KDB and MOEF releases could not be reached; deal rows rely on press and law-firm
  sources, and several signing dates need checking. No deal-level KDB loans, no public-bank deals for Samsung SDI or
  LG Energy Solution plants, no named Supply Chain Stabilization Fund recipients.
- Not found: domestic plant subsidies (reshoring, specialised-complex facility grants), solar and offshore-wind
  manufacturing support, Korean export finance for the Czech Dukovany nuclear project.
- KEPCO and KOGAS below-cost tariff support (2021-2024) is recorded at programme level with no amount, flagged as price
  support, not industrial policy.

## 6. Run

```
python -I scripts/utils/kr_config/classify_awards.py data/reference/kor_subsidies/awards_source.csv config/kor_subsidies
Rscript scripts/52_build_country_subsidies.R --country kor
```
