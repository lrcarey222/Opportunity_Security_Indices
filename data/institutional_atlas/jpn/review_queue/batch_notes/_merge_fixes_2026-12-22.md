# Corrections made when the Japan batches were merged (2026-12-22)

The registries are built from 21 research batches. These corrections were applied after the merge. None was made by a
researcher.

## Records

* Legislation, account and committee ids used under several names were mapped to one id. Sources with the same address
  were collapsed to one record.
* Budgets passed by the Diet have the status `budget_approved`, with no Act number.
* METI export control and inward investment roles were moved from the Trade Policy Bureau to the Trade and Economic
  Security Bureau (METI Organization Order art. 6).
* Consultation roles of the Atomic Energy Commission were moved from the Cabinet Office to the Commission's own record.
* Mandate links were added for institutions whose establishing Act now has a record.
* The tax, JIC, NEDO, JOGMEC and DBJ authority records now name the 2020 to 2026 amending Acts.

## Budget lines

* 37 corrections from the budget reconciliation were applied (35 replacements, 2 deletions). See `r2_budget_lines.md`.
* 11 enacted lines were added after each amount was read in the cited Ministry of Finance document: clean energy
  vehicles FY2021 to FY2023, charging FY2022, post-5G and semiconductor funds FY2020, FY2021 and FY2023, critical
  minerals and permanent magnets FY2022 and FY2024, and the FY2022 equity contribution to JOGMEC.
* Rows that repeated separately recorded project lines were dropped: the GX supply chain totals (FY2025, FY2026), the
  next-generation reactor totals (FY2023 to FY2026) and one semiconductor total (FY2026).
* Three FY2025 JBIC lines moved to the strategic investment facility, which the FILP supplement names as their purpose.
* A 30 billion yen Japan Finance Corporation line was dropped because it is for farming and fisheries.
* The 1.78 trillion yen limit on government bonds for NEXI is recorded once, as `authorized`, under the facility.

## Subsidy ledger

* 73 ledger records are re-filed for the Atlas through `ledger_overrides.csv`. The ledger is unchanged.

## Final review corrections

* Financial positions: capital filed as `paid_in_capital`, the GX agency guarantee frame as `guarantee_ceiling`, the JIC
  paid-in amount as `paid_in_to_funds`; the JBIC FY2026 FILP line split into loans, industrial investment and guarantees.
* Duplicate budget estimates removed from JPN-GX-ORG-FINANCE; the battery fund figure noted as the sum of its four lines.
* JBIC, JOGMEC and critical minerals award texts rewritten to match `ledger_overrides.csv`.
* Notes saying a record was missing removed where the record now exists; the Atomic Energy Basic Act link added
  (AI-extracted).
* Academic findings moved from `administrative_record` to `associational_research`.
* One English name used for each Act and body; process wording removed from displayed text.
