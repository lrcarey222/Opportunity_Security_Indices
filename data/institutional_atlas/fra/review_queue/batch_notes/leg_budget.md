# Batch leg_budget: notes

Money: every amount in program_appropriations is a payment appropriation (credits de paiement). The commitment authorisation, where the source gives one, is in the note. The two are never added.

## Not opened
- The official law portal, the Senate site, the Court of Accounts and the ministry sites refuse automated access and were not requested. Contents of laws come from the final texts adopted by the National Assembly; dates come from its open data.
- Decisions of the Constitutional Council 2019-781, 2019-794, 2020-807, 2020-810, 2020-813, 2021-831, 2022-842 and 2023-857 were not opened. Their outcome is taken from the open data.
- Texts of the EU Adaptation Bill (2026), the Innovative Nuclear Industry Bill (2026), the Industrial Grid Connection Bill (2026), the hydrogen ordinance and the mining ordinance were not opened.

## Open questions
- P1: Finance bill for 2027. Adopted on final reading on 18 December 2026, referred to the Constitutional Council on 21 December. No decision or promulgation found on 24 December. No 2027 rows. Status passed_both_chambers is the closest value; the Senate rejected the final version.
- P1: Two batches record program_appropriations. The prog_industry batch overlaps with this one on France 2030, the vehicle bonus, industrial decarbonisation, carbon cost compensation, nickel and export finance. It uses the commitment authorisation when there is one, and law ids of the form fr-budget-<year>. Keep one set per program, account and year.
- P2: Home renovation aid 2024. No amount is recorded. The green budget data show more for this line than the law gives to the whole of programme 135.
- P2: Published article numbers. Laws from a joint committee text are renumbered on publication.
- P3: Extended green industry tax credit (Finance Law for 2026, article 39). In force since August 2026 under Decree 2026-763; the exact day is not confirmed.
- P2: The green budget lines of programme 345 for 2024 and 2025 do not add up to the voted total.
- P2: Programme 367 (12.732 billion euros in 2022). Number confirmed in the bill. The link to the purchase of Électricité de France shares is inferred.
- P2: Payment appropriations for industrial decarbonisation in programme 134 for 2026 (only the commitment authorisation of 500 million euros was found).
- P3: Other mining ordinances of 2022 (2022-534 and 2022-1348) and the ratification of the hydrogen and mining ordinances.
- P3: Senate vote on the joint text of Law No. 2025-1129 is missing from the open data.
- P3: Special committees of the two chambers have no committee record. They are named in the status notes only.

## Verification
Checked on 24 December 2026 against National Assembly texts, reports and open data, and Constitutional Council decisions.

Confirmed: status of the finance bill for 2027 (adopted, before the Constitutional Council, not law); programme and mission amounts for 2022 to 2026 in the budget tables; green budget and operator grant rows; struck-down articles of six laws.

Changed:
- Removed two provisions of Law 2026-403 (energy regulator, car parks). The Constitutional Council struck both down (final articles 50 and 67). Three authority links went with them. The summary and status note were corrected.
- Removed the 2024 row for home renovation aid (EUR 3,205,210,467). It is above the enacted total of programme 135 (EUR 1,583,661,469).
- Green industry tax credit 2026: start of application added, from the National Assembly file.
- EDF ownership law: lowered to extracted, because the final text was not read. The employee share was added.
- Programme 367: number confirmed in the bill.
- Short titles aligned with the authorities batch.

Still open: no text was read on the official law portal. Committee dates in the bill and committee file were not re-checked one by one.
