# auth_tax staging notes (2026-12-13)

Batch: 17 tax authorities (`authorities.yml`), 59 `institution_authority.csv` rows, 44 sources.

## Method and source caveats
- P.L. 119-21 enrolled text (govinfo) was downloaded and title VII ch. 5 (secs. 70501-70522) plus sec. 70308 were read in full for the amendments.
- uscode.house.gov (it says the Code is current through P.L. 119-154, 2026-12-02) returned "Page Not Found" for every section view. Current consolidated text and source-credit notes were read from the LII mirror instead. The LII credit lines show no amendment to these 17 sections after P.L. 119-21. LII's own currency date was not checked, so a 2026 amendment (for example, a 48D begin-construction extension) cannot be ruled out. **Re-check against OLRC when it is back.**
- eCFR section existence was checked via the versioner API (title 26 up to date as of 2026-12-10). Federal Register final rules were listed via the FR API. Notices 2025-42 and 2026-15 were fetched from irs.gov.
- Amendment histories before 2022 are summarised only. The IRA-era amendment sections come from U.S. Code notes. The enrolled IRA text was not re-read.

## Status changes since 2025 (all P.L. 119-21 unless noted)
- 30D, 45W, 25E: terminated for vehicles acquired after 2025-09-30.
- 30C: terminated for property placed in service after 2026-06-30 (already passed).
- 45Y/48E: wind and solar facilities that began construction after 2026-07-04 must be placed in service by 2027-12-31. Notice 2025-42 (under EO 14315) removed the 5% safe harbor from 2025-09-02. The phase-out applicable year is fixed at 2032. PFE material-assistance rules apply to construction beginning after 2025-12-31. Foreign-entity taxpayer bars added. 48E domestic-content thresholds raised.
- 45X: PFE and foreign-entity restrictions added. Wind components end after 2027. Critical minerals phase out 2031-2033. Metallurgical coal added through 2029. New integrated-component test from 2027.
- 45V: construction must begin before 2028 (was before 2033).
- 45U, 45Q, 45Z: foreign-entity bars added. 45Q rates equalised across storage, EOR and utilization. 45Z extended to 2029 with a U.S./Mexico/Canada feedstock rule. 45Z regulations are still only proposed (91 FR 5160).
- 48C: revoked allocations no longer restore the $10bn cap. Treasury reported the full $10bn allocated (Round 2 announced 2025-01-10).
- 48D: rate raised from 25% to 35% for property placed in service after 2025. The begin-construction deadline of 2026-12-31 is imminent.
- 6418: credits under 45Q, 45U, 45X, 45Y, 45Z and 48E cannot be transferred to specified foreign entities.
- 48: 0% energy percentage for residual property beginning construction on or after 2025-06-16. 45 and most 48 property were already closed to new construction after 2024 (IRA).

## Open questions for reviewers
1. (legal) Notice 2025-42's removal of the 5% safe harbor: how is it consistent with "construction begins" practice? What is the reliance position?
2. (legal) PFE / MACR: proposed regulations and safe-harbor tables promised in Notice 2026-15 were not found in the FR as of today. Confirm.
3. (legal) 48C: does the DOE consultation duty in (d)(1)(A) extend to the (e) program? How does 70515 treat certifications revoked before enactment?
4. (subject) DOE's role in 45V/45Z is the GREET model (Argonne), with no statutory consultation duty. These are recorded as `consulted_party` with an approximation caveat. A relation such as `technical_input` may be needed.
5. (legal) 30D/45W/25E: the meaning of "acquired" (binding contract plus payment) for the 2025-09-30 cut-off. The IRS FAQ was not checked.
6. (subject) Whether DOE MESC still exists under the 2025 DOE reorganisation. The 48C row cites a January 2025 Treasury release.
7. (fiscal) The 48E(h) low-income allocation rounds after 2025 were not verified.
8. Treasury/IRS delegation instruments (Treasury Orders) for IRS and OTP were not fetched. Those rows are `ai_extracted`.

## Coverage gaps / not done
- `authority_committee.csv` was not written (not in batch scope). Ways and Means (`hswm00`) and Finance (`ssfi00`) jurisdiction would come from House Rule X / Senate Rule XXV. That was not checked.
- No DOL rows for prevailing-wage determinations (Secretary of Labor wage rates referenced in the PWA provisions).
- No TIGTA/GAO oversight rows.
- EO 14315 text not fetched. The FR document number in its source URL is unverified.
- 26 U.S.C. 7701(a)(51)-(52) (PFE definitions) is registered as a source. Mint a separate authority id (`irc_7701_pfe`) if the Atlas wants the FEOC/PFE regime as its own record. **Proposed id: `irc_7701_pfe`.**

## Verification

Fact-check pass, 2026-12-13. Primary sources: the P.L. 119-21 enrolled text on govinfo (re-downloaded and read section by section), LII 26 U.S.C. 48 and 48D credit lines, LII 45X, the federalregister.gov API, the IRS PDFs of Notices 2025-42 and 2026-15, and Treasury press release jy2779. The shared web-search budget ran out, so no open-web search was possible. Only direct fetches of primary sources were used.

| # | Claim | Verdict | Source |
|---|---|---|---|
| 1 | 25E, 30D and 45W end for vehicles acquired after 2025-09-30 (secs. 70501-70503). 30D(h) changed from "placed in service" to "acquired". | confirmed | P.L. 119-21 secs. 70501-70503 |
| 2 | 30C ends for property placed in service after 2026-06-30 (sec. 70504). Status `terminated` is correct as of today. | confirmed | sec. 70504 |
| 3 | 45V: construction must begin before 2028-01-01 (sec. 70511). | confirmed | sec. 70511 |
| 4 | 45Y/48E: applicable year fixed at 2032. Wind/solar placed in service after 2027-12-31 is excluded if construction began after 2026-07-04 (12 months after enactment). PFE material-assistance bar applies to construction beginning after 2025-12-31. 6418(g)(5) clause list = 45Q, 45U, 45X, 45Y, 45Z, 48E. | confirmed | secs. 70512(a),(b),(h),(l), 70513(a),(g) |
| 5 | 48E domestic-content thresholds: 45% (2025-06-16 to 2025-12-31), 50% (2026), 55% (after 2026). Fuel cells at 30% from 2026. PFE recapture is new 50(a)(4), with a 10-year window. | confirmed | sec. 70513(b)(3),(d),(f),(g) |
| 6 | 48: the 48(a)(2)(A)(ii) residual rate goes from 2% to 0%, with no bonus increases, for construction beginning on or after 2025-06-16. The record says enacting law is P.L. 87-834 sec. 2(b). | confirmed | sec. 70513(e),(g)(3); LII 48 source credit |
| 7 | 45X: critical minerals 75/50/25% for 2031-2033, then 0. Wind components end if produced and sold after 2027. Metallurgical coal is 2.5% through 2029. The 65% integrated-component test starts for taxable years beginning after 2026. PFE rules apply to taxable years beginning after enactment. The record cites (d)(4) for the PFE bar. The Code really does have two paragraphs numbered (4). | confirmed | sec. 70514; LII 45X note |
| 8 | 48C: 70515 changed "shall be increased" to "shall not be increased". Treasury reported Round 2 on 2025-01-10: ~$6bn, 140+ projects; ~$10bn and ~250 projects across both rounds; DOE MESC assisted. | confirmed | sec. 70515; jy2779 |
| 9 | 48D: rate 35% for property placed in service after 2025 (sec. 70308). Construction must begin before 2027. No amendment after P.L. 119-21 appears in the LII credit line. | confirmed (LII currency not independently checked; the OLRC re-check still stands) | sec. 70308; LII 48D |
| 10 | 45U, 45Z, 45Q foreign-entity bars. Specified foreign entities are barred from taxable years beginning after enactment. Foreign-influenced entities are barred 2 years later for 45U and 45Z, but immediately for 45Q. 45Q parity is $17/$36, inflation-adjusted from 2027, for property placed in service after 2025-07-04. 45Z extended to 2029-12-31. | confirmed | secs. 70510, 70521(d),(k), 70522 |
| 11 | 6417 amendments were described as "conforming only". In fact 70512(j)(2) adds 6417(d)(6)(D), which applies the excessive-payment penalty to MACR-based disallowances of 45X, 45Y and 48E. | corrected (summary, history and status_note) | sec. 70512(j)(2) |
| 12 | 6418: 70521(j)(2) adds 40A small agri-biodiesel as eligible credit (xii). | confirmed | sec. 70521(j)(2) |
| 13 | 45Z regulations are still proposed: 91 FR 5160 (2026-02-04), with hearing notices. No final rule in the FR. No proposed PFE/MACR regulations in the FR as of today. | confirmed | federalregister.gov API |
| 14 | Notice 2025-42 applies to facilities not begun before 2025-09-02 and removes the 5% safe harbor except for low-output solar (1.5 MW AC or less). Notice 2026-15 is interim PFE/MACR safe-harbor guidance under 45X, 45Y and 48E. | confirmed | IRS PDFs n-25-42, n-26-15 |
| 15 | EO 14315 source URL used FR doc 2025-12811. The correct number is 2025-12961 (90 FR 30821, signed 2025-07-07, published 2025-07-10). | corrected (sources.csv url and note) | federalregister.gov API |
| 16 | doe_mesc as the 48C operational consultee. The Treasury 2025 statement is confirmed. Batch inst_a records that MESC became the Manufacturing Deployment Office in the 2025-11-20 DOE realignment. | corrected (crosswalk limitations and 48C flag text; the id is kept) | jy2779; inst_a staging (secondary) |

Structural checks: the YAML parses (17 records). All 16 quoted `'false'` values for `reauthorization_required` were changed to bare booleans, and the one quoted `'unknown'` was unquoted, matching the other batches. All enumerated values are in vocab.yml. Every institution and authority id is in ids.yml. All permitted_instruments are in instruments.csv. All source_ids resolve. The crosswalk header matches DATA_DICTIONARY section 1.2/3.

Remaining concerns: the LII currency of current Code text (only the OLRC can confirm that nothing was amended in 2026). `irc_45` enacting law (P.L. 102-486 sec. 1914(a)) was not re-fetched. The 48E(h) 1.8 GW cap is taken from the IRA text from memory and has not been re-read. The Treasury Order delegations for IRS and OTP have not been fetched.
