# Verification log: benchmark records and priority-1 review items (KEY = verify)

Run date 2026-12-14. Method: primary texts downloaded this session and read locally. These were the GovInfo enrolled-law
XML files for P.L. 117-167, 117-169, 119-21, 119-60 and 119-75; GovInfo HTML for P.L. 119-37 and 119-103 and H.R. 1520 EAH;
GovInfo U.S. Code 2024 edition sections; the Federal Register API and full text; and Treasury press release jy2779.
A "confirmed" verdict means the value was read in that source this session. "Unverifiable" means no primary source was
read in this pass. Nothing has been researcher-verified.

New source ids used only in text are staged in `sources.csv` in this folder. Registry provenance cites only ids already
in the main register, so the build still validates.

## A. Benchmark authorities

| Item | Check | Verdict | Source URL |
|---|---|---|---|
| irc_45x | Enacting law P.L. 117-169 sec. 13502; component phase-out 75/50/25% for sales in 2030/31/32, 0 after 2032 (45X(b)(3)) | confirmed | https://www.govinfo.gov/bulkdata/PLAW/117/public/PLAW-117publ169.xml |
| irc_45x | P.L. 119-21 sec. 70514: 65% integrated-component test (components sold in taxable years beginning after 2026-12-31); critical minerals other than met coal phase out 75/50/25% for minerals **produced** in 2031/32/33, 0 after 2033; wind components end if produced and sold after 2027-12-31; met coal added at 2.5%, none produced after 2029-12-31; PFE material-assistance exclusion and SFE/FIE taxpayer bar for taxable years beginning after enactment; battery-module definition expanded | confirmed | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ21.xml |
| irc_45x | Expiration rule wording (production-year versus sale-year basis) | corrected (rule text now states the basis) | same |
| irc_45x | Enrolled text adds a second "paragraph (4)" to 45X(d) (PFE bar) after rewriting (d)(4) | new interpretation flag | same |
| irc_45x | Notice 2026-15; 26 CFR 1.45X-1 to -4 | unverifiable (not re-read) | n/a |
| irc_48c | 48C(e)(2): $10bn ceiling, not more than $6bn outside the specified energy-community tracts | confirmed | PLAW-117publ169.xml |
| irc_48c | P.L. 119-21 sec. 70515: "shall be increased" changed to "shall not be increased" in 48C(e)(3)(C), effective on enactment | confirmed | PLAW-119publ21.xml |
| irc_48c | Treasury: Round 1 $4bn (March 2024), Round 2 $6bn (2025-01-10), about 250 projects, about $4bn in energy communities, IRS-managed with DOE MESC assistance | confirmed | https://home.treasury.gov/news/press-releases/jy2779 |
| epact05_t17_1706 | IRA sec. 50144: $5bn FY2022 through 2026-09-30; $250bn commitment authority through 2026-09-30 | confirmed | PLAW-117publ169.xml |
| epact05_t17_1706 | P.L. 119-21 sec. 50403: purpose rewritten, (a)(3) grid reliability added, (c) struck, redesignation, energy-infrastructure definition, new (f) $1bn FY2025 through 2028-09-30 with max 3% administration; 50144(b) "2026" changed to "2028" | confirmed | PLAW-119publ21.xml |
| epact05_t17_1706 | P.L. 119-21 sec. 50402(b)(2)(C): unobligated sec. 50144 balance rescinded, no amount stated | confirmed | PLAW-119publ21.xml |
| epact05_t17_1706 | Decision maker "the Secretary"; pre-2025 16517 text | confirmed (2024 Code) | https://www.govinfo.gov/link/uscode/42/16517?type=usc&year=mostrecent&link-type=html |
| dpa_title_iii | 4564(a) scope (Title I except 104, Title III, Title VII except 707/708/721) and advance-appropriation condition | confirmed (2024 Code) | https://www.govinfo.gov/link/uscode/50/4564?type=usc&year=mostrecent&link-type=html |
| dpa_title_iii | 4533: $50m aggregate notice/Act-of-Congress thresholds, (a)(7) waivers, 10-year contract limit | confirmed | https://www.govinfo.gov/link/uscode/50/4533?type=usc&year=mostrecent&link-type=html |
| dpa_title_iii | Extensions: P.L. 119-60 sec. 8101 (to 2026-09-30); P.L. 119-103 sec. 2004 (to 2026-12-11); H.R. 1520 div. E sec. 110 (to 2027-09-30) | confirmed | PLAW-119publ60.xml; https://www.govinfo.gov/content/pkg/PLAW-119publ103/html/PLAW-119publ103.htm; https://www.govinfo.gov/content/pkg/BILLS-119hr1520eah/html/BILLS-119hr1520eah.htm |
| dpa_title_iii | **Missing amendment**: P.L. 119-37 div. A sec. 130 (enacted 2025-11-12) applied 4564(a) as 2026-01-30. The 2025-09-30 termination passed before enactment, so there is a second interval (2025-10-01 to 2025-11-11) with the same lapse question | corrected (amendment added; flag broadened to both intervals) | https://www.govinfo.gov/content/pkg/PLAW-119publ37/html/PLAW-119publ37.htm |
| dpa_title_iii | P.L. 117-169 sec. 30001 $500m to 2024-09-30; P.L. 119-21 sec. 30004 $1bn FY2025 to 2027-09-30 | confirmed | PLAW-117publ169.xml; PLAW-119publ21.xml |
| dpa_title_iii | IAQ-0009: the coal, petroleum and natural-gas PDs of 2026-04-20 (PD 2026-08, -11, -12). Each is addressed to the Secretary of Energy and makes a 303(a)(5) determination plus a 303(a)(7) waiver citing the EO 14156 emergency | resolved; status_note updated, flag removed | https://www.federalregister.gov/d/2026-08010 ; /d/2026-08016 ; /d/2026-08017 (full text via FR API) |
| dpa_title_iii | H.R. 1520 public-law number | unverifiable: GovInfo public laws run to P.L. 119-143 and none is H.R. 1520; the enrolled bill URL redirects to the error page | https://www.govinfo.gov/content/pkg/PLAW-119publ143/html/PLAW-119publ143.htm |
| tea1962_232 | 270-day report and 90-day presidential decision; decision makers | confirmed | https://www.govinfo.gov/link/uscode/19/1862?type=usc&year=mostrecent&link-type=html |
| tea1962_232 | Proclamation numbers, titles and signing dates from 2025-01-20 on | confirmed; **corrected**: 2025 aluminum 10895, steel 10896, aluminum/steel 10947 and autos amendment 10925 added (resolves part of IAQ-0024) | https://www.federalregister.gov/api/v1/documents.json (presidential proclamations citing the Trade Expansion Act) |
| tea1962_232 | Rates and exemptions other than 11001/11002 | unverifiable (flag kept) | n/a |
| ta1974_301 | USTR acts "subject to the specific direction, if any, of the President" | confirmed | https://www.govinfo.gov/link/uscode/19/2411?type=usc&year=mostrecent&link-type=html |
| ta1974_301 | 91 FR 78284 (2026-12-03), 91 FR 24636 (2026-05-06), 91 FR 72610 (2026-11-10) titles and dates | confirmed | FR API |
| chips_incentives_15usc4652 | P.L. 117-167 div. A sec. 102(a)(2): $19bn FY2022 plus $5bn each FY2023-26 for sec. 9902 (= $39bn), until expended; up to $6bn of FY2022 for credit cost on principal up to $75bn; $2bn for mature nodes | confirmed | https://www.govinfo.gov/bulkdata/PLAW/117/public/PLAW-117publ167.xml |
| chips_incentives_15usc4652 | Budget classification: sec. 102(e) exempts the Fund from sequestration; sec. 102(f) excludes its effects from PAYGO, BBEDCA sec. 251 and sec. 302(a). The statute does not name it mandatory | corrected (funding_requirements no longer asserts "mandatory"; MAN-0009 left to the reviewer) | same |
| chips_incentives_15usc4652 | 4652(a)(6) foreign-country-of-concern expansion clawback | confirmed | https://www.govinfo.gov/link/uscode/15/4652?type=usc&year=mostrecent&link-type=html |
| chips_incentives_15usc4652 | EO 14255 sec. 3: the Investment Accelerator "shall be responsible for the CHIPS Program Office" | confirmed | https://www.govinfo.gov/content/pkg/FR-2025-04-03/html/2025-05908.htm |
| stockpiling_act | P.L. 119-21 sec. 20004(a)(40): $2bn NDS Transaction Fund; sec. 20004(a) availability until 2029-09-30 | confirmed | PLAW-119publ21.xml |
| stockpiling_act | EO 12626 versus 12636: the Code note under 98e prints "Ex. Ord. No. 12636, Feb. 25, 1988, 53 F.R. 6114" | conflict (kept as the record notes; EO text not fetched) | https://www.govinfo.gov/link/uscode/50/98e?type=usc&year=mostrecent&link-type=html |
| stockpiling_act | DLA Strategic Materials management was described as "from knowledge" | corrected (wording now says the statute does not establish it) | n/a |
| stockpiling_act | P.L. 119-60 secs. 1411-1412 | unverifiable (not re-read) | n/a |
| exim_act_1945 | 635f: functions to close of business 2026-12-31; 635e: $135bn for each of FY2020-2027, freeze at a 2% default rate, appropriations condition | confirmed | https://www.govinfo.gov/link/uscode/12/635f?type=usc&year=mostrecent&link-type=html ; .../12/635e... |
| exim_act_1945 | Reauthorization: none in H.R. 1520 EAH (0 matches) and none by title in GovInfo public laws through P.L. 119-143; one web search found nothing for 2026 | confirmed as of 2026-12-14 (flag kept: re-check before publication) | as above |
| exim_act_1945 | FY2026 (P.L. 119-75 div. F): program subsidy not to exceed $20m to 2029-09-30, offset to an estimated $0 net; administrative expenses not to exceed $125m ($18.75m to 2027-09-30) | confirmed | https://www.govinfo.gov/bulkdata/PLAW/119/public/PLAW-119publ75.xml |
| build_act_2018 | P.L. 119-60: sec. 8744 sets termination at 2031-12-31; MCL $205bn; Equity Investment Account with $5bn authorized for FY2026-2031 | confirmed | PLAW-119publ60.xml |
| build_act_2018 | P.L. 119-37 div. A sec. 158 applies 9624(a) as 2026-01-30. The original 9624(a) ended authorities 7 years after 2018-10-05 (2025-10-05), before P.L. 119-37 was enacted on 2025-11-12 | confirmed; lapse question added as interpretation flag | pl37 HTML; https://www.govinfo.gov/link/uscode/22/9624?type=usc&year=mostrecent&link-type=html |
| build_act_2018 | FY2026 Corporate Capital Account $983.25m ($243m administrative), net $547.45m; loan/guarantee principal cap $15bn; OIG $7.2m | confirmed | PLAW-119publ75.xml |

## B. Benchmark programs (funding and status_note only; implementation_status and sector rows not touched)

| Program | Check | Verdict |
|---|---|---|
| US-IRC-45X | Status note matches the statute; JCT $30.622bn score not re-checked against JCX-18-22 | confirmed / unverifiable (score) |
| US-48C-ALLOCATIONS | $10bn ceiling and round amounts | confirmed; status_note extended (project count, energy-community total, IRS/DOE roles) |
| US-DOE-LPO-1706 | $250bn, $5bn, $1bn and dates | confirmed. Cross-dataset: the benchmark table's "$6.04bn appropriated" adds the rescinded IRA $5bn balance, the $1bn and a $35m all-Title-17 administrative row (`program_appropriations.csv`, account 089-0208, FY2026). The sum is not a 1706-specific amount. Rows left unchanged; flag for the table builder |
| US-DPA-T3-MATERIALS | $1bn (DPA-wide) and $321.923m (DoD DPA Purchases, until expended) | confirmed. Neither is slice-specific; the table's $1.32bn adds them. Status note corrected to include P.L. 119-37. The IPS award amounts (USD 228.6m) were not checked (conflict_flagged kept) |
| US-232-PROGRAM | Proclamation coverage | corrected (2025 steel/aluminum proclamations added) |
| US-301-CHINA-BATT | Battery-parts and Li-ion EV rates 25% in 2024 (effective 2024-09-27); non-EV Li-ion and natural graphite 25% in 2026 (89 FR 76581-76614) | confirmed; status_note adds the 2026-10-07 continuation notice (91 FR 64212) |
| US-CHIPS-MFG-INCENTIVES | $39bn; $75bn principal ceiling | confirmed; loan_authority entry given account 013-0521 to match the crosswalk, location corrected to sec. 102(a)(2)(B)(i)(I)-(II). Intel equity terms still from a company release (unverifiable) |
| US-NDS-ACQUISITIONS | $2bn (to 2029-09-30) and FY2026 $5.7m | confirmed |
| US-EXIM-GENERAL | $20m and $125m are "not to exceed" amounts offset by receipts | confirmed; status_note refreshed |
| US-DFC-FINANCE | $983.25m, $15bn, $5bn authorization, $205bn MCL, 2031-12-31 | confirmed; status_note adds the 2025-10-05 to 2025-11-12 interval. Orion CMC figures unverifiable (search summary) |

## C. Other priority-1 queue items

| Queue item | Verdict | Note |
|---|---|---|
| IAQ-0008 (DPA lapse) | still open, broadened | Two intervals now documented: 2025-10-01 to 2025-11-11 and 2026-12-12 (one day). Legal question; not for AI resolution |
| IAQ-0009 (unread PDs) | resolved | See A |
| IAQ-0012 (EXIM after 2026-12-31) | still open | Confirmed no enactment as of 2026-12-14 |
| IAQ-0015/16 (45X regulations) | still open | No regulations searched in this pass |
| IAQ-0017 (45X via LII) | partly addressed | Amendments re-read in enrolled XML. OLRC consolidated text still not read |
| IAQ-0019/20 (48C) | still open | Treasury release confirms the MESC operational role. The statutory consultation question is legal |
| IAQ-0024 (232 list) | partly resolved | 2025 steel/aluminum proclamations added; rates still unread |
| IAQ-0030 (national_labs) | resolved (conflict set to none) | DOE page re-fetched: "National Laboratory of the Rockies ... formerly known as the National Renewable Energy Laboratory". This is a statutory-versus-administrative naming difference, not a source conflict. Rename date unknown |
| IAQ-0031 / IAQ-0048 (H.R. 1520) | still open | Sec. 110 is in Division E (confirmed). No P.L. number or enrolled text on GovInfo (2026-12-14) |
| MAN-0009 (CHIPS / EXIM / DFC funding_type) | evidence added, not resolved | CHIPS: statutory scoring clauses recorded (sec. 102(e)-(f)); the 013-0520 account record says mandatory; the reviewer chose unknown. The statute does not name an account for the $75bn ceiling; 013-0521 is the OMB loan program account. EXIM $20m and DFC $983.25m are appropriations in a regular appropriations act, offset by receipts or collections, so "discretionary" with an offsetting note is consistent with the act text |
| IAQ-0013 (NEVI litigation) | unverifiable this pass | Not re-checked |
| IAQ-0001/2/3, 0025-0029 (accounts, ARC, DPA T3 office, GDO, LPO, OE) | unverifiable this pass | Not re-checked. These are organisational placements needing agency org charts |
| IAQ-0004, 0035, 0038, 0040, 0041, 0045 (USKR-M2, black mass, MP price floor, DPA determinations, DPA fossil, EXIM SCRI) | 0041 partly addressed by the PD reads above; others unverifiable this pass | The program records belong to other agents; not edited |

## D. Edits made

* authorities.yml: dpa_title_iii (amendment P.L. 119-37, status_note, flags, source pl_119_37, limitations), build_act_2018
  (status_note, interpretation flag), tea1962_232 (status_note, flag, limitations), irc_45x (expiration rule, new flag,
  limitations), chips_incentives_15usc4652 (funding_requirements), exim_act_1945 (status_note), stockpiling_act
  (status_note). as_of/date_accessed set to 2026-12-14 on the edited records.
* programs.yml (status_note/funding only): US-301-CHINA-BATT, US-232-PROGRAM, US-CHIPS-MFG-INCENTIVES (loan_authority
  account/location/note), US-DPA-T3-MATERIALS, US-DFC-FINANCE, US-EXIM-GENERAL, US-48C-ALLOCATIONS.
* institutions.yml: national_labs conflict resolved.
* legislation.yml: hr1520-119 limitations (GovInfo check).
* program_appropriations.csv: no change (issues logged above).
* `scripts/71_build_institutional_atlas.R --check`: 0 errors, 258 warnings.
