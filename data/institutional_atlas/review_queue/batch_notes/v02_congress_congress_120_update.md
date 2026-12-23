# Updating the Institutional Atlas congressional layer to the 120th Congress

Staging note, written 2026-12-14. The 120th Congress convenes on 2027-01-03. This is a checklist. It does not judge whether any committee arrangement is adequate. Every record keeps the `congress` field, so 119th records are preserved and 120th records are added next to them, never overwritten.

## 0. Before starting

- [ ] Work on a branch. Do not edit `data/institutional_atlas/crosswalks/*.csv` by hand while `scripts/71` is running.
- [ ] Set `CONGRESS_GOV_API_KEY`. The DEMO_KEY allows only 30 calls an hour. Never commit the key.
- [ ] Record the as-of date and use it for every `date_accessed` / `effective_date` written below.

## 1. Rules of the House (re-verify; never copy forward)

- [ ] Find the rules resolution adopted on opening day of the 120th Congress (by custom H.Res. 5, but confirm the number). Sources: Congress.gov `/bill/120/hres/<n>` and the GovInfo `BILLS-120hres<n>eh` text. The 119th equivalent is source `govinfo_bills_119hres5eh`.
- [ ] Download the new rules pamphlet from rules.house.gov (119th: `houserules119thupdated.pdf`, source `house_rule_x_119`). Register it as `house_rule_x_120`.
- [ ] Diff Rule X clause 1 (committee subjects), clause 2 (oversight) and clause 11 (Intelligence) against the 119th text. Note any committee that was renamed or created and any subject moved between committees (in the 118th the Select Committee on the CCP came from a separate resolution, H.Res. 11).
- [ ] Check for later rules amendments made during the Congress (H.Res. amending the rules). The 119th review did not check these, which is a known gap.
- [ ] House committee rules and oversight plans: each committee adopts its rules and an authorization and oversight plan (Rule X cl. 2(d)) early in the session. Re-fetch E&C (the subcommittee resolution, `house_hsif00_subcommittee_resolution_119`), Science (`house_hssy00_rules_119`), Ways and Means (`house_hswm00_subcommittees_web`), T&I subcommittee pages (`house_hspw12/13_jurisdiction_web`), Natural Resources (`house_hsii06_jurisdiction_web`) and Appropriations subcommittee jurisdiction (`house_hsap00_subcommittee_jurisdiction_119`). Register each as a `_120` source.

## 2. Senate (re-verify text; the body is continuing)

- [ ] Rule XXV text: the latest revised edition is still S. Doc. 117-9 (`senate_rule_xxv`; GovInfo PDF `CDOC-117sdoc9`). Check rules.senate.gov and GovInfo for a newer S. Doc. If none exists, keep the citation and note the edition. Rule XXV paragraph 1 subjects were last read on 2026-12-14.
- [ ] Standing orders and committee resolutions: check the opening-day standing orders, the committee-membership resolutions (S. Res. at the start of the Congress), and any S. Res. that changes jurisdiction. S. Res. 445 (108th) changes are still not written into Rule XXV (`sres_108_445`).
- [ ] Committee funding resolution (119th: S. Res. 94, cited in `senate_hsgac_rules_119`) and each committee's rules of procedure, re-fetched as `_120` sources.
- [ ] Subcommittee jurisdiction pages (Banking, Commerce, ENR, Finance, Appropriations `senate_approps_ssapNN`) re-fetched. These pages are undated, so record the access date.

## 3. Committee and subcommittee rosters (Congress.gov API)

- [ ] `GET https://api.congress.gov/v3/committee/120/house`, `/senate` and `/joint` (limit=250, paginate). Script 70 already builds these URLs from `--congress`.
- [ ] Compare system codes with `committees_api.csv` for the 119th. Codes (hsif00, ssbk00, ...) are usually stable, but subcommittee codes (for example hsif03, hspw12, hssy15) and names change. Update `data/institutional_atlas/committees.yml`: add 120th entries and do not delete 119th entries.
- [ ] Chairs and ranking members, if recorded, come from the committee pages or the Clerk / Senate rosters, not from the API.

## 4. Re-run the pipeline

- [ ] Add any new 120th bills of interest to `config/institutional_atlas/bills.csv`: rules resolutions, reauthorizations (EXIM, DPA, DFC), the FY2028 NDAA, appropriations, reconciliation. Keep the 119th rows.
- [ ] `Rscript scripts/70_pull_atlas_congress.R --congress 120` (add `--refresh` only for bills whose status may have changed; BILLSTATUS is cached in `sources/cache/`, which git ignores).
- [ ] `Rscript scripts/71_build_institutional_atlas.R`, then 72 (Explorer) and 73 (exhibits) as needed.
- [ ] Check `bill_status.csv`: the `public_law_check` column flags bills that were pending in the 119th (H.R. 8800 and S. 4784 FY2027 NDAA, S. 3772 EXIM, H.R. 7688 DPA, H.R. 7037, H.R. 4776, H.R. 735, S. 1272, H.R. 6562, H.R. 3838) and that died on sine die. Set `legislative_status` in `legislation.yml` with an effective date and never delete the row.

## 5. Which records to copy forward and which to re-verify

| Record | 120th action |
|---|---|
| `authority_committee.csv`, `formal_rule` | Copy forward with `congress=120` only after the clause is re-read in the new House rules or Senate Rule XXV edition. Update `rule_citation` if clauses were renumbered. `verification_status` resets to `ai_extracted` until the clause is re-read. |
| `authority_committee.csv`, `rule_interpretation` (subcommittee statements, committee rules) | Re-verify. These documents are re-adopted each Congress and subcommittee names and jurisdictions change. |
| `authority_committee.csv`, `reported_or_markup` / referral evidence | Copy forward as historical fact (a past referral or report does not expire), but cite it with the original bill's Congress in the note. It still says nothing about 120th jurisdiction until a rule or referral in the 120th confirms it. |
| `authority_committee.csv`, `inferred` and `contested` | Re-review. Check whether any 120th referral settles the contested readings: IEEPA tariffs (Finance/Foreign Affairs referrals versus Banking/Ways and Means), CHIPS incentives (E&C, Financial Services, Science; Commerce, Banking, Finance), and DOE credit (E&C/ENR versus Financial Services/Banking). |
| `committee_institution.csv` | Re-verify all rows (they depend on subcommittee jurisdiction). |
| `legislation_committee.csv` | Append only. These are BILLSTATUS facts for the bill's own Congress. |
| `program_appropriations.csv` subcommittee ids | Re-verify against the 120th Appropriations subcommittee jurisdiction lists (House approved early in the session; Senate subcommittee pages). |
| Appropriations rows already enacted | Keep. They are facts about enacted acts. |

## 6. Acceptance checks

- [ ] Every 120th `formal_rule` row cites a `_120` (or still-current Senate) rule source that was fetched in this update.
- [ ] No 119th row was edited in place (compare row counts by `congress`).
- [ ] `python -I` YAML validation (`yaml.safe_load`) passes for `committees.yml` and `legislation.yml`. The CSVs parse with the csv module.
- [ ] Review queue: every row still `inferred` or `contested` appears in `review_queue/`.
- [ ] Merge this staging review (`authority_committee_review.csv`) for the 119th first, so the 120th copy-forward starts from the reviewed bases. Rows marked "[referral]" use `rule_interpretation` here. On merge, decide whether to recode them to the vocab value `referral`.
