"""config/kor_subsidies/awards.csv from data/reference/kor_subsidies/awards_source.csv (the researched Korea award list,
with sources): adds NIPO cells, archetype, CEEPR group, policy record, subsidy ratio and whether the row counts.
Edit the rules here, not the output (docs/kor-subsidy-ledger-methodology.md).

Usage: python -I scripts/utils/kr_config/classify_awards.py data/reference/kor_subsidies/awards_source.csv config/kor_subsidies
"""
import csv, re, sys

src, out_dir = sys.argv[1], sys.argv[2]
rows = list(csv.DictReader(open(src, encoding="utf-8-sig")))
BAT_SHARE = 0.0275   # battery share of the art. 24 credit: midpoint of the 1.4-4.1% application shares (no sector split published)

# (regex over agency + program + recipient + technology_note + stage_note, cells, archetype, cim_group, policy_id, ratio, basis); first match.
R = [
 # Tax credits: annual art. 24 cost, battery share only.
 (r"조세지출예산서", "Batteries|Assembly:0.6;Batteries|Refining:0.4", "investment_tax_credit", "battery", "KOR-STRATEGIC-TECH-TAX-CREDIT", 1.0,
  "Battery share of the art. 24 investment credit: total x 2.75% (midpoint of the 1.4-4.1% battery share of national-strategic-technology applications; "
  "no sector split published; upper-bound basis because the share applies to the whole credit, not only its strategic-technology part)"),
 # Legacy renewable feed-in tariff paid from the budget (OECD QuIS).
 (r"Feed-in-Tariff|발전차액", "Solar|Deployment:0.7;Wind|Deployment:0.2;Hydropower|Deployment:0.1", "production_incentive", "", "", 1.0,
  "Budget outlay at full value (OECD QuIS)"),
 # Supply Chain Stabilization Fund.
 (r"공급망안정화(기금|펀드).*(Private equity|equity)", "Batteries|Refining:0.3;Critical minerals (other)|Refining:0.2;Out of scope|All:0.5", "public_equity", "", "KOR-SUPPLY-CHAIN-STABILIZATION-FUND", 0.0,
  "SCSF fund-of-funds equity alongside private investors: market terms"),
 (r"공급망안정화기금|SCSF", "Batteries|Refining:0.3;Critical minerals (other)|Refining:0.2;Out of scope|All:0.5", "concessional_loan", "", "KOR-SUPPLY-CHAIN-STABILIZATION-FUND", 0.005,
  "SCSF loans: 0.5% (derived from the fund's pricing rule vs KEXIM funding cost and BOK benchmark yields; 2% upper bound; kor_ratios.md)"),
 # Battery export-credit finance (foreign plants).
 (r"(KEXIM|K-SURE).*(cathode|CAM)", "Batteries|Refining", "export_finance_promotion", "", "KOR-BATTERY-POLICY-FINANCE", 0.0,
  "KEXIM / K-SURE in commercial syndicates on common terms: 0% (1-2% upper bound)"),
 (r"(KEXIM|K-SURE).*(EV battery cells|cells)", "Batteries|Assembly", "export_finance_promotion", "", "KOR-BATTERY-POLICY-FINANCE", 0.0,
  "KEXIM / K-SURE in commercial syndicates on common terms: 0% (1-2% upper bound)"),
 (r"KEXIM.*copper", "Electric Grid|Extraction:0.5;Electric Grid|Refining:0.5", "export_finance_promotion", "", "KOR-EXPORT-FINANCE", 0.0, "KEXIM commercial terms: 0%"),
 # National Growth Fund (KDB) loans, 2026.
 (r"국민성장펀드.*offshore wind", "Wind|Deployment", "concessional_loan", "", "KOR-NATIONAL-GROWTH-FUND", 0.015, "KDB funding-cost programme: 1.5% (0-3%; kor_ratios.md)"),
 (r"국민성장펀드.*(cathode|anode|electrolyte|graphite)", "Batteries|Refining", "concessional_loan", "battery", "KOR-NATIONAL-GROWTH-FUND", 0.015, "KDB funding-cost programme: 1.5% (0-3%)"),
 # Nuclear.
 (r"Doosan", "Nuclear|Components:0.4;Gas|Components:0.3;Coal|Components:0.3", "concessional_loan", "", "", 0.05,
  "Creditor rescue loans to a distressed borrower, terms unpublished: 5% (midpoint of 0-10%; verify)"),
 (r"원전 생태계 금융", "Nuclear|Components", "concessional_loan", "", "KOR-NUCLEAR-ECOSYSTEM", 0.10,
  "Government budget loans at about half the commercial bank rate: 10% (kor_ratios.md)"),
 # Critical minerals.
 (r"KOMIR.*(탐사|exploration)", "Critical minerals (other)|Extraction:0.5;Batteries|Extraction:0.5", "capital_grant", "", "KOR-MINERALS-SUPPLY", 1.0, "Grant at full value"),
 # EV parts interest subsidy.
 (r"이차보전", "Electric Vehicles|Components:0.5;Out of scope|All:0.5", "concessional_loan", "", "", 1.0,
  "Interest subsidy: the budget outlay itself is the subsidy value (EV share of the auto-parts pool assumed 50%; verify)"),
 # Hydrogen power auction.
 (r"Clean Hydrogen Power|청정수소", "Green Hydrogen|Deployment", "production_incentive", "", "KOR-H2-BIDDING-MARKET", 1.0, "Counted at amounts paid: nil through 2025"),
 # R&D.
 (r"R&D.*hydrogen|Hydrogen R&D|수소 분야", "Green Hydrogen|Deployment", "rd_grant_mission", "", "", 1.0, "R&D grant (excluded from CEEPR comparisons)"),
 (r"R&D|기술개발|전고체", "Batteries|Assembly", "rd_grant_mission", "", "KOR-BATTERY-RDD", 1.0, "R&D grant (excluded from CEEPR comparisons)"),
]

def counts(r, txt):
    if r["status"] not in ("awarded", "binding"): return False, "status " + r["status"]
    if not (r["max_amount"] or r["disbursed_amount"] or r["instrument"] == "production_payment"): return False, "no amount (rule or regime row)"
    if r["award_date"][:4] < "2021" and "조세지출예산서" in txt: return False, "before batteries became a national strategic technology (2021)"
    if "Secondary-battery R&D budget" in r["program"]: return False, "overlaps the multi-year next-generation battery R&D award"
    if "구매보조금" in r["program"] or "vehicles (dema" in r["stage_note"]: return False, "demand side, excluded"
    return True, ""

out = []
for i, r in enumerate(rows):
    txt = " ".join([r["agency"], r["program"], r["recipient"], r["technology_note"], r["stage_note"]])
    hit = next((x for x in R if re.search(x[0], txt, re.I)), None)
    cells, arch, cim, pol, rt, basis = hit[1:] if hit else ("Unclassified|All", "capital_grant", "", "", None, "missing")
    ok, why = counts(r, txt)
    if ok and not hit: ok, why = False, "unclassified"
    amount = r["disbursed_amount"] if r["instrument"] == "production_payment" else (r["max_amount"] or r["disbursed_amount"] or "0")
    if hit and hit[0] == R[0][0]: amount = str(float(r["max_amount"]) * BAT_SHARE)
    if r["instrument"] == "production_payment" and not amount: amount = "0"
    out.append({"record_id": f"KOR-{i:03d}", "agency": r["agency"], "program": r["program"], "recipient": r["recipient"], "project": r["project"],
                "technology_note": r["technology_note"], "stage_note": r["stage_note"], "instrument": r["instrument"], "award_date": r["award_date"],
                "currency": r["currency"] or "KRW", "face_value": amount, "max_amount": r["max_amount"], "disbursed_amount": r["disbursed_amount"],
                "status": r["status"], "counts": "TRUE" if ok else "FALSE", "excluded_because": why, "foreign_asset": r["foreign_asset"] or "FALSE",
                "cells": cells if hit else "Out of scope|All", "archetype": arch, "cim_group": cim, "policy_id": pol,
                "subsidy_ratio": "" if rt is None else rt, "ratio_basis": basis, "source_url": r["source_url"], "notes": r["notes"]})

with open(f"{out_dir}/awards.csv", "w", encoding="utf-8", newline="") as f:
    w = csv.DictWriter(f, fieldnames=list(out[0].keys()), lineterminator="\n"); w.writeheader(); w.writerows(out)
print(len(out), "awards;", sum(1 for x in out if x["counts"] == "TRUE"), "counted;",
      sum(1 for x in out if x["excluded_because"] == "unclassified"), "unclassified with an amount")
