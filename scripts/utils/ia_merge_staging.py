"""Institutional Atlas: merge research staging folders into the canonical registries and crosswalks.

Used once per population wave. Each research batch writes data/institutional_atlas/_staging/<batch>/ with registry YAML
(top-level keys institutions / authorities / programs / committees / legislation + provisions / accounts / arrangements),
crosswalk CSV fragments named like the final files, and sources.csv. This script:

  * unions registry records by id; when two batches wrote the same id it keeps the record with the stronger
    verification status (then the one with more fields) and logs the duplicate in merge_report.md;
  * concatenates crosswalk fragments (union of columns, documented columns first) and drops exact duplicates;
  * unions sources.csv by source_id (first wins; differing URLs are logged);
  * with --append, merges into the existing canonical files instead of replacing them (existing records win).

Usage: python -I scripts/utils/ia_merge_staging.py <repo_root> [--country aus] [--append] [--batches a,b,c]
  --country aus  merges data/institutional_atlas/aus/_staging into data/institutional_atlas/aus (amounts in amount_aud)
"""
import csv
import os
import sys

import yaml

REG = {"institutions": ("institutions.yml", "institution_id"), "authorities": ("authorities.yml", "authority_id"),
       "programs": ("programs.yml", "program_id"), "committees": ("committees.yml", "committee_id"),
       "legislation": ("legislation.yml", "legislation_id"), "provisions": ("legislation.yml", "provision_id"),
       "accounts": ("appropriations_accounts.yml", "account_id"),
       "arrangements": ("international_arrangements.yml", "arrangement_id")}
PROV = ["source_id", "source_location", "effective_date", "date_accessed", "geography", "verification_status", "limitations"]
XW = {
    "institution_authority": ["institution_id", "authority_id", "relation", "delegation_citation"],
    "institution_program_role": ["actor_id", "actor_type", "program_id", "role", "role_detail"],
    "program_authority": ["program_id", "authority_id", "relation"],
    "program_instrument": ["program_id", "instrument_id", "primacy", "financial_form"],
    "program_sector_node": ["program_id", "tech", "stage", "sector_id", "node_id", "coverage_type", "basis", "reach"],
    "program_budget_account": ["program_id", "account_id", "map_id", "relation", "note"],
    "authority_committee": ["authority_id", "committee_id", "congress", "jurisdiction_basis", "rule_citation"],
    "committee_institution": ["committee_id", "congress", "institution_id", "relationship", "rule_citation"],
    "legislation_committee": ["legislation_id", "committee_id", "activity", "activity_date"],
    "provision_authority": ["provision_id", "authority_id", "effect"],
    "program_appropriations": ["program_id", "account_id", "fiscal_year", "legislation_id", "fiscal_measure", "amount_usd",
                               "funding_type", "house_subcommittee_id", "senate_subcommittee_id", "availability", "note"],
    "program_evidence": ["program_id", "evidence_ref_type", "evidence_ref", "evidence_class", "theme", "note"],
    "institution_evidence": ["institution_id", "evidence_ref_type", "evidence_ref", "evidence_class", "theme", "note"],
    "arrangement_institution": ["arrangement_id", "institution_id", "role"],
    "eu_program_link": ["program_id", "eu_program_id", "relation", "note"],
    "ips_mapping_review": ["program_id", "ips_policy_id", "tech", "stage", "ips_reach", "verdict", "atlas_basis", "note"],
}
SRC_COLS = ["source_id", "title", "publisher", "source_type", "url", "date_published", "date_accessed", "licence", "note"]
RANK = {"researcher_verified": 3, "source_checked": 2, "ai_extracted": 1}
HEADER = ("# {title}: {key}. Schema: docs/institutional_atlas/DATA_DICTIONARY.md.\n"
          "# Descriptive records only. Status: AI-provisional (see provenance.verification_status per record).\n")


def strength(rec):
    p = rec.get("provenance") or {}
    return (RANK.get(p.get("verification_status"), 0), len(rec))


def read_csv(path):
    with open(path, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def write_csv(path, rows, cols):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8", newline="") as f:
        w = csv.DictWriter(f, fieldnames=cols, quoting=csv.QUOTE_MINIMAL, extrasaction="ignore")
        w.writeheader()
        for r in rows:
            w.writerow({c: ("" if r.get(c) is None else r.get(c)) for c in cols})


def main():
    root = sys.argv[1]
    append = "--append" in sys.argv
    only = None
    if "--batches" in sys.argv:
        only = set(sys.argv[sys.argv.index("--batches") + 1].split(","))
    country = sys.argv[sys.argv.index("--country") + 1].lower() if "--country" in sys.argv else "usa"
    data = os.path.join(root, "data", "institutional_atlas") if country == "usa" else os.path.join(root, "data", "institutional_atlas", country)
    title = "US Industrial Policy Institutional Atlas" if country == "usa" else "Australian Industrial Policy Institutional Atlas" if country == "aus" else "Japanese Industrial Policy Institutional Atlas" if country == "jpn" else "EU Industrial Policy Institutional Atlas" if country == "eu" else "German Industrial Policy Institutional Atlas" if country == "deu" else "French Industrial Policy Institutional Atlas" if country == "fra" else "UK Industrial Policy Institutional Atlas" if country == "gbr" else "Canadian Industrial Policy Institutional Atlas" if country == "can" else f"{country.upper()} Industrial Policy Institutional Atlas"
    if country != "usa":  # local-currency amount column in program_appropriations
        XW["program_appropriations"] = [("amount_" + {"aus": "aud", "jpn": "jpy", "kor": "krw", "eu": "eur", "deu": "eur", "fra": "eur", "gbr": "gbp", "can": "cad"}.get(country, "lcu") if c == "amount_usd" else c) for c in XW["program_appropriations"]]
    stg = os.path.join(data, "_staging")
    batches = sorted(d for d in os.listdir(stg) if not d.startswith("_") if os.path.isdir(os.path.join(stg, d)) and (only is None or d in only))
    log = []
    recs = {k: {} for k in REG}
    origin = {k: {} for k in REG}
    if append:
        for key, (fn, idf) in REG.items():
            p = os.path.join(data, fn)
            if os.path.exists(p):
                y = yaml.safe_load(open(p, encoding="utf-8")) or {}
                for r in y.get(key) or []:
                    k = (r.get(idf), r.get("congress")) if key == "committees" else r.get(idf)
                    recs[key][k] = r
                    origin[key][k] = "existing"
    for b in batches:
        for fn in sorted(os.listdir(os.path.join(stg, b))):
            if not fn.endswith((".yml", ".yaml")):
                continue
            try:
                y = yaml.safe_load(open(os.path.join(stg, b, fn), encoding="utf-8")) or {}
            except Exception as e:  # noqa: BLE001
                log.append(f"- YAML ERROR {b}/{fn}: {e}")
                continue
            if not isinstance(y, dict):
                continue
            for key, (_, idf) in REG.items():
                for r in y.get(key) or []:
                    if not isinstance(r, dict) or not r.get(idf):
                        log.append(f"- {b}/{fn}: {key} record without {idf} skipped")
                        continue
                    k = (r.get(idf), r.get("congress")) if key == "committees" else r.get(idf)
                    if k in recs[key]:
                        keep_new = origin[key][k] != "existing" and strength(r) > strength(recs[key][k])
                        log.append(f"- duplicate {key} {k}: {origin[key][k]} vs {b} -> kept {'%s' % b if keep_new else origin[key][k]}")
                        if not keep_new:
                            continue
                    recs[key][k] = r
                    origin[key][k] = b
    files = {}
    for key, (fn, idf) in REG.items():
        files.setdefault(fn, {})[key] = sorted(recs[key].values(), key=lambda r: (str(r.get(idf)), str(r.get("congress", ""))))
    for fn, content in files.items():
        with open(os.path.join(data, fn), "w", encoding="utf-8") as f:
            f.write(HEADER.format(title=title, key=", ".join(content)))
            yaml.safe_dump(content, f, sort_keys=False, allow_unicode=True, width=120, default_flow_style=False)
    # crosswalks
    for name, cols in XW.items():
        rows, extra = [], []
        target = os.path.join(data, "crosswalks", name + ".csv")
        if append and os.path.exists(target):
            rows += read_csv(target)
        for b in batches:
            # batches write fragments beside their registries or in a crosswalks/ subfolder: read both
            for p in (os.path.join(stg, b, name + ".csv"), os.path.join(stg, b, "crosswalks", name + ".csv")):
                if not os.path.exists(p):
                    continue
                rr = read_csv(p)
                for r in rr:
                    r.pop(None, None)
                    for c in r:
                        if c not in cols + PROV and c not in extra:
                            extra.append(c)
                rows += rr
                log.append(f"- {b}/{name}.csv: {len(rr)} rows")
        if name == "eu_program_link" and not rows:   # member states only
            continue
        allc = cols + PROV + extra
        seen, out = set(), []
        for r in rows:
            key = tuple((r.get(c) or "").strip() for c in allc)
            if key in seen:
                continue
            seen.add(key)
            out.append(r)
        write_csv(target, out, allc)
    # sources
    src, target = {}, os.path.join(data, "sources", "sources.csv")
    if append and os.path.exists(target):
        for r in read_csv(target):
            src[r["source_id"]] = r
    for b in batches:
        p = os.path.join(stg, b, "sources.csv")
        if not os.path.exists(p):
            continue
        for r in read_csv(p):
            sid = (r.get("source_id") or "").strip()
            if not sid:
                continue
            if sid in src:
                if (src[sid].get("url") or "") != (r.get("url") or "") and r.get("url"):
                    log.append(f"- source {sid}: url differs ({src[sid].get('url')} vs {r.get('url')} in {b})")
                continue
            src[sid] = r
    write_csv(target, sorted(src.values(), key=lambda r: r["source_id"]), SRC_COLS)
    counts = "\n".join(f"- {k}: {len(v)}" for k, v in recs.items())
    with open(os.path.join(stg, "merge_report.md"), "w", encoding="utf-8") as f:
        f.write(f"# Merge report\n\nBatches: {', '.join(batches)}\n\n## Record counts\n{counts}\n- sources: {len(src)}\n\n## Log\n" + "\n".join(log) + "\n")
    print(counts)
    print(f"sources: {len(src)}; log lines: {len(log)}")


if __name__ == "__main__":
    main()
