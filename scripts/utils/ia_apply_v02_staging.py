"""Institutional Atlas v0.2: apply research staging (data/institutional_atlas/_staging_v02/<batch>/) to the canonical data.

  program_sector_node.csv        replaces ALL Atlas sector rows of each program it covers (v0.1 rows kept in baselines/)
  ips_mapping_review.csv         appended to crosswalks/ips_mapping_review.csv (one row per IPS mapping reviewed)
  program_updates.yml            implementation_status, status_note, expiration_date, snapshots; sources appended;
                                 a history entry records every status change
  institution_updates.yml        financial_position, staffing, eligibility_restrictions, operational_status, status_note
  authority_committee_review.csv updates basis / citation of reviewed links, removes 'remove' rows, adds new links
  sources.csv                    new source ids appended
  *.md                           reviewer notes -> review_queue/batch_notes/v02_<batch>_<file>.md

Usage: python -I scripts/utils/ia_apply_v02_staging.py <repo_root>
"""
import csv
import os
import shutil
import sys

import yaml

PROV = ["source_id", "source_location", "effective_date", "date_accessed", "geography", "verification_status", "limitations"]
RANK = {"ai_extracted": 1, "source_checked": 2, "researcher_verified": 3}


def rcsv(p):
    if not os.path.exists(p):
        return [], []
    with open(p, encoding="utf-8-sig", newline="") as f:
        r = csv.DictReader(f)
        return list(r.fieldnames or []), [dict(x) for x in r]


def wcsv(p, cols, rows):
    with open(p, "w", encoding="utf-8", newline="") as f:
        w = csv.DictWriter(f, fieldnames=cols, extrasaction="ignore")
        w.writeheader()
        for r in rows:
            w.writerow({c: ("" if r.get(c) is None else r.get(c)) for c in cols})


def ly(p):
    return yaml.safe_load(open(p, encoding="utf-8"))


def dy(p, obj):
    hdr = [l for l in open(p, encoding="utf-8").read().split("\n")[:3] if l.startswith("#")]
    with open(p, "w", encoding="utf-8") as f:
        f.write("\n".join(hdr) + "\n")
        yaml.safe_dump(obj, f, sort_keys=False, allow_unicode=True, width=120)


def add_sources(rec, new_prov):
    if not new_prov:
        return
    p = rec.setdefault("provenance", {})
    have = {(s.get("source_id"), s.get("location")) for s in p.get("sources") or []}
    for s in new_prov.get("sources") or []:
        if isinstance(s, str):
            s = {"source_id": s}
        if (s.get("source_id"), s.get("location")) not in have:
            p.setdefault("sources", []).append(s)
    if RANK.get(new_prov.get("verification_status"), 0) > RANK.get(p.get("verification_status"), 0):
        p["verification_status"] = new_prov["verification_status"]
    if new_prov.get("date_accessed"):
        p["date_accessed"] = new_prov["date_accessed"]


def main():
    root = sys.argv[1]
    data = os.path.join(root, "data", "institutional_atlas")
    stg = os.path.join(data, "_staging_v02")
    xw = os.path.join(data, "crosswalks")
    batches = sorted(d for d in os.listdir(stg) if os.path.isdir(os.path.join(stg, d)))
    log = []

    # ---- sector rows ----
    cols, rows = rcsv(os.path.join(xw, "program_sector_node.csv"))
    new_rows, covered = [], set()
    for b in batches:
        c, r = rcsv(os.path.join(stg, b, "program_sector_node.csv"))
        for x in r:
            x.pop(None, None)
        covered |= {x["program_id"] for x in r}
        new_rows += r
        cols += [k for k in c if k and k not in cols]
    kept = [x for x in rows if x["program_id"] not in covered]
    seen, out = set(), []
    for x in kept + new_rows:
        k = tuple((x.get(c) or "").strip() for c in cols)
        if k not in seen:
            seen.add(k)
            out.append(x)
    wcsv(os.path.join(xw, "program_sector_node.csv"), cols, out)
    log.append(f"program_sector_node: {len(rows)} -> {len(out)} rows; {len(covered)} programs re-mapped")

    # ---- IPS review ----
    rv_cols = ["program_id", "ips_policy_id", "tech", "stage", "ips_reach", "verdict", "atlas_basis", "note"] + PROV
    rv = []
    for b in batches:
        _, r = rcsv(os.path.join(stg, b, "ips_mapping_review.csv"))
        for x in r:
            x.setdefault("verification_status", "ai_extracted")
            x.setdefault("date_accessed", "2026-12-14")
        rv += r
    if rv:
        wcsv(os.path.join(xw, "ips_mapping_review.csv"), rv_cols, rv)
    log.append(f"ips_mapping_review: {len(rv)} rows")

    # ---- program updates ----
    P = ly(os.path.join(data, "programs.yml"))
    idx = {p["program_id"]: p for p in P["programs"]}
    n_status = 0
    for b in batches:
        f = os.path.join(stg, b, "program_updates.yml")
        if not os.path.exists(f):
            continue
        for u in (ly(f) or {}).get("programs") or []:
            p = idx.get(u.get("program_id"))
            if p is None:
                log.append(f"  unknown program in {b}: {u.get('program_id')}")
                continue
            old = p.get("implementation_status")
            new = u.get("implementation_status")
            if new and new != old:
                p["implementation_status"] = new
                p.setdefault("history", []).append({"date": "2026-12-14", "change": f"v0.2 status review: {old} -> {new}"})
                n_status += 1
            for k in ("status_note", "expiration_date", "snapshots"):
                if u.get(k):
                    p[k] = u[k]
            add_sources(p, u.get("provenance"))
    dy(os.path.join(data, "programs.yml"), P)
    log.append(f"programs: {n_status} status changes")

    # ---- institution updates ----
    I = ly(os.path.join(data, "institutions.yml"))
    iidx = {r["institution_id"]: r for r in I["institutions"]}
    for b in batches:
        f = os.path.join(stg, b, "institution_updates.yml")
        if not os.path.exists(f):
            continue
        for u in (ly(f) or {}).get("institutions") or []:
            r = iidx.get(u.get("institution_id"))
            if r is None:
                continue
            for k in ("financial_position", "staffing", "eligibility_restrictions", "operational_status", "status_note"):
                if u.get(k):
                    r[k] = u[k]
            srcs = [{"source_id": x.get("source_id"), "location": x.get("location")} for x in u.get("financial_position") or [] if x.get("source_id")]
            add_sources(r, {"sources": srcs, **(u.get("provenance") or {})})
            log.append(f"institution {r['institution_id']}: {len(u.get('financial_position') or [])} financial positions")
    dy(os.path.join(data, "institutions.yml"), I)

    # ---- committee review ----
    ac_cols, ac = rcsv(os.path.join(xw, "authority_committee.csv"))
    key = lambda x: (x["authority_id"], x["committee_id"], str(x.get("congress") or "119"))
    aidx = {key(x): x for x in ac}
    removed = added = changed = 0
    for b in batches:
        _, r = rcsv(os.path.join(stg, b, "authority_committee_review.csv"))
        for x in r:
            k = key(x)
            nb = (x.get("new_basis") or "").strip()
            if nb == "remove" or x.get("verdict") == "removed":
                if k in aidx:
                    del aidx[k]
                    removed += 1
                continue
            row = aidx.get(k) or {"authority_id": k[0], "committee_id": k[1], "congress": k[2]}
            if k not in aidx:
                added += 1
            else:
                changed += 1
            row["jurisdiction_basis"] = nb or row.get("jurisdiction_basis") or "inferred"
            for c in ("rule_citation", "source_id", "source_location", "date_accessed", "verification_status"):
                if x.get(c):
                    row[c] = x[c]
            if x.get("note"):
                row["limitations"] = (x.get("verdict", "") + ": " + x["note"]).strip(": ")
            aidx[k] = row
    wcsv(os.path.join(xw, "authority_committee.csv"), ac_cols, list(aidx.values()))
    log.append(f"authority_committee: {changed} reviewed, {added} added, {removed} removed")

    # ---- sources ----
    s_cols, s_rows = rcsv(os.path.join(data, "sources", "sources.csv"))
    have = {x["source_id"] for x in s_rows}
    n = 0
    for b in batches:
        _, r = rcsv(os.path.join(stg, b, "sources.csv"))
        for x in r:
            if x.get("source_id") and x["source_id"] not in have:
                s_rows.append(x)
                have.add(x["source_id"])
                n += 1
    wcsv(os.path.join(data, "sources", "sources.csv"), s_cols, sorted(s_rows, key=lambda x: x["source_id"]))
    log.append(f"sources: {n} added")

    # ---- notes ----
    nd = os.path.join(data, "review_queue", "batch_notes")
    for b in batches:
        for fn in os.listdir(os.path.join(stg, b)):
            if fn.endswith(".md"):
                shutil.copy(os.path.join(stg, b, fn), os.path.join(nd, f"v02_{b}_{fn}"))
    print("\n".join(log))


if __name__ == "__main__":
    main()
