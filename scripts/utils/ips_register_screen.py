"""Screen the policy register's 2025-26 NIPO policies into an IPS set (docs/policy_register.md).

The country screens (ips_<iso>_screen.py) cover NIPO entries the NIPO pipeline linked to technology x stage cells. Many
2025-26 announcements never got that link, so the register's statement policies are screened here, one decision per
policy, in <set_dir>/register_decisions.csv:

  register_policy_id, policy_name, decision, record_id, reason
    decision  fold     the policy belongs to an existing record (record_id)
              new      a new record written for it in records.yml (record_id)
              exclude  outside the set's 11 technologies or not a support instrument (reason)
              review   needs research before a call (reason); stays unlinked

Each decision is expanded to the policy's entries (data/processed/policy_register/nipo_entry_policy.csv) and written to
<set_dir>/nipo_screen_register.csv. Entries already in nipo_screen.csv keep that screen's decision and are skipped.
Then run scripts/utils/ips_sync_record_ids.py <set_dir> to copy the folded entries into the records' nipo_ids.

Usage: python scripts/utils/ips_register_screen.py <set_dir> <nipo_entry_policy.csv> <ISO3> [<statement_policies.csv>]
"""
import csv, os, sys, collections

DECISION = {"fold": "programme", "new": "programme", "exclude": "excluded", "review": "review"}


def main(set_dir, entries_path, iso, stmt_path=None):
    dec_path = os.path.join(set_dir, "register_decisions.csv")
    decisions = {r["register_policy_id"]: r for r in csv.DictReader(open(dec_path, encoding="utf-8"))}
    bad = [k for k, r in decisions.items() if r["decision"] not in DECISION or (r["decision"] in ("fold", "new") and not r["record_id"])]
    if bad:
        sys.exit(f"bad decisions (unknown decision or no record_id): {bad}")
    screened = {r["entry_id"] for r in csv.DictReader(open(os.path.join(set_dir, "nipo_screen.csv"), encoding="utf-8"))}
    out, skipped, seen = [], 0, set()
    for e in csv.DictReader(open(entries_path, encoding="utf-8")):
        d = decisions.get(e["policy_id"])
        if d is None or e["in_statement_scope"] != "TRUE":
            continue
        seen.add(e["policy_id"])
        if e["entry_id"] in screened:
            skipped += 1
            continue
        out.append({"entry_id": e["entry_id"], "decision": DECISION[d["decision"]],
                    "record_id": d["record_id"] if d["decision"] in ("fold", "new") else "",
                    "reason": d["reason"], "register_policy_id": e["policy_id"]})
    path = os.path.join(set_dir, "nipo_screen_register.csv")
    with open(path, "w", encoding="utf-8", newline="") as f:
        w = csv.DictWriter(f, fieldnames=["entry_id", "decision", "record_id", "reason", "register_policy_id"], lineterminator="\n")
        w.writeheader()
        w.writerows(sorted(out, key=lambda x: int(x["entry_id"])))
    print(path, dict(collections.Counter(o["decision"] for o in out)), f"({skipped} entries already in nipo_screen.csv)")
    print("policies by decision:", dict(collections.Counter(d["decision"] for d in decisions.values())))
    stale = set(decisions) - seen
    if stale:
        print("  decisions for policies not in the register:", sorted(stale))
    if stmt_path:
        todo = [r for r in csv.DictReader(open(stmt_path, encoding="utf-8"))
                if r["iso"] == iso and not r["ips_records"] and r["policy_id"] not in decisions]
        for r in todo:
            print("  NO DECISION", r["policy_id"], r["policy_name"])


if __name__ == "__main__":
    main(*sys.argv[1:5])
