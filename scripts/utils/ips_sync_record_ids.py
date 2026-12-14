"""Re-sync the source-id lists of a set's records.yml (nipo_ids, pams_ids, eu_nipo_ids, eu_pams_ids) from its screen
files, after a new GTA NIPO or IEA PAMS extract has been screened: every `programme` row of a screen lists its entry under
its record, so the record's list becomes exactly the screen's (sorted, unique). Lines are rewritten in place, added after
`source_ids` (or after `policy_id` for pams_ids) when a record gains its first id of a kind, and removed when it loses its
last. Prints what changed and any screen record_id with no record (which needs a new record written by hand).

Usage: python scripts/utils/ips_sync_record_ids.py <set_dir> [--check]
"""
import csv, os, re, sys, collections

KINDS = (("nipo_screen.csv", "entry_id", "nipo_ids"), ("nipo_screen_register.csv", "entry_id", "nipo_ids"),
         ("pams_screen.csv", "policy_id", "pams_ids"),
         ("eu_nipo_screen.csv", "entry_id", "eu_nipo_ids"), ("eu_pams_screen.csv", "policy_id", "eu_pams_ids"))


def screen_ids(set_dir):
    out, present = collections.defaultdict(dict), []
    for f, col, key in KINDS:
        p = os.path.join(set_dir, f)
        if not os.path.exists(p):
            continue
        if key not in present:
            present.append(key)
        for r in csv.DictReader(open(p, encoding="utf-8")):
            if r["decision"] == "programme":
                out[r["record_id"]].setdefault(key, set()).add(int(r[col]))
    return out, present


def sync(set_dir, check=False):
    ids, present = screen_ids(set_dir)
    path = os.path.join(set_dir, "records.yml")
    lines = open(path, encoding="utf-8").read().split("\n")
    starts = [i for i, l in enumerate(lines) if l.startswith("  - policy_id: ")]
    seen, changes, out = set(), [], []
    bounds = list(zip(starts, starts[1:] + [len(lines)]))
    out.extend(lines[: starts[0]] if starts else lines)
    for a, b in bounds:
        block = lines[a:b]
        pid = block[0].split(": ", 1)[1].strip()
        seen.add(pid)
        want = ids.get(pid, {})
        for key in present:
            new = sorted(want.get(key, set()))
            rx = re.compile(r"^    " + key + r": \[(.*)\]\s*$")
            at = next((k for k, l in enumerate(block) if rx.match(l)), None)
            old = sorted({int(x) for x in rx.match(block[at]).group(1).split(",") if x.strip()}) if at is not None else []
            if old == new:
                continue
            changes.append((pid, key, len(set(new) - set(old)), len(set(old) - set(new))))
            line = f"    {key}: [{', '.join(map(str, new))}]"
            if at is not None:
                if new:
                    block[at] = line
                else:
                    del block[at]
            elif new:
                anchor = 0 if key == "pams_ids" else next((k for k, l in enumerate(block) if l.startswith("    source_ids:")), 0)
                block.insert(anchor + 1, line)
        out.extend(block)
    missing = sorted(set(ids) - seen)
    if not check and changes:
        open(path, "w", encoding="utf-8", newline="\n").write("\n".join(out))
    return changes, missing


if __name__ == "__main__":
    d = sys.argv[1]
    changes, missing = sync(d, check="--check" in sys.argv)
    for pid, key, add, rem in changes:
        print(f"  {pid:40s} {key:12s} +{add} -{rem}")
    print(f"{os.path.basename(os.path.normpath(d))}: {len(changes)} id lists changed" + ("" if "--check" not in sys.argv else " (check only)"))
    for m in missing:
        print("  NO RECORD for screen record_id", m)
    sys.exit(1 if missing else 0)
