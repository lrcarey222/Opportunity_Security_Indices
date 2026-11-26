"""Shared runner for the country screens (scripts/utils/ips_jpn_screen.py, ips_kor_screen.py): every candidate row is
folded into a programme record or excluded with a reason; anything left is written as `unassigned` and printed."""
import csv, collections, re


class Screen:
    def __init__(self):
        self.R, self.X, self.XT, self.RT = {}, {}, [], []

    def fold(self, rec, ids):
        for i in ids:
            self.R[str(i)] = rec

    def excl(self, reason, ids):
        for i in ids:
            self.X[str(i)] = reason

    def fold_title(self, rec, pattern):
        """Fold every candidate not listed by id whose title matches the regex (checked before title exclusions)."""
        self.RT.append((re.compile(pattern), rec))

    def excl_title(self, reason, pattern):
        """Exclude every candidate not listed elsewhere whose title matches the regex (e.g. all tariff concession orders)."""
        self.XT.append((re.compile(pattern), reason))

    def run(self, src, id_col, out_path, out_id, value_col=None, title_col="title"):
        rows = list(csv.DictReader(open(src, encoding="utf-8", errors="replace")))
        out, sums, left = [], collections.defaultdict(float), []
        for r in rows:
            i = r[id_col]
            if i in self.R:
                out.append({out_id: i, "decision": "programme", "record_id": self.R[i], "reason": ""})
                if value_col:
                    try: sums[self.R[i]] += float(r[value_col])
                    except ValueError: pass
            elif i in self.X:
                out.append({out_id: i, "decision": "excluded", "record_id": "", "reason": self.X[i]})
            elif any(rx.search(r[title_col]) for rx, _ in self.RT):
                rec = next(rc for rx, rc in self.RT if rx.search(r[title_col]))
                out.append({out_id: i, "decision": "programme", "record_id": rec, "reason": ""})
                if value_col:
                    try: sums[rec] += float(r[value_col])
                    except ValueError: pass
            elif any(rx.search(r[title_col]) for rx, _ in self.XT):
                out.append({out_id: i, "decision": "excluded", "record_id": "", "reason": next(why for rx, why in self.XT if rx.search(r[title_col]))})
            else:
                out.append({out_id: i, "decision": "unassigned", "record_id": "", "reason": "not screened"}); left.append(r)
        with open(out_path, "w", encoding="utf-8", newline="") as f:
            w = csv.DictWriter(f, fieldnames=[out_id, "decision", "record_id", "reason"], lineterminator="\n"); w.writeheader()
            w.writerows(sorted(out, key=lambda x: int(x[out_id])))
        print(out_path, dict(collections.Counter(o["decision"] for o in out)))
        for k in sorted(sums): print(f"  {k:36s} USD {sums[k]:,.1f}m")
        for r in left: print("  UNASSIGNED", r[id_col], r[title_col][:100])
        stale = (set(self.R) | set(self.X)) - {r[id_col] for r in rows}
        if stale: print("  listed but not a candidate:", sorted(stale, key=int))
