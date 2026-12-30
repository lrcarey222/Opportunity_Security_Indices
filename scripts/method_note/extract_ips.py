"""How NEIS thinks (US batteries), step 0: save the battery cells of an IPS run beside the note.

Reads the US bundle that scripts/44 writes and keeps one row per battery step and barrier.
Usage: python extract_ips.py <policy-strength.json from the 0.10.0 run>
"""
import csv, json, pathlib, sys

NOTE = pathlib.Path(__file__).resolve().parents[2] / "docs" / "how_neis_thinks_batteries"
FIELDS = ["stage", "strength", "strength_lower", "strength_upper", "strength_before_cap", "intensity", "n_policies", "confidence",
          "barrier", "gateway", "weight", "coverage", "n_policies_on_barrier", "best_policy"]


def table(bundle):
    assert bundle["methodology_version"] == "0.10.0", bundle["methodology_version"]
    out = []
    for c in bundle["cells"]:
        if c["tech"] != "Batteries":
            continue
        s = c["summary"]
        head = [c["stage"]] + [round(s[k], 2) for k in ("strength", "strength_lower", "strength_upper", "strength_before_gateway_cap", "intensity")] + [s["n_records"], s["confidence"]]
        for b in c["coverage"]:
            out.append(head + [b["label"], b["gateway"], b["weight"], round(b["coverage"], 4), b["n_policies"], b["best_policy"] or ""])
    return out


if __name__ == "__main__":
    data = table(json.loads(pathlib.Path(sys.argv[1]).read_text(encoding="utf-8")))
    with open(NOTE / "ips_0.10.0_batteries.csv", "w", encoding="utf-8", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(FIELDS)
        w.writerows(data)
    print(len(data), "rows")
