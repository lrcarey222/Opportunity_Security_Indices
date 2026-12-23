"""Look up expert-review-memo facts while writing a memo source (docs/expert_review_memos/README.md).

    python -I scripts/utils/expert_memo_facts.py '<regex on the key>' [--csv outputs/expert_review_memos/facts.csv] [--all]

Prints key = display | year | source | basis for every key matching the regex (first 400 unless --all).
Build the table first with: Rscript scripts/83_build_expert_review_memos.R --facts
"""

import argparse
import csv
import re
import sys


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("pattern")
    ap.add_argument("--csv", default="outputs/expert_review_memos/facts.csv")
    ap.add_argument("--all", action="store_true")
    a = ap.parse_args()
    pat = re.compile(a.pattern)
    n = 0
    with open(a.csv, encoding="utf-8") as f:
        for r in csv.DictReader(f):
            if pat.search(r["key"]):
                print(f"{r['key']} = {r['display']} | {r['year']} | {r['source']} | {r['basis']}")
                n += 1
                if n >= 400 and not a.all:
                    print("... (more; pass --all)")
                    break
    return 0


if __name__ == "__main__":
    sys.exit(main())
