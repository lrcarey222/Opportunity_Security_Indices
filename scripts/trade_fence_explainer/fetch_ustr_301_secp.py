"""Parse the annexes of the 14 USTR Section 301 structural-excess-capacity notices (pre-publication FRNs of
25 November 2026) into one machine-readable table of HTSUS provisions.

Input: the notices as downloaded from ustr.gov into data/raw/ustr_301_secp_2026-11-25/<ECON>_FRN.pdf (see the
README there). Output: data/reference/trade_fence_explainer/ustr_301_excess_capacity_hts.csv, one row per economy x
annex x HTSUS provision, with the page of the notice it is on. Run: python scripts/trade_fence_explainer/fetch_ustr_301_secp.py
(needs pypdf). Paths are relative to the repository root (the working directory)."""
import csv
import os
import re
import sys

import pypdf

RAW = os.path.join('data', 'raw', 'ustr_301_secp_2026-11-25')
OUT = os.path.join('data', 'reference', 'trade_fence_explainer', 'ustr_301_excess_capacity_hts.csv')
ECON = {'BGD': 'Bangladesh', 'KHM': 'Cambodia', 'CHN': 'China', 'EU': 'European Union', 'IND': 'India', 'IDN': 'Indonesia',
        'JPN': 'Japan', 'KOR': 'Korea', 'MYS': 'Malaysia', 'SGP': 'Singapore', 'CHE': 'Switzerland', 'TWN': 'Taiwan',
        'THA': 'Thailand', 'VNM': 'Vietnam'}
CODE = re.compile(r'^(\d{4}\.\d{2}\.\d{2}(?:\.\d{2})?)\s*(.*)$')
SCOPE = re.compile(r'\s(Ex|Aircraft|Pharma)\s*$')
SKIP = re.compile(r'^(Goods of .*|HTSUS|Description|Scope|Limitations|\d{1,3})$')


def clean(s):
    return s.replace('�', "'").replace('', '-').strip()


def parse(econ):
    reader = pypdf.PdfReader(os.path.join(RAW, f'{econ}_FRN.pdf'))
    rows, annex, cur = [], None, None
    for pno, page in enumerate(reader.pages, start=1):
        for line in (page.extract_text() or '').split('\n'):
            s = clean(line)
            if re.match(r'^ANNEX( [AB])?\s*$', s, re.I):  # 'ANNEX', 'ANNEX A' or 'Annex' (Switzerland)
                u = s.upper().strip()
                annex = 'annex_a' if u.endswith(' A') else 'annex_b' if u.endswith(' B') else 'annex'
                cur = None
                continue
            if annex is None or not s or SKIP.match(s):
                continue
            m = CODE.match(s)
            if m:
                cur = {'economy_code': econ, 'economy': ECON[econ], 'annex': annex, 'hts': m.group(1), 'description': m.group(2), 'page': pno}
                rows.append(cur)
            elif cur is not None:
                cur['description'] = (cur['description'] + ' ' + s).strip()
    for r in rows:
        sm = SCOPE.search(' ' + r['description'])
        r['scope_limitation'] = sm.group(1) if sm else ''
        if sm:
            r['description'] = SCOPE.sub('', ' ' + r['description']).strip()
        r['hs6'] = r['hts'].replace('.', '')[:6]
    return rows


def main():
    only = [a for a in sys.argv[1:] if a in ECON]  # re-parse only these economies, keeping the others' rows
    allrows = []
    if only and os.path.exists(OUT):
        allrows = [r for r in csv.DictReader(open(OUT, encoding='utf-8')) if r['economy_code'] not in only]
    for econ in (only or ECON):
        rows = parse(econ)
        n = {a: sum(r['annex'] == a for r in rows) for a in ('annex', 'annex_a', 'annex_b')}
        print(econ, len(rows), n, file=sys.stderr)
        allrows += rows
    with open(OUT, 'w', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, fieldnames=['economy_code', 'economy', 'annex', 'hts', 'hs6', 'description', 'scope_limitation', 'page'])
        w.writeheader()
        w.writerows(allrows)
    print('wrote', OUT, len(allrows), file=sys.stderr)


if __name__ == '__main__':
    main()
