"""Fetch baseline HS6 tariffs (MFN and preferential, by partner) from UNCTAD TRAINS through the World Bank WITS API.

    python -I scripts/fetchers/wits_tariffs.py \
        data/reference/energy_hs6_master.csv data/reference/tariff_importers.csv data/raw/wits_tariffs

No key, no login, standard library only. Resumable: one raw response per call under <out>/xml, never fetched twice;
delete a file to refresh it. Importers and their WITS codes come from tariff_importers.csv (iso3, wits_code).

For each importer:
  bilateral   every partner's rates in the latest year with preferential rows (reported ad valorem rates), and the MFN
              rows of the same year with ad valorem equivalents of specific duties (aveestimated);
  mfn_latest  the MFN rows of the latest later year the API answers for. Its availability list stops at 2021, but it serves
              MFN rates for 2022 and 2023, so later years are probed one by one, not read from the list.

Writes wits_bilateral_hs6.csv, wits_mfn_latest_hs6.csv, wits_partner_codes.csv and fetch_log.csv. The fetch log has one
row per importer and block, including importers for which the API returned nothing.

Terms: World Bank Data Catalog 0040255 (public, custom licence; UNCTAD TRAINS terms apply). Publish derived figures with
attribution, not the raw rows.
"""
import csv
import os
import sys
import time
import urllib.error
import urllib.request
import xml.etree.ElementTree as ET
from concurrent.futures import ThreadPoolExecutor
from datetime import date

WITS = "https://wits.worldbank.org/API/V1"
NS = {"wits": "http://wits.worldbank.org"}
CHUNK = 20    # the API answers 400 above 24 product codes per request
MFN_LAST_YEAR = date.today().year
WORKERS = 4   # parallel requests: polite, and enough for a full run in minutes
FIELDS = ["reporter_iso", "reporter_code", "partner_code", "hs6", "year", "datatype", "tariff_type", "simple_avg",
          "min_rate", "max_rate", "n_lines", "n_pref_lines", "n_mfn_lines", "n_na_lines", "nomenclature"]
ATTRS = {"tariff_type": "TARIFFTYPE", "simple_avg": "OBS_VALUE", "min_rate": "MIN_RATE", "max_rate": "MAX_RATE",
         "n_lines": "TOTALNOOFLINES", "n_pref_lines": "NBR_PREF_LINES", "n_mfn_lines": "NBR_MFN_LINES",
         "n_na_lines": "NBR_NA_LINES", "nomenclature": "NOMENCODE", "year": "TIME_PERIOD"}


def get(url, tries=4):
    err = None
    for i in range(tries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": "research data fetch"})
            with urllib.request.urlopen(req, timeout=120) as r:
                return r.read()
        except urllib.error.HTTPError as e:
            if e.code == 404:  # the API's "no records found"
                return e.read() or b"Not Found"
            err = e
        except (urllib.error.URLError, TimeoutError, ConnectionError) as e:
            err = e
        time.sleep(4 * (i + 1))
    raise RuntimeError(f"failed after {tries} tries: {url}: {err}")


def cached(url, path):
    if os.path.exists(path):
        with open(path, "rb") as f:
            return f.read()
    raw = get(url)
    tmp = path + ".part"
    with open(tmp, "wb") as f:
        f.write(raw)
    os.replace(tmp, path)
    return raw


def basket_codes(path):
    with open(path, encoding="utf-8-sig", newline="") as f:
        rows = [r for r in csv.DictReader(f) if r["excluded"].strip().upper() != "TRUE"]
    return sorted({r["hs6"].strip().zfill(6) for r in rows})


def available_years(raw):
    """(year, number of preferential partners) for each year the API lists."""
    try:
        root = ET.fromstring(raw.decode("utf-8-sig"))
    except ET.ParseError:
        return []
    out = []
    for rep in root.findall(".//wits:reporter", NS):
        partners = (rep.findtext("wits:partnerlist", "", NS) or "").split(";")
        out.append((int(rep.findtext("wits:year", "0", NS)), sum(1 for p in partners if p and p != "000")))
    return out


def parse(raw, iso, datatype):
    text = raw.decode("utf-8-sig", errors="replace")
    if not text.lstrip().startswith("<"):
        return []
    rows = []
    for s in ET.fromstring(text).iter():
        if not s.tag.endswith("Series"):
            continue
        for o in s:
            if o.tag.endswith("Obs"):
                row = {"reporter_iso": iso, "reporter_code": s.get("REPORTER"), "partner_code": s.get("PARTNER"),
                       "hs6": s.get("PRODUCTCODE"), "datatype": datatype}
                row.update({k: o.get(v) for k, v in ATTRS.items()})
                rows.append(row)
    return rows


def write_csv(path, fields, rows):
    with open(path, "w", encoding="utf-8", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields)
        w.writeheader()
        w.writerows(rows)


def main(basket, importers, out):
    os.makedirs(os.path.join(out, "xml"), exist_ok=True)
    codes = basket_codes(basket)
    chunks = [codes[i:i + CHUNK] for i in range(0, len(codes), CHUNK)]
    with open(importers, encoding="utf-8-sig", newline="") as f:
        reps = [(r["iso3"].strip(), r["wits_code"].strip().zfill(3)) for r in csv.DictReader(f)]
    print(f"{len(codes)} codes, {len(reps)} importers", flush=True)

    def xml(name):
        return os.path.join(out, "xml", name)

    with ThreadPoolExecutor(WORKERS) as pool:
        avail = dict(pool.map(lambda r: (r[0], available_years(cached(
            f"{WITS}/wits/datasource/trn/dataavailability/country/{r[1]}/year/all", xml(f"avail_{r[1]}.xml")))), reps))

        def fetch(job):
            (_, iso, code, partner, year, dt), i = job
            # The code list is part of the name, so a changed basket never reads another basket's responses.
            tag = f"{code}_{partner}_{year}_{dt}_{chunks[i][0]}_{chunks[i][-1]}_{len(chunks[i])}"
            url = (f"{WITS}/SDMX/V21/datasource/TRN/reporter/{code}/partner/{partner}/product/{';'.join(chunks[i])}"
                   f"/year/{year}/datatype/{dt}")
            return parse(cached(url, xml(tag + ".xml")), iso, dt)

        def latest_mfn(rep):
            """The latest year after the preference year with MFN rows, looking at two blocks of codes."""
            iso, code = rep
            start = max((y for y, n in avail[iso] if n > 0), default=2014)
            for year in range(MFN_LAST_YEAR, start, -1):
                block = ("mfn_latest", iso, code, "000", year, "aveestimated")
                if any(fetch((block, i)) for i in (0, len(chunks) // 2)):
                    return block
            return None

        latest = dict(zip([r[0] for r in reps], pool.map(latest_mfn, reps)))
        blocks = []  # (file, iso, code, partner, year, datatype)
        for iso, code in reps:
            pref = max((y for y, n in avail[iso] if n > 0), default=None)
            if pref:
                blocks += [("bilateral", iso, code, "all", pref, "reported"),
                           ("bilateral", iso, code, "000", pref, "aveestimated")]
            if latest[iso]:
                blocks.append(latest[iso])

        jobs = [(b, i) for b in blocks for i in range(len(chunks))]
        print(f"{len(jobs)} calls", flush=True)
        results = {}
        for n, (job, rows) in enumerate(zip(jobs, pool.map(fetch, jobs)), 1):
            results.setdefault(job[0], []).extend(rows)
            if n % 100 == 0:
                print(f"{n}/{len(jobs)}", flush=True)

    for block, name in (("bilateral", "wits_bilateral_hs6.csv"), ("mfn_latest", "wits_mfn_latest_hs6.csv")):
        write_csv(os.path.join(out, name), FIELDS, [r for b in blocks if b[0] == block for r in results[b]])
    log = [{"reporter_iso": b[1], "block": b[0], "year": b[4], "datatype": b[5], "rows": len(results[b])} for b in blocks]
    log += [{"reporter_iso": iso, "block": "none", "year": "", "datatype": "", "rows": 0}
            for iso, _ in reps if not avail[iso] and not latest[iso]]
    write_csv(os.path.join(out, "fetch_log.csv"), ["reporter_iso", "block", "year", "datatype", "rows"], log)

    root = ET.fromstring(cached(f"{WITS}/wits/datasource/trn/country/ALL", xml("countries.xml")).decode("utf-8-sig"))
    write_csv(os.path.join(out, "wits_partner_codes.csv"), ["code", "iso3", "name", "is_group"],
              [{"code": c.get("countrycode"), "iso3": c.findtext("wits:iso3Code", "", NS),
                "name": c.findtext("wits:name", "", NS), "is_group": c.get("isgroup")}
               for c in root.findall(".//wits:country", NS)])
    print("done", flush=True)


if __name__ == "__main__":
    if len(sys.argv) != 4:
        sys.exit(__doc__)
    main(*sys.argv[1:])
