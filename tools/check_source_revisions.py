#!/usr/bin/env python3
"""Check whether a statistics office has REVISED numbers we already store.

The monthly release check looks for new periods only. This script covers the
other case: a value already on the site that the source has since changed.
It replays each stored query against the live API and compares, cell by cell,
with the raw response kept in the shared data store. It is read-only: nothing
in the data store or the repository is written.

Covered: Eurostat (Iran-born and Iranian citizens, all countries), Statistics
Denmark, Statistics Norway, Statistics Sweden.
Not covered (no stored query to replay): CBS Netherlands, Statistics Finland,
BFS Switzerland, ISTAT Italy. For those, re-run the extract script and compare
the rebuilt data/<country>/*.csv with the committed copy.

Usage, from the repository root in the Dropbox working tree:
    python3 tools/check_source_revisions.py [--data /path/to/_data]

Exit status: 0 = no revisions, 1 = at least one revised cell, 2 = a source
could not be checked.
"""
import argparse
import csv
import io
import json
import os
import sys
import urllib.request

EUROSTAT = "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/"
DST = "https://api.statbank.dk/v1/data"
SSB = "https://data.ssb.no/api/v0/en/table/"
SCB = "https://api.scb.se/OV0104/v1/doris/en/ssd/BE/BE0101/"

DK = "denmark/Statistics_Denmark_DST_api/"
NO = "norway/Statistics_Norway_SSB_api/"
SE = "sweden/Statistics_Sweden_SCB_api/"

# (label, url, stored query, stored raw response)
REPLAYS = [
    ("DK age x sex", DST, DK + "query_iran_age_sex_2026.json", DK + "iran_age_sex_2026.csv"),
    ("DK ancestry x sex 1980+", DST, DK + "query_iran_full_history.json", DK + "iran_ancestry_sex_1980_2026.csv"),
    ("DK ancestry trend", DST, DK + "query_iran_herkomst.json", DK + "iran_herkomst_ts.csv"),
    ("DK regions", DST, DK + "query_iran_region_folk1c.json", DK + "iran_by_region_2026_folk1c.csv"),
    ("DK industry Q4 2025", DST, DK + "query_iran_industry_2025q4.json", DK + "iran_industry_2025q4.csv"),
    ("NO population", SSB + "09817", NO + "query_iran_all.json", NO + "iran_all.csv"),
    ("NO regions", SSB + "09817", NO + "query_iran_region_2026.json", NO + "iran_by_region_2026.csv"),
    ("NO sex trend", SSB + "05184", NO + "query_iran_sex_ts.json", NO + "iran_sex_ts_1970_2025.csv"),
    ("NO employment", SSB + "11609", NO + "query_iran_employment.json", NO + "iran_employment_timeseries.csv"),
    ("SE origin", SCB + "BE0101Q/FolkmForUrspCKMv2", SE + "query_iran_ursprung.json", SE + "iran_ursprung_2018_2025.csv"),
    ("SE age x sex trend", SCB + "BE0101E/FodelselandArK", SE + "query_iran_agesex_fullts.json", SE + "iran_agesex_2000_2024.csv"),
    ("SE regions", SCB + "BE0101E/FolkmRegFlandK", SE + "query_iran_region_2024.json", SE + "iran_by_region_2024.csv"),
    ("SE years since arrival", SCB + "BE0101E/UtrikesFoddaAntAr", SE + "query_iran_yrssince.json", SE + "iran_yrssince_agesex_2024.csv"),
]

EUROSTAT_TABLES = [
    ("Eurostat Iran-born", "migr_pop3ctb", "c_birth", "eurostat/iran_born_eurostat.csv"),
    ("Eurostat Iranian citizens", "migr_pop1ctz", "citizen", "eurostat/iran_citizens_eurostat.csv"),
]


def fetch(url, body=None):
    headers = {"Content-Type": "application/json"} if body else {}
    req = urllib.request.Request(url, data=body, headers=headers)
    return urllib.request.urlopen(req, timeout=120).read()


def decode(raw):
    for enc in ("utf-8-sig", "latin-1"):
        try:
            return raw.decode(enc)
        except UnicodeDecodeError:
            pass
    raise ValueError("cannot decode response")


def cells(text):
    """Return {(row key, column): value} for a long (;) or wide (,) table."""
    delim = ";" if text.splitlines()[0].count(";") > text.splitlines()[0].count(",") else ","
    rows = [r for r in csv.reader(io.StringIO(text), delimiter=delim) if r]
    while rows and len(rows[0]) < 3:  # title lines above the header
        rows = rows[1:]
    head, out = rows[0], {}
    if delim == ";":  # long: every column but the last is the key
        for r in rows[1:]:
            out[(tuple(r[:-1]), head[-1])] = r[-1]
        return out
    nkey = sum(1 for c in head if not any(ch.isdigit() for ch in c))
    for r in rows[1:]:
        for col, val in zip(head[nkey:], r[nkey:]):
            out[(tuple(r[:nkey]), col)] = val
    return out


def report(label, stored, live):
    revised = sorted((k, stored[k], live[k]) for k in stored if k in live and stored[k] != live[k])
    gone = [k for k in stored if k not in live]
    print(f"{'REVISED' if revised else 'ok     '}  {label}: {len(stored)} stored cells, "
          f"{len(revised)} revised, {len(gone)} no longer served, {len(set(live) - set(stored))} new")
    for k, a, b in revised[:20]:
        print(f"           {k}: {a} -> {b}")
    return len(revised)


def eurostat(data, label, table, dim, stored_csv):
    d = json.loads(fetch(f"{EUROSTAT}{table}?{dim}=IR&sex=T&age=TOTAL&unit=NR"))
    ids, size = d["id"], d["size"]
    gi, ti = ids.index("geo"), ids.index("time")
    geo = {v: k for k, v in d["dimension"]["geo"]["category"]["index"].items()}
    tim = {v: k for k, v in d["dimension"]["time"]["category"]["index"].items()}
    live = {}
    for k, v in d["value"].items():
        k, idx = int(k), []
        for s in reversed(size):
            idx.append(k % s)
            k //= s
        idx = idx[::-1]
        live[(geo[idx[gi]], int(tim[idx[ti]]))] = float(v)
    with open(os.path.join(data, stored_csv), newline="") as f:
        stored = {(r["geo"], int(r["year"])): float(r["value"]) for r in csv.DictReader(f)}
    return report(f"{label} (source updated {d.get('updated')})", stored, live)


def main():
    here = os.path.dirname(os.path.abspath(__file__))
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--data", default=os.path.normpath(os.path.join(here, "..", "..", "_data")),
                    help="shared data store (default: ../_data beside the repository)")
    data = ap.parse_args().data
    if not os.path.isdir(os.path.join(data, "eurostat")):
        sys.exit(f"data store not found at {data}; pass --data")
    revised, failed = 0, 0
    for label, table, dim, stored_csv in EUROSTAT_TABLES:
        try:
            revised += eurostat(data, label, table, dim, stored_csv)
        except Exception as e:  # network or format trouble: report, keep going
            failed += 1
            print(f"FAILED   {label}: {e}")
    for label, url, query, stored in REPLAYS:
        try:
            with open(os.path.join(data, query), "rb") as f:
                raw = fetch(url, f.read())
            with open(os.path.join(data, stored), "rb") as f:
                kept = f.read()
            if raw == kept:
                print(f"ok       {label}: live response identical to the stored file")
            else:
                revised += report(label, cells(decode(kept)), cells(decode(raw)))
        except Exception as e:
            failed += 1
            print(f"FAILED   {label}: {e}")
    print(f"\n{revised} revised cell(s); {failed} source(s) could not be checked.")
    sys.exit(2 if failed else 1 if revised else 0)


if __name__ == "__main__":
    main()
