"""Turn the Phase 2 desk-research workflow result into interim files the pipeline loads.

Input:  data/raw/phase2_research/workflow_result.json  ({"research": [...], "verdict": {...}})
Output: data/interim/phase2_research__evidence.csv      findings, summaries, focal-site notes, interventions, stakeholders
        data/interim/research_adjustments.csv           accepted rating changes (read by assess.py)
        data/interim/phase2_research__adjustment_log.csv every proposal with the adversarial reviewer's decision
        data/interim/phase2_research__gaps.csv          candidate-specific data gaps (read by assess.py)
        data/interim/phase2_research__source.json       manifest

Only adjustments the cross-candidate reviewer accepted are applied, and never more than one step.
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import INTERIM, RAW, write_source  # noqa: E402

SRC = "phase2_research"
DIR = {"positive": "+", "negative": "-", "neutral": "0"}
STEP = {"Low": 0, "Moderate": 1, "High": 2}


def main() -> None:
    res = json.loads((RAW / SRC / "workflow_result.json").read_text(encoding="utf-8"))
    research, verdict = res["research"], res.get("verdict") or {}
    flagged = {(f.get("candidate_id"), f.get("source_url")) for f in verdict.get("finding_issues", []) if f.get("source_url")}

    ev, gaps, log = [], [], []
    for r in research:
        cid = r["candidate_id"]
        base = {"source_id": SRC, "geo_id": cid, "source_date": "2026-11"}
        ev.append({**base, "dimension_id": "summary", "finding": r["summary"], "direction": "0",
                   "source_name": "Phase 2 desk research synthesis", "source_url": ""})
        ev.append({**base, "dimension_id": "focal_zone", "finding": r["focal_zone_notes"], "direction": "0",
                   "source_name": "Phase 2 desk research synthesis", "source_url": ""})
        for f in r["findings"]:
            if (cid, f.get("source_url")) in flagged:
                continue
            ev.append({**base, "dimension_id": f["dimension_id"], "finding": f["finding"],
                       "direction": DIR.get(f["direction"], "0"), "source_name": f["source_name"],
                       "source_url": f["source_url"], "source_date": f.get("source_date") or ""})
        for i in r["interventions"]:
            ev.append({**base, "dimension_id": "intervention", "direction": "0", "source_name": "Phase 2 desk research",
                       "source_url": "", "finding": f"{i['intervention']} (addresses {i['dimension_id']}; lead: {i['lead_actors']})"})
        for s in r["stakeholders"]:
            ev.append({**base, "dimension_id": "stakeholder", "direction": "0", "source_name": "Phase 2 desk research",
                       "source_url": "", "finding": f"{s['organization']} ({s['type']}: {s['role']})"})
        for g in r["data_gaps"]:
            gaps.append({"candidate_id": cid, "dimension_id": g["dimension_id"], "gap": g["gap"], "tag": g["tag"],
                         "recommended_engagement": g["recommended_engagement"], "priority": "High"})
        for a in r["proposed_adjustments"]:
            log.append({"candidate_id": cid, "dimension_id": a["dimension_id"], "current_rating": a["current_rating"],
                        "proposed_rating": a["proposed_rating"], "proposer_confidence": a["confidence"],
                        "proposer_rationale": a["rationale"], "source_urls": " ".join(a.get("source_urls", []))})

    log = pd.DataFrame(log)
    dec = pd.DataFrame(verdict.get("decisions", []))
    if len(log) and len(dec):
        log = log.merge(dec[["candidate_id", "dimension_id", "accept", "final_rating", "confidence", "reason"]]
                        .rename(columns={"confidence": "final_confidence", "reason": "reviewer_reason"}),
                        on=["candidate_id", "dimension_id"], how="left")
    else:
        log = log.assign(accept=False, final_rating=None, final_confidence=None, reviewer_reason="not reviewed")
    log["accept"] = log["accept"].fillna(False).astype(bool)
    ok = log[log.accept & log.final_rating.isin(STEP)].copy()
    ok = ok[(ok.final_rating.map(STEP) - ok.current_rating.map(STEP)).abs() <= 1]
    adj = pd.DataFrame({"candidate_id": ok.candidate_id, "dimension_id": ok.dimension_id,
                        "proposed_rating": ok.final_rating, "confidence": ok.final_confidence,
                        "rationale": ok.proposer_rationale.str.slice(0, 300) + " | reviewer: " +
                        ok.reviewer_reason.fillna("").str.slice(0, 200) + " | " + ok.source_urls.str.slice(0, 300)})

    pd.DataFrame(ev).to_csv(INTERIM / f"{SRC}__evidence.csv", index=False)
    adj.to_csv(INTERIM / "research_adjustments.csv", index=False)
    log.to_csv(INTERIM / f"{SRC}__adjustment_log.csv", index=False)
    pd.DataFrame(gaps).to_csv(INTERIM / f"{SRC}__gaps.csv", index=False)
    write_source(SRC, name="Phase 2 desk research (AIZ pilot)", publisher="Analyst desk research via public web sources",
                 url="", license="Cited public sources; see evidence source_url", tag="R",
                 vintage="2026-11", geography="candidate",
                 method="One research agent per candidate (public web sources, cited), then an adversarial "
                        "cross-candidate reviewer who accepted or rejected each proposed one-step rating change and "
                        "spot-checked URLs.",
                 limitations="Desk research only; no stakeholder interviews. Coverage is a sample of Tier 1 candidates. "
                             "Findings flagged by the reviewer were dropped. Calibration notes: "
                             + str(verdict.get("calibration_notes", ""))[:1500])
    print(f"evidence {len(ev)} rows; proposals {len(log)}, accepted {len(adj)} "
          f"({(adj.proposed_rating != ok.current_rating).sum()} rating changes); gaps {len(gaps)}; "
          f"dropped findings {len(flagged)}")


if __name__ == "__main__":
    main()
