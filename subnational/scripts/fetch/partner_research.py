"""Desk research (tag R): states with dedicated industrial site-readiness / megasite programs or recent
large state commitments to site readiness. Evidence rows by state only; each row cites the page
(or search-indexed page) that was read during the Nov 2026 pilot research pass (~10 minutes, so
coverage is illustrative, not a census of state programs).

Run: python scripts/fetch/partner_research.py
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import write_evidence, write_source  # noqa: E402

SID = "partner_research"

ROWS = [
    # state, dimension, finding, source_name, url, date
    ("MI", "rdy_partner", "Strategic Site Readiness Program: $87.5M of a $100M appropriation allocated to 18 site projects (Feb 2024); SOAR fund (2022) adds cash grants and site funds for large projects.",
     "Michigan Public; Michigan Economic Development Corp. SSRP page", "https://www.michiganpublic.org/economy/2024-02-01/state-of-michigan-gives-business-and-industry-projects-87-5-million-for-development", "2024-02-01"),
    ("NC", "rdy_partner", "Megasites Readiness Program funded with $10M (FY2023-24) and $97.8M (FY2024-25), plus a $10M NC Selectsite Readiness Program for ~15 smaller sites; megasite guidelines revised 2025-2026.",
     "Economic Development Partnership of NC, NC Megasite Readiness Guidelines", "https://edpnc.com/wp-content/uploads/2026/07/NC-Megasite-Readiness-Guidelines.pdf", "2026-07"),
    ("KY", "rdy_partner", "Kentucky Product Development Initiative (site and building readiness): $100M for FY2023-24 and a further $70M for FY2025-26.",
     "Expansion Solutions Magazine, 'Site readiness surge'", "https://www.expansionsolutionsmagazine.com/site-readiness-surge-states-bet-big-to-attract-industrial-investment-and-jobs/", "2025"),
    ("VA", "rdy_partner", "Virginia Business Ready Sites Program announced $40M in site-development grants (Aug 2025).",
     "Virginia Economic Development Partnership press release", "https://www.vedp.org/press-release/2025-08/vbrsp-2025", "2025-08"),
    ("IL", "sup_policy_finance", "FY2026 budget commits $500M to site readiness, $200M of it through DCEO's existing site programs.",
     "Office of the Governor of Illinois press release", "https://gov.illinois.gov/news/press-release.31371.html", "2025"),
    ("AL", "rdy_partner", "SEEDS (Site Evaluation and Economic Development Strategy) grants: third round of $23.2M opened July 2025.",
     "Office of the Governor of Alabama", "https://governor.alabama.gov/newsroom/2025/06/governor-ivey-announces-23-2-million-in-seeds-grants-to-boost-alabamas-economic-growth/", "2025-06"),
    ("LA", "sup_policy_finance", "Act 365 (2025 session) created a $150M FastSites fund to accelerate industrial site readiness.",
     "Strategic Partnerships Inc. summary", "https://www.spartnerships.com/louisiana-launches-150m-fastsites-program-to-accelerate-site-readiness/", "2025"),
    ("NY", "rdy_partner", "POWER UP: $300M program (first $100M in FY2026) to create power-ready, shovel-ready sites; FAST NY awarded $32.6M for high-tech manufacturing sites (Feb 2025).",
     "Office of the Governor of New York", "https://www.governor.ny.gov/news/governor-hochul-announces-launch-300-million-power-program-create-power-ready-and-shovel-ready", "2025-11-26"),
    ("AR", "rdy_partner", "Arkansas Site Development Program awarded $10M to 13 communities.",
     "Site Selection magazine, shovel-ready sites", "https://siteselection.com/shovel-ready-sites/", "2025"),
    ("TN", "rdy_partner", "$17M in Site Development Grants (Feb 2025); eleven communities advancing toward Select Tennessee site certification.",
     "fundsforngos news summary of TNECD announcement", "https://us.fundsforngos.org/news/tennessee-unveils-17-million-investment-in-site-development-grants", "2025-02"),
    ("PA", "rdy_partner", "Pennsylvania invested $39M to fast-track shovel-ready industrial sites (Oct 2025 round).",
     "Construction Owners news", "https://www.constructionowners.com/news/pennsylvania-invests-39m-to-fast-track-shovel-ready-industrial-sites", "2025-10"),
    ("OH", "rdy_power", "JobsOhio and the Governor launched a $100M Energy Opportunity Initiative (Oct 2025) for energy supply to economic development projects.",
     "JobsOhio newsroom", "https://jobsohio.com/newsroom/news-press/gov-dewine-jobsohio-announce-100m-energy-opportunity-initiative", "2025-10"),
]


def main() -> None:
    ev = pd.DataFrame([{"geo_id": s, "dimension_id": d, "finding": f, "direction": "+", "source_name": n,
                        "source_url": u, "source_date": dt} for s, d, f, n, u, dt in ROWS])
    p = write_evidence(SID, ev)
    print(p, len(ev), sorted(ev.geo_id.unique()))
    write_source(
        SID, name="State industrial site-readiness and megasite programs (desk research)",
        publisher="Various state agencies and trade press (see evidence rows)",
        url="see source_url per evidence row", license="Cited facts from public web pages", vintage="2024-2026",
        tag="R", geography="state",
        method=("Targeted web searches (Nov 2026) for state site-readiness, megasite and power-ready site programs; "
                "only programs with a dollar commitment stated in a page read during the pass were recorded."),
        limitations=("Illustrative, not exhaustive: about 12 states recorded in a ~10-minute pass. Known programs not "
                     "verified in this pass (so not recorded) include Ohio's All Ohio Future Fund, Indiana READI/LEAP, "
                     "Georgia, Texas, South Carolina and Mississippi site funds. Several rows rest on trade-press or "
                     "aggregator summaries rather than the state's own release. Absence of a row is not evidence of "
                     "absence of a program. State willingness to partner on a specific AIZ, agency staff capacity and "
                     "the strength of utility/industry/labour partnerships require stakeholder engagement (tag S)."),
    )


if __name__ == "__main__":
    main()
