"""Desk research (tag R): state certified-sites / site-readiness programs and coordinated or expedited
permitting. Only findings read in the cited sources are recorded; states not covered are left blank
(unknown), not 0.

Outputs: data/interim/permit_research__state.csv, permit_research__evidence.csv, permit_research__source.json

Columns of the state table:
  certified_sites_program  1 = state certified-sites programme or state-funded site-readiness / megasite fund
  site_program_type        certification | site fund | both
  expedited_permitting     paid expedited review or third-party review programme (CEI 2025)
  permit_tracking          statewide online permit tracking / timeliness dashboard (CEI 2025)
  interagency_team         interagency coordination office/team for complex projects (CEI 2025)
  permit_timelines         standardised review timelines and/or fee refunds when missed (CEI 2025)
  fast41_mou               MOU with the federal Permitting Council (FAST-41 opt-in, state/federal sync)
  coordinated_permitting   1 if any of the five permitting columns is 1
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import INTERIM, write_evidence, write_source  # noqa: E402

SID = "permit_research"
S = {
    "SS17": ("Site Selection, 'How Do You Certify Success?' (A. Bruns)", "https://siteselection.com/how-do-you-certify-success/", "2017-06-12"),
    "ES24": ("Expansion Solutions, 'State-Led Site Readiness: What You Need to Know' (T. B. Dietz)", "https://www.expansionsolutionsmagazine.com/state-led-site-readiness-what-you-need-to-know/", "2024-04-02"),
    "ES25": ("Expansion Solutions, 'Site Readiness Surge: States Bet Big to Attract Industrial Investment and Jobs' (D. Evans)", "https://www.expansionsolutionsmagazine.com/site-readiness-surge-states-bet-big-to-attract-industrial-investment-and-jobs/", "2025-12-17"),
    "WEDC": ("WEDC, 'Certified in Wisconsin offers assurance to site selectors'", "https://wedc.org/certified-in-wisconsin-offers-assurance-to-site-selectors/", "2024-05-01"),
    "KS20": ("Trade & Industry Development, 'Kansas Launches New Certified Sites Program'", "https://www.tradeandindustrydev.com/region/kansas/ks-kansas-launches-new-certified-sites-program-16823.md", "2020-07-27"),
    "CEI25": ("CEI, 'Laboratories of Bureaucracy: How states are improving environmental permitting' (J. Broughel)", "https://cei.org/wp-content/uploads/2025/07/Fast-Track-Environmental-Permitting-Reform-in-the-States-Final.pdf", "2025-07"),
    "PC": ("Federal Permitting Improvement Steering Council, State partnerships page", "https://www.permitting.gov/resources/states", "accessed 2026-11-13"),
}

# state: (certified_sites_program, site_program_type, program_name, confidence, sources, note)
SITES = {
    "AL": (1, "site fund", "SEEDS Act site grants (2023)", "high", ["ES25"], "$30.1M initial round, $23.5M added Feb 2025"),
    "AR": (1, "site fund", "Arkansas Site Development Program (2024)", "high", ["ES25"], "$10M first round to 13 communities; $50M appropriated over two years"),
    "GA": (1, "certification", "Georgia Ready for Accelerated Development (GRAD)", "high", ["ES24", "SS17"], ">60 pre-checked parcels (2017)"),
    "IL": (1, "site fund", "State site readiness programmes (FY2026 $500M request)", "low", ["ES25"], "$500M requested in FY2026 budget; approval not confirmed in source"),
    "IA": (1, "certification", "IEDA Certified Site Program", "high", ["ES24", "SS17"], "third-party vetted to national standards"),
    "KS": (1, "certification", "Kansas Certified Sites (Dept. of Commerce, 2020)", "high", ["KS20"], "3-year certification; ownership, environmental/cultural, access prerequisites"),
    "KY": (1, "site fund", "Kentucky Product Development Initiative (2022)", "high", ["ES25"], "$100M FY23-24 + $70M FY25-26"),
    "LA": (1, "both", "LED certified business/industrial sites; FastSites fund", "high", ["SS17", "ES24"], "FastSites second round $50M (2026, per ES sidebar)"),
    "MI": (1, "site fund", "Strategic Site Readiness Program (2023)", "high", ["ES25"], "$100M appropriated; $87.5M to 18 projects Jan 2024"),
    "MN": (1, "certification", "Shovel-Ready Certified Site program (DEED)", "high", ["SS17"], "35 sites (2017)"),
    "MS": (1, "both", "Site Development Grant Program (Select / Premier / Ready Sites tiers)", "high", ["ES25"], "~$143M since 2017"),
    "MO": (1, "certification", "Missouri Certified Sites", "high", ["SS17"], "29 sites (2017); replaced Job Ready Sites"),
    "NM": (1, "site fund", "New Mexico Site Readiness Fund (SB 169)", "low", ["ES25"], "$24M proposed"),
    "NY": (1, "both", "FAST NY shovel-ready grants (2022); Build Now-NY certified shovel-ready sites", "high", ["ES25", "SS17"], "~$233M FAST NY awards; further $100M proposed in 2026 budget"),
    "NC": (1, "both", "NC Certified Sites Program (since 2001, EDPNC); product/megasite development funds", "high", ["SS17", "ES24", "ES25"], "~$119M product development appropriations since 2022"),
    "OH": (1, "both", "SiteOhio authentication; All Ohio Future Fund (2023)", "high", ["SS17", "ES25"], "$750M fund, ~$106.6M awarded"),
    "OK": (1, "certification", "Oklahoma Site Ready certified sites", "high", ["SS17"], "38 sites (2017)"),
    "OR": (1, "certification", "Oregon industrial site certification (2011)", "high", ["SS17"], "23 sites (2017)"),
    "PA": (1, "site fund", "PA SITES - Strategic Investments to Enhance Sites (2024)", "high", ["ES25"], "$400M"),
    "SC": (1, "site fund", "State site readiness appropriation", "medium", ["ES25"], "$80M appropriated"),
    "SD": (1, "certification", "South Dakota Certified Ready Sites", "high", ["SS17"], ""),
    "TN": (1, "both", "Select Tennessee Certified Sites (2012) + Site Development Grants, PEP", "high", ["ES24", "SS17"], "48 certified sites (2017)"),
    "VA": (1, "both", "Virginia Business Ready Sites Program (VBRSP)", "high", ["ES24", "ES25"], "~$282M matching grants 2022-24"),
    "WI": (1, "certification", "Certified In Wisconsin (WEDC)", "high", ["WEDC"], "23 sites certified, 15 available (2024)"),
}

# Permitting practices from CEI (2025) Table 1, plus Permitting Council MOUs
EXPEDITED = {"LA": "Expedited Permit Program (2006, pay DEQ overtime)", "NC": "DEQ Express Permitting (fee-based)",
             "PA": "SPEED programme (2024, third-party review)", "HI": "third-party review", "VA": "third-party review",
             "TN": "third-party review"}
TRACKING = {"VA": "Virginia Permit Transparency (VPT) portal (2022)", "WA": "permit timeliness dashboard (data.wa.gov)",
            "IA": "DNR ESDM permit metrics dashboard; EASY Air", "AZ": "myDEQ e-permitting portal (2016)",
            "PA": "DEP Permit Status Tracker (HB 2310, 2024)"}
INTERAGENCY = {"WA": "Governor's Office for Regulatory Innovation and Assistance (ORIA)", "PA": "interagency coordination",
               "VA": "interagency coordination"}
TIMELINES = {"NY": "standardised timelines", "AZ": "standardised timelines (HB 2019, 2023)", "PA": "timelines + fee refunds",
             "NC": "standardised timelines", "MN": "standardised timelines + performance reporting",
             "WA": "fee refunds", "MI": "fee refunds/automatic approvals; permit appeals"}
MOU = {"AK": "Aug 2025 (first statewide MOU)", "ID": "Feb 2026", "TN": "Feb 2026", "UT": "", "MO": "", "GA": "", "LA": "",
       "IA": "", "NV": ""}
OTHER_NOTES = {"IA": "Lean/Kaizen permit process improvement since 2003", "AZ": "Lean management system in ADEQ",
               "CO": "Lean process improvement in CDPHE permitting (no coordinated-permitting programme recorded in sources read)"}

ALL = ["AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME",
       "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI",
       "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY"]


def main() -> None:
    rows, ev = [], []
    for st in ALL:
        r = {"state": st}
        if st in SITES:
            v, typ, name, conf, srcs, note = SITES[st]
            r.update(certified_sites_program=v, site_program_type=typ, program_name=name, site_confidence=conf,
                     site_notes=note, site_url=" ; ".join(S[s][1] for s in srcs))
            for s in srcs:
                ev.append((st, "sup_policy_finance", f"{name}: {note}".rstrip(": "), "+", S[s][0], S[s][1], S[s][2]))
        comps = {"expedited_permitting": EXPEDITED, "permit_tracking": TRACKING, "interagency_team": INTERAGENCY,
                 "permit_timelines": TIMELINES, "fast41_mou": MOU}
        found = []
        for col, d in comps.items():
            if st in d:
                r[col] = 1
                found.append(f"{col}: {d[st]}".rstrip(": "))
        if found:
            r["coordinated_permitting"] = 1
            r["permit_notes"] = "; ".join(found)
            cei = [f for f in found if not f.startswith("fast41")]
            r["permit_url"] = " ; ".join(([S["CEI25"][1]] if cei else []) + ([S["PC"][1]] if st in MOU else []))
            if cei:
                ev.append((st, "rdy_permitting", "State permitting practice: " + "; ".join(cei), "+", *S["CEI25"]))
            if st in MOU:
                ev.append((st, "rdy_permitting", f"MOU with the federal Permitting Council {MOU[st]}: state opts in to "
                           "FAST-41 coordination, synchronises state and federal permitting, posts state permitting "
                           "actions on the Federal Permitting Dashboard".replace("  ", " "), "+", *S["PC"]))
        if st in OTHER_NOTES:
            r["other_notes"] = OTHER_NOTES[st]
        rows.append(r)
    df = pd.DataFrame(rows)
    cols = ["state", "certified_sites_program", "site_program_type", "program_name", "site_confidence", "site_notes",
            "site_url", "coordinated_permitting", "expedited_permitting", "permit_tracking", "interagency_team",
            "permit_timelines", "fast41_mou", "permit_notes", "permit_url", "other_notes"]
    df = df.reindex(columns=cols)
    for c in ["certified_sites_program", "coordinated_permitting", "expedited_permitting", "permit_tracking",
              "interagency_team", "permit_timelines", "fast41_mou"]:
        df[c] = df[c].astype("Int64")
    df["notes"] = "blank = not verified in sources read (unknown), not absence"
    df.to_csv(INTERIM / f"{SID}__state.csv", index=False)
    print("states with site programme:", int(df.certified_sites_program.sum()),
          "| with coordinated/expedited permitting:", int(df.coordinated_permitting.sum()))

    ev += [
        ("US", "rdy_permitting", "27 states have state-led site readiness programmes in place or under development; "
         "definitions of 'certified' vary by state and many certifications are now third-party vetted", "0", *S["ES24"]),
        ("US", "rdy_permitting", "State permitting reforms cluster into online permit tracking, Lean process "
         "improvement, paid expedited or third-party review, fee refunds/automatic approvals, interagency coordination "
         "teams, standardised timelines, permit inventories and performance reporting (Table 1)", "0", *S["CEI25"]),
        ("US", "sup_policy_finance", "States are scaling site-readiness funding (e.g. OH $750M All Ohio Future Fund, PA "
         "$400M PA SITES, VA ~$282M VBRSP, KY $170M KPDI), so pre-permitted / pre-characterised sites are increasingly a "
         "state-partner lever", "0", *S["ES25"]),
    ]
    write_evidence(SID, pd.DataFrame(ev, columns=["geo_id", "dimension_id", "finding", "direction", "source_name",
                                                  "source_url", "source_date"]))
    print("evidence rows:", len(ev))

    write_source(
        SID, name="Desk research: state site-readiness programmes and coordinated/expedited permitting",
        publisher="Compiled from trade press (Site Selection, Expansion Solutions, Trade & Industry Development), "
                  "WEDC, CEI and the federal Permitting Council",
        url=" ; ".join(v[1] for v in S.values()), license="cited excerpts; see each source", vintage="2017-2026",
        tag="R", geography="state",
        method=("Targeted web search (~15 min); each flag recorded only where a source read in full states it. "
                "Site programmes include certification schemes and state-funded site-development / megasite funds. "
                "Permitting practices taken from CEI (2025) Table 1 and the Permitting Council state-MOU page."),
        limitations=("Not a 50-state census: blank = unknown. Several site-programme facts date from 2017 (counts "
                     "stale; some programmes renamed). Utility- and railroad-run site certifications (e.g. Duke, "
                     "Entergy, CSX) are excluded. CEI is an advocacy think tank and its table lists exemplars rather "
                     "than every state with a practice. No source gives comparable permit durations by state - "
                     "permitting speed and predictability remain a gap needing state agency data or stakeholder "
                     "interviews. Megasite inventories (acreage, power, rail at certified sites) not captured."))


if __name__ == "__main__":
    main()
