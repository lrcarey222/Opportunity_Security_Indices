"""Desk research (tag R): national picture of large-load interconnection constraints, 2025-26.

Evidence rows were compiled by reading the cited pages (Nov 2026). Only facts stated in those pages are
recorded. geo_id is a two-letter state code or 'US'; dimension rdy_power. direction: '-' = constraint
or added cost/uncertainty for a new large industrial load, '+' = process clarity / capacity being freed,
'0' = context.

Outputs: power_research__evidence.csv, power_research__source.json
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import write_evidence, write_source  # noqa: E402

SOURCE_ID = "power_research"

BRATTLE = ("LBNL / Brattle, 'Large Loads: Interconnection, Tariff Designs and State Actions' (APPA conference)",
           "https://www.brattle.com/wp-content/uploads/2025/09/Large-Loads-Interconnection-Tariff-Designs-and-State-Actions.pdf",
           "2025-09-08")
UD_SPEC = ("Utility Dive, 'Efforts to curb data center speculation gain ground across the US'",
           "https://www.utilitydive.com/news/efforts-to-curb-data-center-speculation-gain-ground-across-the-us/830495/",
           "2026-09-23")
UD_TARIFFS = ("Utility Dive, 'Large load tariffs proliferate as states take more active role'",
              "https://www.utilitydive.com/news/large-load-tariffs-proliferate-as-states-take-more-active-role-in-data-cent/816184/",
              "2026-03-31")

ROWS = [
    # --- national ---
    ("US", "0", "DOE (Sec. 403 letter, 23 Oct 2025) directed FERC to consider rules to 'rapidly accelerate' interconnection of large loads above 20 MW directly connected to transmission: standardised procedures, joint load+generation (hybrid) requests, study deposits/withdrawal penalties, expedited studies for curtailable loads; FERC docket RM26-4.",
     "Power Engineering, 'DOE directs FERC to rapidly accelerate large load, data center interconnection'",
     "https://www.power-eng.com/business/policy-and-regulation/doe-directs-ferc-to-rapidly-accelerate-large-load-data-center-interconnection/", "2025-10-24"),
    ("US", "0", "FERC (18 Jun 2026, RM26-4) issued show-cause orders to PJM, MISO, SPP, CAISO, ISO-NE and NYISO: within 60 days defend or revise tariffs on large-load transmission service and study processes, cost-shift protection, co-location/behind-the-meter generation and new services for flexible large loads; 30-day reports on ensuring adequate generation for large loads. Load-interconnection rules in RTO regions are therefore in flux through 2026-27.",
     "Renewable Energy World, 'FERC takes historic action, orders US grid operators to defend or revise large load interconnection tariffs'",
     "https://www.renewableenergyworld.com/energy-business/policy-and-regulation/ferc-takes-historic-action-orders-us-grid-operators-to-defend-or-revise-large-load-interconnection-tariffs/", "2026-06-18"),
    ("US", "-", "SEPA/NCCETC large-load tariff database: 77 large-load tariffs pending or in place across 36 states; regulators approved 29 in 2025 vs 14 in 2018-2024. Thresholds that were 5-25 MW now commonly 50 MW+; terms include upfront study/infrastructure payments, minimum contract terms, minimum load guarantees, ramp schedules, exit fees and collateral; bring-your-own-capacity or flexibility can earn faster interconnection.",
     *UD_TARIFFS),
    ("US", "-", "Utilities are tightening large-load intake to screen speculative requests (higher study fees, upfront substation payments, collateral, exit fees). Grid Strategies found utility data-centre forecasts filed at FERC ~40% above credible projections through 2030; Goldman Sachs expects only about half of data-centre capacity scheduled for the next 1-2 years to come online on time. Industrial loads compete for the same substation/transmission headroom.",
     *UD_SPEC),
    ("US", "0", "Speculative load interconnection requests have made load forecasting difficult; short-term utility tactics to serve large loads include special contracts, on-site/microgrid generation and creating transmission headroom (e.g., PG&E transmission taps and remedial action schemes). A new large-load tariff was proposed or approved in every month of 2025.",
     *BRATTLE),
    # --- states ---
    ("TX", "-", "Governor's 4 Aug 2026 letter paused ERCOT grid-connection approvals for data centers pending a PUC/ERCOT verification audit of every data centre in the interconnection process; ERCOT cited ~474 GW of large-load requests (~90% data centres, >5x record peak). ERCOT's 'Batch Zero' notifications were put on hold. Applies to data centres, not explicitly to other large loads.",
     "K&L Gates, 'Texas Halts Data Center Grid Connections Pending a Statewide Audit'",
     "https://www.klgates.com/thought-leadership/Texas-Halts-Data-Center-Grid-Connections-Pending-a-Statewide-Audit-8-4-2026", "2026-08-04"),
    ("TX", "0", "SB 6 (2025): ERCOT large loads must show site control, substantially cover grid upgrades, disclose duplicate requests elsewhere in Texas and accept curtailment in firm load shed; PUCT adopted a cluster-study framework for prospective loads above 75 MW (18 Jun 2026); the data-centre audit is targeted for completion by December 2026.",
     *UD_SPEC),
    ("PA", "+", "PUC final order (May 2026) adopts a non-binding model large-load tariff for EDCs (>50 MW individual or 100 MW aggregate): customers pay for upgrades needed only for their interconnection, may self-build certain upgrades, post financial security (possibly upfront contributions in aid of construction), and utilities are to complete interconnection studies within six months.",
     "Utility Dive, 'Pennsylvania releases first-of-its-kind large load model tariff'",
     "https://www.utilitydive.com/news/pennsylvania-releases-first-of-its-kind-large-load-model-tariff/820456/", "2026-05-18"),
    ("OR", "-", "PUC approved (7 May 2026) PGE's large-load framework under the 2025 POWER Act for loads above 20 MW: separate rate class, 100% of distribution upgrades paid by the customer, 90% minimum generation/transmission demand charges, 10-30-year contracts, 1 c/kWh surcharge above 100 MW; large-load interconnection approvals are tied to clean-energy availability and state emissions targets.",
     "Utility Dive, 'Oregon PUC approves PGE's large load tariff framework for data centers'",
     "https://www.utilitydive.com/news/oregon-puc-approves-pges-large-load-tariff-framework-for-data-centers/821361/", "2026-05-28"),
    ("VA", "0", "SCC (Nov 2025, Dominion biennial review) created rate class GS-5 for customers with >=25 MW demand and 75% load factor, effective 1 Jan 2027: minimum charges of 85% of T&D and 60% of generation costs, 14-year contracts. Targets data-centre-type high-load-factor loads; many manufacturing loads would fall outside it.",
     "Inside Climate News, 'Virginia regulators approve new Dominion rates, assign more costs to data centers'",
     "https://insideclimatenews.org/news/07012026/virginia-regulators-approve-new-dominion-rates/", "2026-01-07"),
    ("FL", "0", "State law signed May 2026: data centres over 50 MW must cover the full cost of connecting to the grid, aligned with Florida Power & Light's large-load tariffs.",
     *UD_SPEC),
    ("MT", "0", "NorthWestern Energy filed a large-load tariff (late Mar 2026) that would exempt loads under 50 MW from direct regulatory oversight; critics note it could allow multiple 49-MW facilities without ratepayer protections.",
     *UD_SPEC),
    ("OH", "+", "AEP Ohio cut its large-load forecast by more than half (30 GW to 13 GW) after regulators approved a new large-load tariff, illustrating how tariffs flush speculative requests; Ohio manufacturers say data-centre demand is still inflated.",
     *UD_TARIFFS),
    ("NM", "+", "NM PRC inquiry docket 24-00257-UT evaluates grid readiness for economic development; utilities answered RFIs on their ability to serve new loads larger than 500 kW, alongside a new state economic-development law. A rare state process explicitly linking grid readiness to industrial recruitment.",
     *BRATTLE),
    ("NC", "0", "NCUC opened Docket E-100 Sub 208 to develop recommendations on integrating large load additions, and requires Duke Energy semiannual reports on advanced-stage large loads (E-100 Sub 207).",
     *BRATTLE),
    ("GA", "0", "Georgia PSC requires Georgia Power to continue quarterly large-load economic development reports with additional information (e.g., whether customers are considering sites outside Georgia).",
     *BRATTLE),
    ("AZ", "0", "Arizona Corporation Commission opened a 2025 docket to review rate classifications and explore more transparent rates for data-centre customers.",
     *BRATTLE),
    ("AR", "-", "Entergy Arkansas' Large Power High Load Density service requires an interruptible-service agreement (10-20 interruption events per year depending on notice) and annual reporting to regulators.",
     *BRATTLE),
    ("ND", "0", "2025 law requires a legislative study of large energy consumers (incl. data centres) and their grid reliability, infrastructure and cost impacts.",
     *BRATTLE),
    ("MO", "0", "Evergy Missouri proposed a Large Load Power Service rate plan with a defined interconnection timeline; Ameren Missouri is embedding new requirements for loads >=100 MW in its Large Primary Service rate.",
     *BRATTLE),
    ("ID", "-", "Idaho Power's Schedule 20 (speculative high-density load) requires the customer to fund the actual cost of interconnection studies, with work suspended if the deposit lapses; interruptible up to 225 summer hours.",
     *BRATTLE),
    ("WA", "0", "Grant PUD proposed large-load application changes: load-ramping plans, pre-application meetings, revised application fees and true-ups (signal of high large-load demand on low-cost hydro PUD systems).",
     *BRATTLE),
    ("CA", "+", "CPUC energization decision adopted timelines and a transparent process for connecting new loads; PG&E uses transmission taps and remedial action schemes to create short-term headroom.",
     *BRATTLE),
    ("IN", "0", "Indiana Michigan Power and Google filed a special contract (Jul 2025) combining a clean capacity arrangement and interruptible demand response - a template for loads that bring capacity/flexibility.",
     *BRATTLE),
]
PJM_STATES = ["DC", "DE", "MD", "NJ", "OH", "PA", "VA", "WV"]
PJM = ("PJM Board (16 Jan 2026) plan for large loads: loads that do not bring their own generation may enter a "
       "'connect and manage' framework with earlier curtailment in times of system need; accelerated interconnection "
       "track for state-sponsored generation; immediate backstop generation procurement; measures are interim until "
       "supply/demand balance and reserve margins are restored (state is wholly/mostly in PJM; IL, IN, KY, MI, NC, TN partly).")


def main() -> None:
    rows = [dict(geo_id=g, dimension_id="rdy_power", finding=f, direction=d, source_name=n, source_url=u, source_date=dt)
            for g, d, f, n, u, dt in ROWS]
    rows += [dict(geo_id=s, dimension_id="rdy_power", finding=PJM, direction="-",
                  source_name="PJM Inside Lines, 'PJM Board outlines plans to integrate large loads reliably'",
                  source_url="https://insidelines.pjm.com/pjm-board-outlines-plans-to-integrate-large-loads-reliably/",
                  source_date="2026-01-16") for s in PJM_STATES]
    df = pd.DataFrame(rows)
    write_evidence(SOURCE_ID, df)
    print(len(df), "evidence rows;", df.geo_id.nunique(), "geographies;", df.direction.value_counts().to_dict())
    write_source(
        SOURCE_ID,
        name="Desk research: large-load interconnection constraints and tariffs (2025-26)",
        publisher="Various (FERC/DOE coverage, Utility Dive, LBNL/Brattle, PJM, law-firm alerts)",
        url="see source_url per evidence row",
        license="Facts summarised from public web pages",
        vintage="Sources dated 2025-09 to 2026-09; compiled 2026-11",
        tag="R",
        geography="US and selected states (two-letter codes)",
        method=("~10 minutes of web search; each row summarises only facts stated in a page that was read "
                "(primary FERC/MPSC pages were blocked, so trade-press and law-firm summaries are cited)."),
        limitations=("Not a census of states: absence of a row does not mean absence of large-load rules or "
                     "constraints. Most actions target data centres; how they apply to manufacturing loads (usually "
                     "lower load factor and smaller) varies by tariff threshold. Status of FERC RM26-4 compliance "
                     "filings, the Texas data-centre audit and PJM's FERC filings after Sept 2026 not verified. "
                     "No public, comparable data exist on substation headroom, load-interconnection queue positions, "
                     "study timelines or costs by utility."),
    )


if __name__ == "__main__":
    main()
