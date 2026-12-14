"""Federal place-based designations and awards: EDA Tech Hubs, DOE Regional Clean Hydrogen Hubs,
DOE Industrial Demonstrations Program (IDP) projects, EDA Build Back Better Regional Challenge (BBBRC).

Catalog compiled from the primary pages cached in data/raw/federal_place_programs/ (EDA Tech Hubs
designee page with implementation stars, EDA 20 Jul 2026 press release, EDA BBBRC awardees page,
DOE IDP sector pages, DOE 29 May 2025 cancellation list) plus cited secondary reporting for
statuses (H2Hub terminations, Cleveland-Cliffs rescoping). Anchor points are the lead/anchor city
of each designation (hubs are multi-county regions; a county flag marks the anchor, and candidates
aggregate with max).

Outputs:
  federal_place_programs__points.csv   layer 'federal_place_program'
  federal_place_programs__county_metrics.csv
     cat_federal_hub_present        1 if county anchors a current Tech Hub designation or a non-terminated H2Hub
     cat_tech_hub_impl_award        1 if county anchors a Tech Hub with an implementation award (2024 or 2026)
     cat_bbbrc_award                1 if county anchors a BBBRC (2022) winning coalition
     cat_idp_awards_n               IDP project sites in county (all selections reaching award, any status)
     cat_idp_active_n               IDP project sites not cancelled/withdrawn
     cat_federal_awards_cancelled_n IDP sites cancelled (May 2025) + terminated H2Hub anchors (Oct 2025)
  federal_place_programs__evidence.csv  (geo_id = candidate_id of the anchor county, or state)
Run: python scripts/fetch/federal_place_programs.py
"""
from __future__ import annotations

import sys
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import raw_dir, write_county_metrics, write_evidence, write_points, write_source  # noqa: E402
from _partner_helpers import BROWSER_UA, assign_county, counties, download  # noqa: E402

SID = "federal_place_programs"
U_TH = "https://www.eda.gov/funding/programs/regional-technology-and-innovation-hubs/2023"
U_TH24 = "https://www.eda.gov/news/press-release/2024/07/02/biden-harris-administration-announces-next-funding-round-504-million"
U_TH26 = "https://www.eda.gov/news/press-release/2026/07/20/us-department-commerce-intends-invest-169-million-tech-hubs-funding"
U_BBB = "https://www.eda.gov/funding/programs/american-rescue-plan/build-back-better/finalists"
U_H2 = "https://www.energy.gov/oced/regional-clean-hydrogen-hubs-0"
U_H2X = "https://washingtonstatestandard.com/2025/10/02/trump-administration-yanks-funding-for-northwest-green-hydrogen-project/"
U_H2K = "https://decarbonfuse.com/posts/doe-restores-1-2b-for-dac-hubs-and-5-hydrogen-projects"
U_IDP = "https://www.energy.gov/cmei/oced/industrial-demonstrations-program-selections-award-negotiations-heat"
U_IDPX = "https://carboncapturecoalition.org/wp-content/uploads/2025/09/DOE-Award-Cancelations-5.29.25.pdf"
U_ACEEE = "https://aceee.org/sites/default/files/pdfs/the_industrial_demonstrations_program_is_essential_for_american_competitiveness.pdf"
U_CLF = "https://www.kitco.com/news/off-the-wire/2026-08-21/cleveland-cliffs-match-500-million-doe-grant-ohio-steel-plant-project"
U_FAS = "https://fas.org/publication/doe-awards-cancelled-programs-stalled/"

# ---- EDA Tech Hubs (designated 23 Oct 2023). impl: year of implementation award, musd
# Anchor = lead/anchor city (approx. city-centre coordinates). PRBio (Puerto Rico) is out of scope.
TECH_HUBS = [
    # name, states, focus, anchor city, lat, lon, impl_year, impl_musd
    ("Advanced Pharmaceutical Manufacturing Tech Hub", "VA", "pharmaceutical manufacturing", "Petersburg, VA", 37.2279, -77.4019, 2026, 16),
    ("American Aerospace Materials Manufacturing Tech Hub", "WA;ID", "aerospace composites", "Seattle, WA", 47.6062, -122.3321, None, None),
    ("Baltimore Tech Hub", "MD", "AI / predictive health", "Baltimore, MD", 39.2904, -76.6122, None, None),
    ("Birmingham Biotechnology Hub", "AL", "biotechnology", "Birmingham, AL", 33.5186, -86.8104, None, None),
    ("Corvallis Microfluidics Tech Hub", "OR", "microfluidics / semiconductors", "Corvallis, OR", 44.5646, -123.2620, None, None),
    ("Critical Minerals and Materials for Advanced Energy (CM2AE) Tech Hub", "MO", "critical minerals processing", "Rolla, MO", 37.9514, -91.7713, 2026, 38),
    ("Elevate Quantum Tech Hub", "CO;NM", "quantum", "Denver, CO", 39.7392, -104.9903, 2024, 41),
    ("Elevate Quantum Tech Hub (NM node)", "CO;NM", "quantum", "Albuquerque, NM", 35.0844, -106.6504, 2024, None),
    ("Forest Bioproducts Advanced Manufacturing Tech Hub", "ME", "forest bioproducts", "Orono, ME", 44.8831, -68.6719, 2026, 20),
    ("Gulf Louisiana Offshore Energy (GLOE) Tech Hub", "LA", "offshore energy / hydrogen / CCS", "Lafayette, LA", 30.2241, -92.0198, None, None),
    ("Headwaters Hub", "MT", "smart photonics / sensors", "Missoula, MT", 46.8721, -113.9940, 2024, 41),
    ("Heartland BioWorks", "IN", "biomanufacturing", "Indianapolis, IN", 39.7684, -86.1581, 2024, 51),
    ("iFAB Tech Hub", "IL", "precision fermentation / biomanufacturing", "Champaign, IL", 40.1164, -88.2434, 2024, 51),
    ("Intermountain-West Nuclear Energy Corridor", "ID;WY", "nuclear energy", "Idaho Falls, ID", 43.4917, -112.0339, 2026, 31),
    ("Kansas City BioSecure Manufacturing Tech Hub", "MO;KS", "biologics manufacturing", "Kansas City, MO", 39.0997, -94.5786, 2026, 34),
    ("Minnesota MedTech Hub 3.0", "MN", "medical technology", "Minneapolis, MN", 44.9778, -93.2650, None, None),
    ("Nevada Tech Hub", "NV", "lithium batteries / EV", "Reno, NV", 39.5296, -119.8138, 2024, 21),
    ("New Energy New York (NENY) Battery Tech Hub", "NY", "batteries / energy storage", "Binghamton, NY", 42.0987, -75.9180, None, None),
    ("NY SMART I-Corridor Tech Hub", "NY", "semiconductors", "Syracuse, NY", 43.0481, -76.1474, 2024, 40),
    ("Ocean Tech Hub", "MA;RI", "undersea technology", "Providence, RI", 41.8240, -71.4128, None, None),
    ("Pacific Northwest Mass Timber Tech Hub", "OR;WA;ID;MT", "mass timber", "Tacoma, WA", 47.2529, -122.4443, None, None),
    ("PROPEL Tech Hub", "PA;NJ;NY", "precision medicine", "Philadelphia, PA", 39.9526, -75.1652, None, None),
    ("ReGen Valley Tech Hub", "NH", "regenerative medicine biofabrication", "Manchester, NH", 42.9956, -71.4548, 2024, 44),
    ("SC Nexus for Advanced Resilient Energy", "SC;GA", "grid / clean energy systems", "Aiken, SC", 33.5604, -81.7196, 2024, 45),
    ("Risk and Resilience Tech Hub (South Florida ClimateReady)", "FL", "climate resilience technology", "Miami, FL", 25.7617, -80.1918, 2024, 19.5),
    ("Sustainable Polymers Tech Hub", "OH", "sustainable polymers", "Akron, OH", 41.0814, -81.5190, 2024, 51),
    ("Texoma Semiconductor Tech Hub", "OK;TX", "semiconductors", "Dallas, TX", 32.7767, -96.7970, None, None),
    ("Texoma Semiconductor Tech Hub (Sherman node)", "OK;TX", "semiconductors", "Sherman, TX", 33.6357, -96.6089, None, None),
    ("The Bloch Quantum Tech Hub", "IL;IN;WI", "quantum", "Chicago, IL", 41.8781, -87.6298, 2026, 30),
    ("Tulsa Tech Hub (Tulsa Hub for Equitable & Trustworthy Autonomy)", "OK", "autonomous systems", "Tulsa, OK", 36.1540, -95.9928, 2024, 51),
    ("Vermont Gallium Nitride Tech Hub", "VT", "GaN semiconductors", "Essex Junction, VT", 44.4906, -73.1112, None, None),
    ("Wisconsin Biohealth Tech Hub", "WI", "personalized medicine", "Madison, WI", 43.0731, -89.4012, 2024, 49),
]

# ---- DOE Regional Clean Hydrogen Hubs (selected 13 Oct 2023). Anchor = lead organisation / main cluster.
H2_HUBS = [
    ("ARCH2 - Appalachian Regional Clean Hydrogen Hub", "WV;OH;PA", "Charleston, WV", 38.3498, -81.6326, 925, "retained (DOE preserved list, Apr 2026)", U_H2K),
    ("ARCHES - California Hydrogen Hub", "CA", "Sacramento, CA", 38.5816, -121.4944, 1200, "terminated (Oct 2025)", U_H2X),
    ("HyVelocity - Gulf Coast Hydrogen Hub", "TX", "Houston, TX", 29.7604, -95.3698, 1200, "retained (DOE preserved list, Apr 2026)", U_H2K),
    ("Heartland Hydrogen Hub", "MN;ND;SD", "Grand Forks, ND", 47.9253, -97.0329, 925, "retained (DOE preserved list, Apr 2026)", U_H2K),
    ("MachH2 - Midwest Alliance for Clean Hydrogen", "IL;IN;MI", "Chicago, IL", 41.8781, -87.6298, 1000, "retained (DOE preserved list, Apr 2026)", U_H2K),
    ("MACH2 - Mid-Atlantic Clean Hydrogen Hub", "PA;DE;NJ", "Philadelphia, PA", 39.9526, -75.1652, 750, "retained (DOE preserved list, Apr 2026)", U_H2K),
    ("PNWH2 - Pacific Northwest Hydrogen Hub", "WA;OR;MT", "Seattle, WA", 47.6062, -122.3321, 1000, "terminated (Oct 2025)", U_H2X),
]

# ---- DOE Industrial Demonstrations Program (33 selected Mar 2024; awards executed Aug 2024 - Jan 2025).
# status: cancelled = on DOE 29 May 2025 termination list; withdrawn = left negotiations (ACEEE).
IDP = [
    # awardee, project, sector, city/site, lat, lon, federal $M, status
    ("ExxonMobil", "Baytown Olefins Plant Carbon Reduction", "chemicals", "Baytown, TX", 29.7355, -94.9774, 331.9, "cancelled"),
    ("Eastman Chemical", "PET Recycling Decarbonization", "chemicals", "Longview, TX", 32.5007, -94.7405, 375, "cancelled"),
    ("Orsted Star P2X", "Star e-Methanol", "chemicals", "Chambers County, TX", 29.7300, -94.6800, 99, "cancelled"),
    ("Technip Energies USA", "Sustainable Ethylene from CO2 Utilization (SECURE)", "chemicals", "Gulf Coast (TBD)", None, None, 200, "cancelled"),
    ("Dow", "Novel CO2 Utilization for EV Battery Chemicals", "chemicals", "Gulf Coast (TBD)", None, None, 95, "active/unverified"),
    ("BASF", "Syngas from Recycled Chemical Byproduct Streams", "chemicals", "Freeport, TX", 28.9541, -95.3597, 75, "active/unverified"),
    ("Nippon Dynawave Packaging", "Black Liquor Membrane Concentration", "pulp & paper", "Longview, WA", 46.1382, -122.9382, 46.6, "cancelled"),
    ("Heidelberg Materials US", "Mitchell Cement Plant Decarbonization (CCS)", "cement", "Mitchell, IN", 38.7328, -86.4736, 500, "cancelled"),
    ("National Cement Co. of California", "Lebec Net Zero", "cement", "Lebec, CA", 34.8419, -118.8648, 500, "cancelled"),
    ("Sublime Systems", "First Commercial Electrochemical Cement", "cement", "Holyoke, MA", 42.2043, -72.6162, 86.9, "cancelled"),
    ("Brimstone", "Deeply Decarbonized Cement", "cement", "TBD", None, None, 189, "cancelled"),
    ("Roanoke Cement", "Calcined Clay for LC3 Cement", "cement", "Troutville, VA", 37.4182, -79.8781, 61.7, "active/unverified"),
    ("Summit Materials", "Low-carbon cement (4 sites)", "cement", "Port Deposit, MD", 39.6048, -76.1150, 215.6, "active/unverified"),
    ("Summit Materials", "Low-carbon cement (4 sites)", "cement", "McIntyre, GA", 32.8471, -83.1938, 0, "active/unverified"),
    ("Summit Materials", "Low-carbon cement (4 sites)", "cement", "Elmendorf, TX", 29.2563, -98.3323, 0, "active/unverified"),
    ("Summit Materials", "Low-carbon cement (4 sites)", "cement", "Sulphur Springs, TX", 33.1385, -95.6011, 0, "active/unverified"),
    ("Cleveland-Cliffs", "Hydrogen-ready DRI + electric melting (rescoped 2026 to blast furnace/cogeneration)", "iron & steel", "Middletown, OH", 39.5151, -84.3983, 500, "rescoped"),
    ("Cleveland-Cliffs", "Electrified induction reheat furnace", "iron & steel", "Butler, PA", 40.8612, -79.8953, 75, "active/unverified"),
    ("American Cast Iron Pipe Co.", "Induction Melting Upgrade", "iron & steel", "Birmingham, AL", 33.5480, -86.8300, 75, "cancelled"),
    ("United States Pipe and Foundry", "Iron Electric Induction Conversion", "iron & steel", "Bessemer, AL", 33.4018, -86.9544, 75.5, "cancelled"),
    ("Vale USA", "Cold-agglomerated iron ore briquettes", "iron & steel", "Gulf Coast (TBD)", None, None, 282.9, "active/unverified"),
    ("Century Aluminum", "Green aluminum smelter", "aluminum", "TBD", None, None, 500, "active/unverified"),
    ("Constellium", "Low-carbon aluminum casthouse", "aluminum", "Ravenswood, WV", 38.9487, -81.7609, 75, "active/unverified"),
    ("Golden Aluminum", "Nexcast mini-mill", "aluminum", "Fort Lupton, CO", 40.0847, -104.8130, 22.3, "active/unverified"),
    ("Real Alloy Recycling", "Zero-waste aluminum salt slag recycling", "aluminum", "Indiana (site TBD)", None, None, 67.3, "active/unverified"),
    ("Wieland North America Recycling", "Advanced copper recycling", "metals", "Shelbyville, KY", 38.2120, -85.2236, 270, "active/unverified"),
    ("Gallo Glass", "Hybrid Electric Glass Furnace", "glass", "Modesto, CA", 37.6391, -120.9969, 75, "cancelled"),
    ("Owens-Brockway (O-I)", "Glass Furnace Decarbonization Technology Stack", "glass", "Zanesville, OH", 39.9403, -82.0132, 56.6, "cancelled"),
    ("Libbey Glass", "Flexible Fuel Electric Hybrid Furnace", "glass", "Toledo, OH", 41.6528, -83.5379, 45.1, "cancelled"),
    ("Diageo Americas Supply", "Heat batteries for beverage industry", "food & beverage", "Shelbyville, KY", 38.2120, -85.2236, 75, "cancelled"),
    ("Diageo Americas Supply", "Heat batteries for beverage industry", "food & beverage", "Plainfield, IL", 41.6270, -88.2037, 0, "cancelled"),
    ("Skyven Technologies", "Steam-generating heat pumps", "process heat", "Medina, NY", 43.2200, -78.3870, 145, "cancelled"),
    ("Kohler Co.", "Vikrell electric boiler & microgrid", "process heat", "Casa Grande, AZ", 32.8795, -111.7574, 51.2, "cancelled"),
] + [("Kraft Heinz", "Delicious Decarbonization (electrification at 10 plants)", "food & beverage", c, la, lo,
      170.9 if i == 0 else 0, "cancelled") for i, (c, la, lo) in enumerate([
          ("Champaign, IL", 40.1164, -88.2434), ("Granite City, IL", 38.7014, -90.1487), ("Kendallville, IN", 41.4414, -85.2650),
          ("Mason City, IA", 43.1536, -93.2010), ("New Ulm, MN", 44.3125, -94.4605), ("Columbia, MO", 38.9517, -92.3341),
          ("Lowville, NY", 43.7867, -75.4919), ("Fremont, OH", 41.3503, -83.1219), ("Mason, OH", 39.3601, -84.3099),
          ("Garland, TX", 32.9126, -96.6389), ("Winchester, VA", 39.1857, -78.1633)])]

# ---- EDA Build Back Better Regional Challenge winners (Sept 2022), anchor = lead organisation city.
BBBRC = [
    ("Accelerate NC - Life Sciences Manufacturing", "NC", "Research Triangle Park, NC", 35.8992, -78.8636, 25),
    ("Alaska Mariculture Cluster", "AK", "Juneau, AK", 58.3019, -134.4197, 49),
    ("Alliance for Building Better Medicine", "VA", "Richmond, VA", 37.5407, -77.4360, 52.9),
    ("Appalachian Climate Technologies Coalition (ACT Now)", "WV", "Huntington, WV", 38.4192, -82.4452, 62.8),
    ("BioFabrication Cluster", "NH", "Manchester, NH", 42.9956, -71.4548, 44),
    ("Central Florida Semiconductor Cluster (NeoCITY)", "FL", "Kissimmee, FL", 28.2920, -81.4076, 50.8),
    ("Farms Food Future (F3)", "CA", "Fresno, CA", 36.7378, -119.7871, 65.1),
    ("Georgia AI Manufacturing (GA-AIM)", "GA", "Atlanta, GA", 33.7490, -84.3880, 65),
    ("Global Epicenter of Mobility (GEM)", "MI", "Detroit, MI", 42.3314, -83.0458, 52.2),
    ("H2theFuture", "LA", "New Orleans, LA", 29.9511, -90.0715, 50),
    ("Heartland Robotics Cluster", "NE", "Omaha, NE", 41.2565, -95.9345, 25),
    ("Mountain | Plains Regional Native CDFI Coalition", "SD", "Eagle Butte, SD", 45.0025, -101.2335, 45),
    ("New Energy New York", "NY", "Binghamton, NY", 42.0987, -75.9180, 63.7),
    ("Oklahoma Biotech Innovation Cluster", "OK", "Oklahoma City, OK", 35.4676, -97.5164, 35),
    ("Oregon Mass Timber Coalition", "OR", "Portland, OR", 45.5152, -122.6784, 41.4),
    ("South Kansas Coalition (aerospace)", "KS", "Wichita, KS", 37.6872, -97.3301, 51.4),
    ("Southwestern Pennsylvania New Economy Collaborative", "PA", "Pittsburgh, PA", 40.4406, -79.9959, 62.7),
    ("St. Louis Tech Triangle", "MO", "St. Louis, MO", 38.6270, -90.1994, 25),
    ("Tulsa Regional Advanced Mobility Cluster", "OK", "Tulsa, OK", 36.1540, -95.9928, 39),
    ("Western New York's Advanced Manufacturing Cluster", "NY", "Buffalo, NY", 42.8864, -78.8784, 25),
    ("West Texas Aerospace & Defense Manufacturing Coalition", "TX", "El Paso, TX", 31.7619, -106.4850, 40),
]


def cache_sources() -> None:
    """Keep copies of the primary pages used to build the catalog (best effort)."""
    d = raw_dir(SID)
    for name, url in [("techhubs_2023.html", U_TH), ("techhubs_2026.html", U_TH26), ("bbbrc_awardees.html", U_BBB),
                      ("idp_heat.html", U_IDP), ("doe_cancellations_2025-05-29.pdf", U_IDPX), ("aceee_idp.pdf", U_ACEEE)]:
        try:
            download(url, d / name, browser=True, timeout=60, tries=1)
        except Exception as e:  # noqa: BLE001
            print("note: could not cache", url, e)


def main() -> None:
    cache_sources()
    frame = counties()
    cand = frame.set_index("county_fips").candidate_id
    pts = []
    for n, st, focus, city, la, lo, iy, im in TECH_HUBS:
        status = (f"designated 2023; implementation award {iy} (${im}M)" if im else f"designated 2023; implementation award {iy} (amount on lead node)") if iy else "designated 2023; no implementation award (consortium accelerator $0.5M)"
        pts.append(dict(program="EDA Tech Hub", name=n, states=st, focus=focus, site=city, lat=la, lon=lo,
                        status=status, active=1, impl=int(bool(iy)), cancelled=0, award_musd=im,
                        source_url=U_TH26 if iy == 2026 else U_TH))
    for n, st, city, la, lo, amt, status, url in H2_HUBS:
        term = status.startswith("terminated")
        pts.append(dict(program="DOE Regional Clean Hydrogen Hub", name=n, states=st, focus="clean hydrogen", site=city,
                        lat=la, lon=lo, status=status, active=int(not term), impl=0, cancelled=int(term),
                        award_musd=amt, source_url=url))
    for aw, proj, sec, city, la, lo, amt, status in IDP:
        pts.append(dict(program="DOE Industrial Demonstrations Program", name=f"{aw} - {proj}", states=city[-2:] if la else "",
                        focus=sec, site=city, lat=la, lon=lo, status=status, active=int(status != "cancelled"), impl=0,
                        cancelled=int(status == "cancelled"), award_musd=amt,
                        source_url=U_IDPX if status == "cancelled" else (U_CLF if status == "rescoped" else U_ACEEE)))
    for n, st, city, la, lo, amt in BBBRC:
        pts.append(dict(program="EDA Build Back Better Regional Challenge", name=n, states=st, focus="", site=city,
                        lat=la, lon=lo, status="awarded 2022 (ARPA; implementation through ~2027)", active=1, impl=0,
                        cancelled=0, award_musd=amt, source_url=U_BBB))
    p = pd.DataFrame(pts)
    p["county_fips"] = [assign_county(la, lo) for la, lo in zip(p.lat, p.lon)]
    p["candidate_id"] = p.county_fips.map(cand)
    p["layer"] = "federal_place_program"
    p["point_id"] = [f"fpp_{i:03d}" for i in range(len(p))]
    out = p[["point_id", "layer", "name", "lat", "lon", "county_fips", "program", "status", "states", "site", "focus",
             "award_musd", "candidate_id", "source_url"]]
    write_points(SID, out)
    print("points", len(p), p.groupby("program").size().to_dict(), "unlocated:", int(p.county_fips.isna().sum()))

    loc = p[p.county_fips.notna()]
    hub = loc[(loc.program.isin(["EDA Tech Hub", "DOE Regional Clean Hydrogen Hub"])) & (loc.active == 1)]
    idp = loc[loc.program == "DOE Industrial Demonstrations Program"]
    canc = loc[loc.cancelled == 1]
    df = frame[["county_fips"]].copy()
    df["hub"] = df.county_fips.isin(hub.county_fips).astype(int)
    df["impl"] = df.county_fips.isin(loc[(loc.program == "EDA Tech Hub") & (loc.impl == 1)].county_fips).astype(int)
    df["bbb"] = df.county_fips.isin(loc[loc.program.str.contains("Build Back")].county_fips).astype(int)
    df["idp"] = df.county_fips.map(idp.groupby("county_fips").size()).fillna(0).astype(int)
    df["idp_act"] = df.county_fips.map(idp[idp.active == 1].groupby("county_fips").size()).fillna(0).astype(int)
    df["canc"] = df.county_fips.map(canc.groupby("county_fips").size()).fillna(0).astype(int)
    vint = "as of Nov 2026 (Tech Hubs 2023/2024/2026; H2Hubs 2023 + Oct 2025/Apr 2026 status; IDP 2024 + May 2025 cancellations; BBBRC 2022)"
    specs = [("hub", "cat_federal_hub_present", "0/1", "county anchors a designated EDA Tech Hub (2023) or a non-terminated DOE H2Hub; anchors are lead cities of multi-county regions"),
             ("impl", "cat_tech_hub_impl_award", "0/1", "anchor of a Tech Hub with an implementation award (2024 round or 2026 intended awards)"),
             ("bbb", "cat_bbbrc_award", "0/1", "anchor (lead organisation city) of a 2022 BBBRC winning coalition"),
             ("idp", "cat_idp_awards_n", "project sites", "IDP project sites with a known location (multi-site awards count each site); excludes TBD sites"),
             ("idp_act", "cat_idp_active_n", "project sites", "IDP sites not on the May 2025 cancellation list"),
             ("canc", "cat_federal_awards_cancelled_n", "awards/sites", "IDP sites cancelled 29 May 2025 + H2Hub anchors terminated Oct 2025")]
    m = pd.concat([pd.DataFrame({"county_fips": df.county_fips, "metric_id": mid, "value": df[c], "unit": u,
                                 "vintage": vint, "tag": "P", "notes": nt}) for c, mid, u, nt in specs], ignore_index=True)
    write_county_metrics(SID, m)
    print({mid: int(df[c].astype(bool).sum()) for c, mid, _, _ in specs})

    ev = []
    for _, r in p.iterrows():
        dim = {"EDA Tech Hub": "fit_catalytic", "DOE Regional Clean Hydrogen Hub": "fit_decarbonization",
               "DOE Industrial Demonstrations Program": "fit_demonstration",
               "EDA Build Back Better Regional Challenge": "fit_catalytic"}[r.program]
        geo = r.candidate_id if isinstance(r.candidate_id, str) else (r.states.split(";")[0] if r.states else "US")
        if pd.isna(r.award_musd):  # NaN is truthy: without this check the finding read "$nanM"
            amt = "not recorded"
        else:
            amt = f"${r.award_musd:,.1f}M" if r.award_musd else "multi-site award (amount recorded on first site)"
        ev.append({"geo_id": geo, "dimension_id": dim,
                   "finding": f"{r.program}: {r['name']} ({r.site}; {r.states}). Status: {r.status}. Federal amount {amt}.",
                   "direction": "-" if r.cancelled else "+", "source_name": r.program, "source_url": r.source_url,
                   "source_date": "2026-07-20" if "2026" in str(r.status) else ""})
    ev.append({"geo_id": "US", "dimension_id": "fit_catalytic",
               "finding": ("DOE cancelled 24 OCED awards ($3.7B) on 29 May 2025, 18 of them IDP; Oct 2025 terminations "
                           "(321 awards) included the ARCHES and PNWH2 hydrogen hubs and repeated 5 IDP awards."),
               "direction": "-", "source_name": "Federation of American Scientists summary of DOE cancellations",
               "source_url": U_FAS, "source_date": "2026"})
    write_evidence(SID, pd.DataFrame(ev))
    write_source(
        SID, name="Federal place-based designations and awards (Tech Hubs, H2Hubs, IDP, BBBRC)",
        publisher="US EDA; US DOE (OCED); compiled with secondary reporting for post-2025 status",
        url=" ; ".join([U_TH, U_TH26, U_BBB, U_IDP, U_IDPX, U_ACEEE, U_H2X, U_H2K, U_CLF]),
        license="US federal government works (public domain); news sources cited for status only",
        vintage=vint, tag="P",
        geography="point (anchor city or project site) -> county",
        method=("Hand-compiled catalog from EDA/DOE pages (cached in data/raw/federal_place_programs). Tech Hub "
                "implementation flags from EDA's archived designee page stars + 2024/2026 releases. IDP list = ACEEE "
                "'awarded IDP project list' + DOE sector pages; statuses from DOE's 29 May 2025 cancellation list. "
                "Anchor cities geocoded at approximate city centres and assigned with common.county_of."),
        limitations=("Hubs are multi-county/multi-state regions; only the anchor (lead) city county is flagged, so "
                     "cat_federal_hub_present understates hub footprints - candidates should use max. Anchor choices for "
                     "GLOE (Lafayette), ARCHES (Sacramento), PNWH2 (Seattle), American Aerospace (Seattle) are approximate. "
                     "H2Hub 'retained' status rests on an Apr 2026 report of DOE's preserved list sent to House "
                     "Appropriations; DOE said some retained projects were modified. 'active/unverified' IDP projects "
                     "have no confirmed post-2025 status; Skyven's cancellation was partial ($15.3M executed award). "
                     "Heidelberg is listed in Mitchell, IN per DOE's IDP page though the cancellation list says 'Louisiana'. "
                     "Five IDP sites have TBD locations (Technip, Dow, Vale, Brimstone, Century Aluminum) and Real Alloy's "
                     "Indiana site is unknown: in points without coordinates. Kraft Heinz's 11 candidate sites are "
                     "'currently considering' in DOE's page. Selectees that never reached award (e.g. Unilever, ISP "
                     "Chemicals) are excluded. 48C qualifying advanced energy project allocations: DOE did not publish a "
                     "complete located list - not included (gap). PRBio (Puerto Rico) out of scope."),
    )


if __name__ == "__main__":
    main()
