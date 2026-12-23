# Recommended corrections to the IPS Australia records (not applied)
Generated 2026-12-21 from `outputs/institutional_atlas/aus/tables/v02_ips_comparison.csv` and the research notes. The Industrial Policy Strength (IPS) scoring method and `data/reference/industrial_policy/aus/records.yml` are unchanged; these are leads for the IPS maintainers. Verdicts: unsupported = no independent evidence found for the mapped cell; reclassified = supported only as indirect or potential support.
## Record-level status corrections
- **AUS-GAS-RESERVATION**: IPS status `proposed`. The Domestic Gas Reservation Act 2026 (No. 119, 2026), Levy Act (No. 120) and Consequential Amendments Act (No. 121) received assent on 2026-12-02; ss 3-110 commence 2027-01-01 and the licence requirement and levy apply from 2028-01-01; the ADGSM is repealed on 2028-01-01. Recommend status enacted (not yet operative).
- **AUS-CRITICAL-MINERALS-FINANCE**: IPS text says AUD 4bn. The Critical Minerals Facility grew from AUD 2bn (2021) to AUD 4bn (2023) and AUD 5bn (MYEFO 2025-26, per the research batch); check and update.
- **AUS-ALUMINIUM-SUPPORT**: the Green Aluminium Production Credit was not found in legislation as at 2026-12-20, and the DISR 2026-27 PBS lists a renamed measure (International Engagement for Green Metals Standards); check whether the IPS record describes an enacted instrument.

## Cell-level verdicts needing review

| IPS record | Tech | Stage | Verdict | Atlas basis | Review note |
|---|---|---|---|---|---|
| AUS-ADCVD-CABLES | Electric Grid | Assembly | unsupported |  | No evidence that the measure covers grid assembly; cables are a component input. |
| AUS-ADCVD-CABLES | Electric Grid | Components | reclassified | formal_eligibility | Kept at Electric Grid Components but reach changed to indirect: PVC flat electric cables are building wiring rather than network equipment. |
| AUS-ARENA-RDD | Electric Grid | Refining | unsupported |  | Ledger has 5 Electric Grid/Refining rows (alumina/aluminium decarbonisation); the Atlas records low emissions metals at sector level (advanced_manufacturing), not as grid refining. |
| AUS-COPPER-SMELTER-SUPPORT | Electric Grid | Extraction | reclassified | indirect_enabling | Value chain study only; no mine support. |
| AUS-CRITICAL-MINERALS-FINANCE | Batteries | Refining | reclassified | observed_use | Ledger financings in scope are HPA (Components in Atlas) and lithium mining; no battery-mineral refinery CMF loan identified in the sources read. |
| AUS-CRITICAL-MINERALS-FINANCE | Electric Grid | Refining | reclassified | observed_use | High purity alumina is coded Batteries Components / other critical minerals in the ledger, not Electric Grid. |
| AUS-CRITICAL-MINERALS-FINANCE | Electric Vehicles | Extraction | unsupported |  | No EV-mapped extraction financing found (rare-earth financings are refinery or integrated projects coded Refining). |
| AUS-CRITICAL-MINERALS-GRANTS | Batteries | Extraction | reclassified | formal_eligibility | Eligible under the instrument; no extraction-only award found. |
| AUS-CRITICAL-MINERALS-GRANTS | Electric Grid | Extraction | unsupported |  | No copper or aluminium extraction award found under the programs read. |
| AUS-CRITICAL-MINERALS-GRANTS | Electric Vehicles | Extraction | unsupported |  | No EV extraction award found. |
| AUS-CRITICAL-MINERALS-RESERVE | Batteries | Refining | reclassified | potential_applicability | Battery minerals are strategic materials via the Critical Minerals List but not a stated focus. |
| AUS-CRITICAL-MINERALS-RESERVE | Electric Vehicles | Extraction | unsupported |  | No extraction-stage element found in the Act, budget papers or EFA page. |
| AUS-ENERGY-INFRASTRUCTURE-COMMISSIONER | Wind | Deployment | reclassified | indirect_enabling | Complaints and engagement office without approval or funding power: indirect enabling. Remit now covers solar, storage and transmission too. |
| AUS-FMIA-INNOVATION-FUND | Batteries | Assembly | reclassified | potential_applicability | RETM priority may apply; no targeting text or award found. |
| AUS-FMIA-INNOVATION-FUND | Electric Grid | Refining | unsupported |  | Green Metals priority (iron, steel, alumina, aluminium) recorded at sector level (advanced_manufacturing); no basis for an Electric Grid/Refining cell. |
| AUS-FMIA-INNOVATION-FUND | Solar | Components | reclassified | potential_applicability | RETM priority may apply; no targeting text or award found. |
| AUS-FUEL-SECURITY-FACILITY | Oil | Refining | unsupported |  | Facility secures imported diesel and jet fuel; no domestic refining support found in the EFA page or Act text. NEIS ledger rows tagged to this policy (Boosting Australia's Diesel Storage Program 2021-22) belong to an earlier, separate progr |
| AUS-HYDROGEN-HEADSTART | Green Hydrogen | Assembly | unsupported |  | Round 2 welcomes projects improving electrolyser efficiency within production plants; no electrolyser manufacturing targeting found. |
| AUS-HYDROGEN-PTI | Green Hydrogen | Assembly | unsupported |  | Statute rewards hydrogen production; any effect on electrolyser manufacturing is inferential and not stated in the sources. |
| AUS-NRFC | Batteries | Refining | reclassified | formal_eligibility | Value-add in resources priority area covers mineral processing; no battery-mineral refining investment found in the ledger. |
| AUS-NRFC | Electric Grid | Assembly | reclassified | observed_use | Intellihub loan is smart meter rollout (Deployment), not assembly. |
| AUS-NRFC | Electric Grid | Refining | reclassified | formal_eligibility | Industrial manufacturing priority area names alumina and aluminium and refining and smelting metals; Alpha HPA coded Batteries Components in the ledger. |
| AUS-NRFC | Solar | Assembly | reclassified | formal_eligibility | Renewables manufacturing priority area; no solar investment found. |
| AUS-POWERING-THE-REGIONS | Coal | Recovery | unsupported |  | No coal recovery or mine-closure use found in the sources read. |
| AUS-QLD-MANUFACTURING | Electric Grid | Assembly | unsupported |  | No grid equipment assembly element found (flow batteries recorded as Batteries). |
| AUS-QLD-MANUFACTURING | Electric Grid | Refining | reclassified | observed_use | Alpha HPA award recorded as Batteries Components following the NEIS ledger convention. |
| AUS-RET | Batteries | Deployment | reclassified | formal_eligibility | Direct since the 2025 Cheaper Home Batteries amendments: battery connected solar PV small generation units earn additional STCs (reg 20ACA). Atlas also adds Geothermal Deployment (s 17(1)(g)). |
| AUS-SAFEGUARD-MECHANISM | Coal | Recovery | reclassified | formal_eligibility | Rule covers run-of-mine coal (item 17: Coal Extraction, direct) and electricity generation (Coal Deployment). |
| AUS-SAFEGUARD-MECHANISM | Gas | Recovery | reclassified | formal_eligibility | Rule covers gas extraction/processing (items 29-30) and LNG (items 31-32): Gas Extraction and Refining, not Recovery. |
| AUS-SAFEGUARD-MECHANISM | Green Hydrogen | Deployment | reclassified | formal_eligibility | Hydrogen production facilities have production variables (items 99-100); Atlas records Green Hydrogen Refining, direct regulatory coverage. Atlas also adds critical-mineral mining and refining items (lithium, nickel, rare earths, copper). |
