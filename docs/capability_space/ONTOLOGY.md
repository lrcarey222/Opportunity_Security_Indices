# Industrial capability ontology

Source files: `data/capability_space/ontology/families.yml`, `capabilities.yml` and `application_domains.yml`. They are compiled by `scripts/66` into `tables/capabilities.csv`, `capability_relations.csv` and `capability_concordances.csv`.

## 1. Levels and identifiers

| Level | Id pattern | Example |
|---|---|---|
| Family | `CAP-<FAM>` | `CAP-PRO` Process and production engineering |
| Capability | `CAP-<FAM>-<NNN>` | `CAP-PRO-002` High-volume precision coating and film processing |
| Manifestation | `CAP-<FAM>-<NNN>-<slug>` | `CAP-PRO-002-electrode-coating` Battery electrode coating and calendering |

Ids are permanent and technology-independent. A retired id is never reused. Renaming a capability keeps its id.

The brief's two worked examples are represented as follows:

- `CAP-PRO-002` → `CAP-PRO-002-electrode-coating`. The family Production engineering contains the capability High-volume precision coating, whose manifestation is battery electrode coating.
- `CAP-DES-003` (power electronics design) has three manifestations: `-ev-traction-inverter`, `-grid-inverter` and `-industrial-drive`. One capability is defined once and linked to three applications.

## 2. Families (12)

| Family | Name |
|---|---|
| CAP-SCI | Scientific and technological knowledge |
| CAP-DES | Product design and engineering |
| CAP-PRO | Process and production engineering |
| CAP-MFG | Manufacturing execution |
| CAP-EQP | Production technology and equipment |
| CAP-SFT | Software and digital systems |
| CAP-SYS | Systems integration |
| CAP-TST | Testing, qualification and metrology |
| CAP-SCL | Industrial scaling and delivery |
| CAP-SCN | Supply-chain and ecosystem coordination |
| CAP-OPS | Operations and lifecycle management |
| CAP-ORG | Commercialization and organizational capability |

Each family is tied to an established construct, recorded in its `lineage` field in families.yml:

- Lall's (1992) investment, production and linkage capabilities. Investment maps to CAP-SCL; production to CAP-PRO and CAP-MFG; linkage to CAP-SCN.
- Bell and Pavitt's (1993) distinction between production capacity and technological capability. This is why CAP-MFG (running production) and CAP-PRO and CAP-SCI (changing it) are separate.
- Nelson and Winter's (1982) routines (CAP-MFG, CAP-ORG).
- Cohen and Levinthal's (1990) absorptive capacity (CAP-SCI-004).
- Teece, Pisano and Shuen's (1997) dynamic capabilities (CAP-ORG).
- Pisano and Shih's industrial commons (CAP-SCN-004).

One refinement to the brief's list: "Production technology" is named "Production technology and equipment" (CAP-EQP). It covers designing and building tooling and equipment, which differs from using equipment (CAP-MFG) and from improving the process (CAP-PRO). The three have different occupational and trade signatures, and different implications when equipment is imported.

## 3. Granularity criteria

- **G1 (existence).** A capability is used, or plausibly usable, in at least two distinct products or industries. It also has an observable signature: occupations, CPC groups, NAICS industries or equipment HS codes. A capability that no data source could ever observe is not defined.
- **G2 (split and merge).** Split when the parts differ both in their observable signature and in their likely transferability. Example: high-volume sheet-metal stamping (CAP-MFG-001) versus precision machining process engineering (CAP-PRO-005). Merge when no data could distinguish the parts.
- **G3 (manifestation).** Create a technology-specific manifestation only when the technology-specific know-how matters for the pilot questions. That means it is newly required by the technology's transition (auto: ICE to EV; grid: legacy to modernized grid equipment, i.e. inverter-based, HVDC, SF6-free and digital), tied to the scale of that technology's industry, or relevant to a licensing or FDI scenario. Examples: CAP-DES-002-ev-skateboard (newly required by EVs), CAP-PRO-012-goes (a single US producer, a historically licensed process and a transformer bottleneck) and CAP-DES-011-sf6-free (required as the EU F-gas Regulation 2024/573 phases out SF6). The technology of a manifestation is recorded in its `technology` field; a pilot's mapping file names its technology at the top level (`technology:`, an id from `vocab.yml`).
- **G4 (activity is not capability).** Production activities (`pilot_activities.yml`) draw on capabilities. They are never capabilities themselves.

These rules gave 55 capabilities in the auto pilot. Each family has 3 to 9, so no family dominates and none is a single item. The battery supply-chain extension (December 2026) added one, CAP-PRO-010 (mineral extraction and beneficiation), because no existing capability covered winning and concentrating ore, and seven sub-capabilities under CAP-PRO-002 and CAP-PRO-004. The grid pilot (December 2026) added eight capabilities (CAP-PRO-011, CAP-PRO-012, CAP-DES-009 to CAP-DES-011, CAP-SYS-004, CAP-SFT-005, CAP-TST-005) and three sub-capabilities. The registry holds 64 capabilities and 23 sub-capabilities.

## 4. Fields per capability

The brief's required fields map to the schema as follows.

| Brief field | Where it is held |
|---|---|
| Canonical id | `id` |
| Name, definition | `name`, `definition` |
| Parent | `family` (manifestations: `parent_id`) |
| Related capabilities, complementarities | `related`, `complements` → `capability_relations` |
| Required knowledge and skills | `knowledge`, `skills` (O*NET element names, resolved to ids at build) |
| Relevant occupations | `soc` (SOC 2018), plus scored links from O*NET profiles |
| Equipment and assets | `equipment` |
| Industrial processes | `processes` |
| Potential applications | `applications` (domains in application_domains.yml) |
| Evidence of transferability | `transferability: {status, note}` |
| References | `refs`. Empirical studies are full Evidence Base records. |
| Classification links | `cpc`, `naics`, `soc` → `capability_concordances` |

## 5. Status and review

Every capability has `status: draft`. Definitions, families and links were curated from engineering and industrial-organisation knowledge in this session. A researcher still needs to review them: start with the 13 manifestations and the transferability notes, which are mostly `hypothesized`. Curated classification links are `mapping_quality: inferred`. The scored occupation links computed from O*NET are reproducible, but they show similarity, not proof.
