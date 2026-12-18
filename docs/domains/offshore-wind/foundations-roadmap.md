# Offshore wind foundations: road map (geotechnics first)

Status: draft for owner review, 16 December 2026. One page plus the table.

## The stream in one picture

```mermaid
flowchart LR
  subgraph D["1. Data"]
    D1["Installed foundations<br/>type, pile size, install method"]
    D2["Soils<br/>CPT, borings, lab tests"]
    D3["Metocean<br/>waves, wind, current, water depth"]
  end
  subgraph E["2. Engineering"]
    E1["Axial capacity"]
    E2["Lateral response<br/>p-y, PISA"]
    E3["Installation<br/>drivability, suction"]
    E4["Fatigue"]
    E5["Scour"]
  end
  subgraph B["3. Databases"]
    B1["Inputs and outputs<br/>per subcategory"]
  end
  subgraph C["4. Environment against capacity"]
    C1["Design loads from metocean<br/>against capacity: utilisation"]
  end
  subgraph P["5. Products"]
    P1["Articles"]
    P2["MCP tools"]
  end
  D --> E --> B --> C --> P
  D --> B
  X["Benchmarks<br/>openpile, groundhog, OrcaFlex"] -.-> E
```

Read left to right: what is in the ground and in the water, what the soil can
carry, where every input and result is stored, whether the capacity covers the
loads the site produces, and what is published from it.

## Blocks: what exists, what is missing, the benchmark, the order

| Block | Exists today | Missing | Open-source library or third-party tool | Order |
|---|---|---|---|---|
| 1a Installed foundations | worldenergydata `data/modules/wind/offshore_foundations/`: 150 commissioned farms in 17 countries, 263 sources, source per field (added with this road map). USWTDB (onshore turbines in the United States) | Blank in the 150 rows: pile diameter 88, soil summary 132, hammer energy 138. China has 3 rows. No per-turbine positions | Public operator, contractor and consent documents; EMODnet; Wikipedia lists (CC BY-SA) | 1 (done, extend) |
| 1b Soils | digitalmodel `geotechnical/cpt.py` (CPT correction, normalisation, Ic zones, Su from Nkt); `data/geotechnical/geotech_database.yaml` (139 sourced parameter rows) | Public site investigation data per farm (CPT logs); a soil unit per dataset row beyond a text summary | groundhog CPT correlations (benchmark); Deltares GEOLib-Plus (CPT file reading, benchmark) | 2 |
| 1c Metocean | worldenergydata `metocean/` (table structures), NDBC CLI; digitalmodel `_jonswap.py`, `weather_window/`; MCP `scatter_workability`, `weather_window` | Extreme and operational sea states per farm location; 50-year current for scour | Public hindcasts (ERA5, NDBC, EMODnet); no library needed | 3 |
| 2a Axial capacity | `piles.py`, `pile_capacity.py` (API RP 2GEO alpha clay, beta sand); `py_curves.clay_tz`, `clay_qz`, `clay_tz_kraft` | Sand limiting friction and end bearing (finding, see inventory); CPT-based methods (ICP-05, UWA-05, Unified CPT method of Lehane et al. 2022); tension capacity | groundhog (cross-checked, clay agrees exactly once alpha is capped at 1.0) | 2 |
| 2b Lateral response | `py_curves.soft_clay_py`, `solve_lateral_pile` (Matlock); `lateral_soil_response.py` (API sand, Matlock); `tabulated_py_curves.py` | PISA rule-based model (Dunkirk sand, Cowden clay) for large-diameter monopiles; stiff clay; cyclic accumulation; natural frequency coupling | openpile (cross-checked within 3 percent); OrcaFlex (benchmark plan written); LPILE results as published | 1 (PISA next) |
| 2c Installation | `pile_drivability.py` (Smith 1-D, FHWA GEC 12); `anchors.suction_anchor_capacity` (uplift in clay) | Soil resistance to driving (Alm and Hamre, Stevens); suction installation pressure in sand and clay (DNV-RP-E303 style); vibro | groundhog Alm and Hamre SRD (benchmark); no maintained open wave-equation code found | 4 |
| 2d Fatigue | `fatigue/` (DNV-RP-C203 S-N, damage); MCP `sn_fatigue_life` | Mudline moment ranges from a soil-structure model; soil damping | OrcaFlex time domain (benchmark) | 5 |
| 2e Scour | `scour.py` (HEC-18 screen, critical current, rock armour stability) | Wave plus current scour for monopiles (Sumer and Fredsoe); time development | No maintained Python package; hand checks against published model tests | 5 |
| 3 Databases | `geotech_database.yaml` (soil parameters with source rows); the foundations dataset (inputs) | Output tables: capacity, stiffness and utilisation per farm and soil unit, with the function version that produced them | Plain CSV plus schema and loader, as for the foundations dataset | 3 |
| 4 Environment against capacity | Not built | For each dataset row: design metocean, mudline loads, axial and lateral utilisation, scour depth against embedment | OrcaFlex for loads (benchmark); digitalmodel functions for capacity | 6 |
| 5 Articles and MCP tools | Website: part 0 geotechnical article draft (this change); parts 1 to 11 drafts open. MCP: 10 read-only tools, none geotechnical | MCP tools for pile axial capacity, Matlock p-y and suction anchor capacity | Existing AceEngineer MCP server | 7 |

Table 1. Road map blocks, current state and order of work. Order 1 is next.

## Order of work

1. Lateral: add a PISA rule-based module (sand and clay), cross-checked against
   openpile, then run the OrcaFlex benchmark in
   `orcaflex-monopile-benchmark-plan.md` on the OrcaFlex machine.
2. Axial: add the API RP 2GEO sand table with limits to `piles.py`, then a
   CPT-based method; tie `cpt.py` outputs to the capacity inputs.
3. Databases: write capacity and stiffness outputs per farm and soil unit;
   attach metocean per farm location.
4. Installation: soil resistance to driving and suction installation.
5. Fatigue and scour from site metocean.
6. Environment against capacity: utilisation per dataset row.
7. Publish: MCP tools for the cross-checked functions; articles follow each block.

Related: `geotechnical-inventory.md` (functions, standards, cross-checks),
`open-source-geotechnical-survey.md` (libraries),
`orcaflex-monopile-benchmark-plan.md` (benchmark to run later).
