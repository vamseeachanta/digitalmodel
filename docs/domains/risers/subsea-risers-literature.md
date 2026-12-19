# Subsea risers and flowlines: literature register

Issue 209 (WRK-5069). Scope: steel catenary risers (SCR), unbonded flexible
risers, hybrid risers and subsea flowlines. The pipeline study (WRK-5060)
covers line pipe; this register covers production-system methods.

Table 1 lists the sources. Editions are not asserted here; the edition governing
a project calculation must be confirmed from the licensed document.

| # | Source | Covers | Used for |
|---|--------|--------|----------|
| 1 | API RP 2RD, Design of Risers for Floating Production Systems and TLPs | Riser limit states, load classes, design factors | SCR strength checks |
| 2 | API RP 17B, Recommended Practice for Flexible Pipe | Flexible pipe design, materials, fatigue | Flexible riser and flowline design |
| 3 | API Spec 17J, Unbonded Flexible Pipe | Manufacturing and design requirements, utilisation factors | Armour utilisation, MBR |
| 4 | DNV-OS-F201, Dynamic Risers | LRFD limit states for metallic dynamic risers | SCR and hybrid riser checks |
| 5 | DNV-OS-F101, Submarine Pipeline Systems | Burst, collapse, local buckling | Flowline and riser wall checks |
| 6 | API 17B / ISO 13628-11, Flexible pipe systems | Flexible pipe systems for subsea and marine applications | Flexible riser configurations |
| 7 | Bai and Bai, Subsea Engineering Handbook | Design methods, installation, flow assurance | Method background |
| 8 | Bai and Bai, Subsea Pipelines and Risers | Pipeline and riser mechanics | Catenary and buckling background |
| 9 | Bridge and Howells, SCR fatigue at the touchdown zone | Touchdown-zone fatigue, seabed interaction | SCR fatigue method selection |
| 10 | 4Subsea, riser integrity and monitoring studies | In-service integrity, anomaly management | Integrity context |
| 11 | DNV-RP-C203, Fatigue Design of Offshore Steel Structures | S-N curves | Girth-weld fatigue |
| 12 | DNV-RP-F204, Riser Fatigue | Fatigue analysis procedure for risers | Wave-frequency and VIV fatigue |
| 13 | API RP 1111, Offshore Hydrocarbon Pipelines | Limit-state pipeline design | Flowline checks |

Table 1. Literature register. Entries 9 and 10 are named by author or
organisation; bibliographic details are not established in this repository
and must be added from the source documents before external citation.

## Synthesis

- Metallic dynamic risers (SCR, hybrid): DNV-OS-F201 and API RP 2RD define
  load-effect combination and limit states. The two differ in format (LRFD
  partial factors versus working-stress design factors); the governing format
  is a project decision.
- Flexible risers: API 17J and API 17B define layer function, utilisation of
  the tensile armour and the minimum bend radius (MBR). Capacity values are
  manufacturer-qualified; they are inputs, not outputs, of a screening calculation.
- SCR fatigue is governed by the touchdown zone. Seabed stiffness and trench
  development change the result; a static catenary does not establish fatigue life.
- Flowlines: burst, collapse and propagating buckling follow DNV-OS-F101 or
  API RP 1111; on-bottom stability and expansion are separate checks.

## Repository coverage

| Topic | Module | Tests |
|-------|--------|-------|
| Simple catenary SCR statics | `digitalmodel.subsea.catenary_riser` | `tests/subsea/catenary_riser/` |
| Flexible cross-section, 17J armour, MBR | `digitalmodel.subsea.flexible_pipes` | `tests/subsea/flexible_pipes/` |
| Riser fatigue | `digitalmodel.riser_fatigue` | module tests |
| Worked examples (this study) | both of the above | `tests/subsea/risers_study/` |

Table 2. Implementation map.

## Gaps

- Rainflow and S-N fatigue for flexible tensile armour (API 17B): not implemented.
- Carcass collapse and pressure-armour capacity: not implemented.
- Hybrid riser (tower plus jumper) statics: not established; no module identified.
- Dynamic SCR response: not established; requires time-domain analysis software and
  environmental data outside this repository.
