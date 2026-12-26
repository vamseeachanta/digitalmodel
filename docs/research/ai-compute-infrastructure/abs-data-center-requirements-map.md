# ABS data-centre requirements mapped to digitalmodel modules

Issue: #5850. Gap issue: #6494. Checked 23 Dec 2026. Public source only. This note gives clause numbers and values; it copies no text from the document.

**Answer.** The ABS requirements for floating data centres set no thermal limits, no cooling-capacity or intake and discharge temperatures, no ventilation rates and no IT motion limits. The document places IT equipment, cooling and climate control outside the scope of class (1/4, 2/3). For stability, mooring and below-deck cooling water it refers to the ABS Offshore Rules and Barge Rules. The figures it does set cover fire safety in the server space, emergency power, the bilge system, escape routes, notation limits, survey intervals and bottom support. Of the 19 numeric rows, 18 have a screening helper under `power/datacenter/` (fire safety, emergency power and bilge, notation and survey). R17 is covered in part: the `unsupported_area_fraction` input of `geotechnical/mudmat.py` covers the foundation capacity check (bearing and sliding), not the structural analysis of the barge with uneven loading that 2/22 also asks for, which stays open in #6494. R20 records that 2/13 applies the battery requirements on a barge at any energy (not under 2/21); the 20 kWh threshold of R03 comes from 1/6.1 viii and 1/8 only. The 6 rows the issue asked about but the document leaves unset map to the existing thermal, stability, mooring and seakeeping modules.

## Source

- Title: Requirements for Data Centers for Marine and Offshore Applications (short label ABS-RQ-DATACENTER).
- Publisher: American Bureau of Shipping.
- Edition: October 2026 (version 5 in the ABS Rule Manager). ABS announced it on 16 Dec 2026.
- Read on 23 Dec 2026 from ABS's own Rule Manager: https://pub-rm20.apps.eagle.org/r/Data-Centers-for-Marine-and-Offshore-Applications
- Layout: Section 1 offshore data centres (later to become Offshore Rules Part 8 Chapter 18), Section 2 data-centre barges, Section 3 conversions, Section 4 surveys, Appendix 1 industry standards and Appendix 2 optional notations.

## Map

| Id | Clause | Requirement | Value | Unit | Module | Gap |
|---|---|---|---|---|---|---|
| R01 | 1/6.1 vi | oil-filled transformer in a server space makes it a category A machinery space above | 10 | kVA | `power/datacenter/abs_fire_safety.py` | #6494 |
| R02 | 1/6.1 vii | coolant flash point below which a server space is a category A machinery space | 135 | degC | `power/datacenter/abs_fire_safety.py` | #6494 |
| R03 | 1/6.1 viii, 1/8 | lithium-ion battery rated energy above which the battery requirements apply | 20 | kWh | `power/datacenter/abs_fire_safety.py` | #6494 |
| R04 | 1/8 | lithium-ion battery in a control station, threshold | 2 | kWh | `power/datacenter/abs_fire_safety.py` | #6494 |
| R05 | 1/6.3 | portable C-II extinguishers by server-space floor area | <250: 1; >250: 2; >1600: 4; >2500: 6; >3500: 8 | m2 | `power/datacenter/abs_fire_safety.py` | #6494 |
| R06 | 1/6.4 | maximum distance from any point to a manual call point | 20 | m | `power/datacenter/abs_fire_safety.py` | #6494 |
| R07 | 1/7 | low-flashpoint fuel tank capacity share of deadweight that triggers IGC stability criteria | 40 | percent | `power/datacenter/abs_notation_survey.py` | #6494 |
| R08 | 1/9 ii, 2/17 | emergency source takes load after loss of main power within (offshore units; barges on shore power through 2/17; not under 2/21) | 45 | s | `power/datacenter/abs_emergency_bilge.py` | #6494 |
| R09 | 1/9 iii | emergency power duration, offshore unit on external power | 18 | h | `power/datacenter/abs_emergency_bilge.py` | #6494 |
| R10 | 2/16, 2/17 | emergency power duration, barge within 5 NM of shore | 6 | h | `power/datacenter/abs_emergency_bilge.py` | #6494 |
| R11 | 2/21.2 | self-contained emergency supply, jetty-moored barge | 1 | h | `power/datacenter/abs_emergency_bilge.py` | #6494 |
| R12 | 2/2.1 | barge notation site limit, distance from shore | 5 | NM | `power/datacenter/abs_notation_survey.py` | #6494 |
| R13 | 2/2.1, 2/2.2, 2/2.3 | barge notation limit, persons on board | 36 | persons | `power/datacenter/abs_notation_survey.py` | #6494 |
| R14 | 2/8 | power bilge pumps where cooling water runs below deck, count and capacity each | 2, 11.0 | pumps; m3/h | `power/datacenter/abs_emergency_bilge.py` | #6494 |
| R15 | 2/11 | escape route minimum width and maximum dead-end corridor length | 0.71, 7 | m | `power/datacenter/abs_fire_safety.py` | #6494 |
| R16 | 2/19 | liferaft capacity (jetty-moored and support-vessel exceptions not modelled) | 100 | percent of persons on board | `power/datacenter/abs_notation_survey.py` | #6494 |
| R17 | 2/22 | bottom-founded mat barge, share of bottom bearing area taken as unsupported | 20 | percent | `geotechnical/mudmat.py` (in part) | #6494 |
| R18 | 4/3.3.2 | long-term station period that brings in Part 7B site-specific surveys | 5 | years | `power/datacenter/abs_notation_survey.py` | #6494 |
| R19 | 4/3.3.2 | UWILD taken as drydocking, for a long-term unit on station only, up to and including Special Periodical Survey No. 4 or this age | 4, 20 | survey number; years | `power/datacenter/abs_notation_survey.py` | #6494 |
| R20 | 2/13 | data-centre barge within 5 NM of shore (not under 2/21), every lithium-ion battery for the data-centre operation needs a recognised standard and third-party certification (no energy threshold) | any size | - | `power/datacenter/abs_fire_safety.py` | #6494 |
| N01 | 1/4, 2/3 | thermal limits and cooling capacity of IT equipment (outside class scope; above-deck cooling performance excluded for barges) | not set | - | `thermal/datacenter.py` | - |
| N02 | 1/4 | cooling-water intake and discharge temperatures (below-deck cooling water follows Offshore Rules Part 4 Ch 2 for sea inlets and overboard discharges) | not set | - | `thermal/liquid_cooling.py` | - |
| N03 | 1/4 | ventilation of server spaces (Offshore Rules apply; no rate set) | not set | - | `thermal/iso8861.py` | - |
| N04 | 1/4, 2/6 | intact and damage stability (Offshore Rules Parts 3A to 6; Barge Rules Part 3 Ch 6) | not set | - | `naval_architecture/stability.py` | - |
| N05 | 1/4, 2/3, 2/9 | position mooring (in class for offshore units; for barges a designer statement only) | not set | - | `dynmoor_mooring/workflow.py` | - |
| N06 | 2/3 | motion or acceleration limits for IT equipment (none set; App 2 optional VIB-M notation uses conventional marine vibration limits) | not set | - | `vessel_seakeeping/workflow.py` | - |

Table 1. Clauses of the ABS data-centre requirements (October 2026) and the digitalmodel module or gap issue for each. R01 to R19 set a figure; R20 sets a requirement with no figure; N rows are figures the issue asked about but the document leaves to other ABS Rules or outside class. In R05 the count is the number of extinguishers for a floor area in m²; the document does not say what applies at exactly 250 m².

## Notes

- R08: 2/21 replaces 2/12 to 2/19 for a jetty-moored barge, so the 45 s takeover limit does not apply there; 2/21.2 sets only the 1 h supply. For a barge within 5 NM that is not on shore power (2/16), the emergency source follows Barge Rules 3-5-2/9, which this note has not read; the screen still applies 45 s to `barge_near_shore` when a takeover time is given.
- R20: 2/21 may replace 2/12 to 2/19, 2/13 included, for a barge moored alongside a jetty or pier, and the last paragraph of 2/22 lets a bottom-founded barge connected by gangways use the same set. 2/21.1 to 2/21.4 set no battery requirement. On such a barge the battery requirements come from 1/6.1 viii through 2/10, above 20 kWh. `battery_requirements_apply` takes the unit types of the emergency-power screen: `barge_near_shore` returns True at any energy, and `jetty_moored_barge` uses the Section 1 thresholds. The Barge Rules (July 2026) have not been read for further battery rules on a barge built to 2/21.
- R17: `mudmat_bearing_capacity(..., unsupported_area_fraction=ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION)` takes 20 % of the effective area as unsupported. The supported area sets the vertical capacity, the cohesion term of the sliding resistance and the inclination factors; the bearing pressure keeps the full effective width and length.
- N01 to N03: `thermal/datacenter.py` holds the ASHRAE inlet ranges, `thermal/liquid_cooling.py` the coolant energy balance and `thermal/iso8861.py` the engine-room ventilation method. These are owner or industry criteria, not ABS class figures.
- The related AIC-09 note (PR #5874) could not get the document on 22 Dec. The Rule Manager reader served it on 23 Dec.

## Continual improvement

- Recheck the edition when ABS moves Section 1 into Offshore Rules Part 8 Chapter 18, and when Sections 2 and 3 move into the Barge Rules.
- Close #6494 in small PRs, one per group, each with its own screening helper and tests.
