# Subsea risers and flowlines: method selection

Issue 209 (WRK-5069). Companion to `subsea-risers-literature.md`.

## Selection

| Item | Primary method | Alternative considered | Rationale |
|------|----------------|------------------------|-----------|
| SCR static configuration | Analytical catenary, horizontal tangent at touchdown (`SimpleCatenaryAnalyzer`) | Finite-element static solution | Closed form, checkable by hand; ignores bending stiffness, current and seabed friction, so it is a screening result |
| SCR tension and angle | T_top = H + w d; sin(theta) = H / T_top | Iterative FE | Exact for the catenary assumptions |
| SCR strength | DNV-OS-F201 LRFD | API RP 2RD working stress | Partial factors are explicit per limit state; API format remains a cross-check |
| SCR fatigue | Not selected for implementation here | Bridge and Howells touchdown-zone method, DNV-RP-F204 | Requires dynamic response and seabed model; not established by statics |
| Flexible riser armour | API 17J utilisation of wire stress (`verify_flexible_pipe`) | Full layer-by-layer FE | Screening of eta x SMYS limit with manufacturer SMYS |
| Flexible riser MBR | Developed radius R = sqrt(EI/T)/theta (`screen_bend_stiffener`) | Detailed tapered stiffener design | Gives the EI needed to reach a given MBR |
| Flowline wall | DNV-OS-F101 burst and collapse (existing pipeline modules) | API RP 1111 | Consistent with WRK-5060 |

Table 1. Method selection. Each row states the primary method and the reason it was
chosen over the alternative.

## Worked example 1: SCR catenary

Input: 273.100 mm OD, 20.600 mm wall, X65, oil-filled, 1500 m water depth,
2000 m length, horizontal tension H = 300 kN.

| Quantity | Hand calculation | Computed |
|----------|------------------|----------|
| Effective weight w | from section and fluid densities | 1021.57 N/m |
| Catenary parameter a = H/w | 300 000 / 1021.57 | 293.665 m |
| Top tension H + w d | 300 000 + 1021.57 x 1500 | 1.832 MN |
| Suspended length sqrt(d(d+2a)) | | 1769.46 m |
| Top angle from vertical asin(H/T) | | 9.423 deg |

Table 2. SCR catenary results. The values are statics for the stated
assumptions; strength and fatigue against DNV-OS-F201 are not established by this example.

## Worked example 2: flexible riser MBR and armour

Input: EI = 50 kN m^2, effective tension T = 500 kN, end rotation theta = 0.2 rad,
qualified MBR = 2.500 m (illustrative values, not a product).

| Quantity | Hand calculation | Result |
|----------|------------------|--------|
| Developed radius sqrt(EI/T)/theta | sqrt(0.1)/0.2 | 1.581 m |
| EI required T (theta MBR)^2 | 500e3 x 0.25 | 125 kN m^2 |
| MBR check | 1.581 m < 2.500 m | fails; stiffener or larger EI needed |
| Armour stress (A = 0.004 m^2, 35 deg) | 500e3 / (0.004 cos 35) | 152.6 MPa |
| Allowable, normal case (eta 0.67, SMYS 700 MPa) | 0.67 x 700 | 469 MPa; utilisation 0.325 |

Table 3. Flexible riser screening. The eta value is the repository's indicative
utilisation factor; the governing API 17J value must be taken from the licensed edition.

## Verification

`tests/subsea/risers_study/test_subsea_risers_worked_examples.py` pins both
examples against closed-form values (9 tests).
