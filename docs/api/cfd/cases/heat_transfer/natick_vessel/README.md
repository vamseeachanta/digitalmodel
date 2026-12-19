# Undersea data center: Project Natick Phase 2 heat balance

The well-documented undersea test is Microsoft Project Natick (Phase 2,
Orkney, June 2018 to July 2020), not Google. No Google undersea test was found
in public sources; Google's related work is a seawater-cooled land data
center at Hamina, Finland, and a floating data center patent. The public
sources and their gaps are listed in
[natick_public_data.md](natick_public_data.md).

The recreated heat balance supports Microsoft's two published thermal claims.

- **Discharge "a fraction of a degree warmer".** At the 240 kW rating this
  needs at least 60 kg/s (3.5 m3/min) of seawater through the rack heat
  exchangers.
- **Water "a few thousandths of a degree warmer at most" a few metres
  downstream.** The hull carries only about 1.2 % of the heat. The CFD hull
  path then gives 0.0005 K at 5 m behind the vessel.

The rack heat exchanger discharge carries 98.8 % of the heat. Its plume is
not modelled, because the outlet location and flow are not public. Fully
mixed into a stream tube of the vessel's cross-section at 0.5 m/s, it would
warm the water by about 0.02 K.

At full load and 10.5 C seawater, the network predicts a cold aisle of
13.3 C. The one published internal value is 12 C at deployment. The
difference is consistent with part load at deployment or a more effective
heat exchanger. Public data cannot separate the two.

## 1-D thermal network

`src/digitalmodel/thermal/natick.py`. IT heat goes into the nitrogen loop. The
rack heat exchangers pass it to the pumped seawater, which is discharged. A
small part leaves through the hull: internal natural convection, the steel
wall, then external forced convection in the current.

| Input | Value | Basis |
|---|---|---|
| Vessel | 12.2 m long, 2.8 m diameter; 1.0 m deep domed end caps; hull area 109.8 m2 | Published size; cap shape assumed |
| IT load | 240 kW | Published rating |
| Seawater | 10.5 C (7 C winter, 13 C summer for range) | Third-party Orkney climatology; site value not public |
| Server gas rise | 12 K | Assumed |
| Rack heat exchanger | Effectiveness 0.80 (gas side); seawater rise 1.0 K, so 60.2 kg/s | Assumed; not public |
| Hull | 25 mm steel; internal h = 3 W/(m2 K) natural convection | Assumed; not public |
| Current | 0.5 m/s near bed | Assumed; Microsoft gives only "up to nine miles per hour" peak (surface) |
| External h | 785 W/(m2 K), turbulent flat plate with uniform flux, Nu_x = 0.0308 Re_x^0.8 Pr^(1/3) | Incropera Eq. 7.46 |

Table 1. Network inputs.

| Result (10.5 C seawater, 240 kW) | Value |
|---|---|
| Cold aisle / hot aisle | 13.3 C / 25.3 C |
| Heat to seawater via rack heat exchangers | 237.1 kW (98.8 %) |
| Heat through the hull | 2.9 kW (1.2 %), hull UA 328 W/K |
| Discharge temperature rise | 0.99 K |
| Mean outer hull rise, real hull share | 0.03 K |
| Sensitivity: effectiveness 0.90 | cold aisle 11.7 C |
| Sensitivity: internal h 10 W/(m2 K) | hull share 3.8 %, cold aisle 12.9 C |
| Sensitivity: current 0.1 m/s | external h 217 W/(m2 K); hull share unchanged (internal side governs) |

Table 2. Network results.

## Axisymmetric CFD: hull and wake

The vessel is a body of revolution in a uniform 0.5 m/s axial current
(5 degree wedge, k-omega SST, buoyancy off). The model runs transient with
buoyantPimpleFoam, because steady SIMPLE diverged in the separated wake behind
the blunt tail. Fields are averaged from 200 to 300 s. The hull carries the
bounding flux: all 240 kW at 2,185 W/m2, the hull-as-heat-exchanger concept
of United States patent 9,801,313. The problem is linear in the flux at
constant properties, so the real hull case is the bounding result times
0.012.

| Quantity | CFD | Hand or published | Difference | Cause of differences over 10 % |
|---|---|---|---|---|
| Mean hull rise, bounding (K) | 2.03 | 2.78 (flat plate, uniform flux) | -27 % | The CFD h of 1,075 W/(m2 K) is 37 % above the flat-plate value along the whole hull. The thermal wall function at Pr = 9.6 with y+ of 1 to 60 (mean 22) is uncertain by tens of percent. The domed nose also thins the boundary layer. A wall-resolved mesh (y+ about 1) is needed to settle it |
| Hottest hull point, bounding (K) | 9.7 | | | Nose stagnation point |
| Wake peak rise, bounding, 1 / 5 / 10 / 20 / 35 m behind the tail (K) | 0.117 / 0.044 / 0.033 / 0.023 / 0.015 | | | |
| Wake peak rise, real hull share (K) | 0.0014 / 0.0005 / 0.0004 / 0.0003 / 0.0002 | "a few thousandths of a degree warmer at most" a few metres downstream (Phase 1 estimate) | consistent | |
| Mixed rise at the outlet plane, bounding (K) | 0.000148 | 0.000166 (240 kW in the 15 m radius domain) | -11 % | Part of the heat is still in transit in the slow wake at the end of the averaging window |
| Discharge rise (K) | not modelled | "a fraction of a degree warmer than ambient" | consistent if seawater flow is at least 60 kg/s | Discharge location and flow not public |
| Cold aisle (C) | network 13.3 at full load | 12 at deployment (June 2018) | +1.3 K | Load at deployment, heat exchanger performance and site seawater temperature are not public |

Table 3. Natick vessel CFD and network against hand calculation and published data.
41,800 cells, 300 s simulated (10,955 time steps), 4 ranks, 71 minutes.

![Natick vessel](results/bounding_240kW_0p5ms/natick_vessel.png)

## Reliability: what the test found

- The Phase 2 failure rate was "one-eighth that of the land-based control
  group" (Microsoft, September 2020). Press reports give 6 of 855 servers
  failed in the sea (0.7 %) against 8 of 135 on land (5.9 %). The land-control
  size is not confirmed by Microsoft.
- The reasons Microsoft gave are hypotheses, not results:
  - the dry nitrogen atmosphere is less corrosive than oxygen;
  - no people "bumping and jostling" components;
  - stable cold temperature.

  Failed servers and cables went to Redmond for analysis. No analysis has
  been published.
- Phase 1 (105 days, 2015) reported a PUE of 1.07. A rough check: pumping
  60 kg/s against an assumed 50 kPa at 60 % efficiency takes about 5 kW, or
  2 % of the IT load. Phase 2 PUE is not public.

## What cannot be recreated

- The internal temperature history and the server temperatures. Only the
  12 C cold aisle at deployment is public.
- The heat exchanger and pump design, seawater flow and discharge location.
  These are needed to model the discharge plume, which carries almost all
  the heat.
- Hull thickness, end-cap shape and the near-bed current and temperature at
  the site.
- The failure analysis, which is what would explain the reliability result.

## Reproduce

```sh
NP=4 ./Allrun <run_dir> 0.5 240000 300     # current m/s, hull heat W, end time s (averaging starts at half the end time)
python analyze.py <run_dir> results/bounding_240kW_0p5ms
```
