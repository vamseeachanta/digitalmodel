# Proposal: cold-plate lookup table from HT-05 and HT-06

**Answer.** A table of cold-plate thermal resistance and pressure drop against flow, fin pitch and heat flux needs about 98 runs and about 25 solver-hours on 4 ranks. 75 of the runs are porous-model runs, and 23 are resolved runs that anchor and check them. This is a proposal: no run has been made. It should start only after two conditions are met. First, HT-05 needs a registry pass. Second, the resolved pressure-drop grid study of HT-06 has enough cells across a channel (Section 3).

## 1. What the table gives

| Axis | Values | Count |
|---|---|---:|
| Flow | 0.5, 1.0, 1.5, 2.0, 3.0 L/min | 5 |
| Fin pitch (channel : fin = 3 : 2, as HT-06) | 0.4, 0.5, 0.6, 0.8, 1.0 mm | 5 |
| Heat flux over the die footprint | 50, 100, 150 W/cm² | 3 |

Table 1. Axes. Fin height 3.000 mm, base 2.000 mm, fin block 40 mm long, manifold and die footprint as in HT-06.

Outputs at each point:
- mean and maximum heater-to-inlet resistance (K/W);
- port-to-port pressure drop and fin-block pressure drop (Pa);
- busiest-channel flow share;
- heat balance.

The table is delivered as a CSV file with a linear interpolation function, and a held-out check states the interpolation error.

**Heat flux only matters with temperature-dependent water.** HT-05 and HT-06 use constant water properties. With constant properties, resistance and pressure drop do not depend on heat flux, so the third axis would add no information. The table should use the viscosity and conductivity fits of HT-03. In HT-03, fixing them at the inlet temperature raised the channel pressure drop by 28 to 97 % (HT-03 README, Table 5a).

## 2. Runs and hours

| Block | Runs | Basis for the hours | Solver-hours |
|---|---:|---|---:|
| Porous sweep: every pitch, flow and heat flux | 75 | HT-06 porous fine grid: 0.29 million cells, 1500 iterations at 0.45 µs per cell-iteration, about 0.05 h a run | 4 |
| Resolved anchors: pitches 0.4, 0.6 and 1.0 mm at 0.5 and 3.0 L/min, 100 W/cm², three grids each | 18 | three grids of about 1.1, 2.5 and 5 million cells, 1000 iterations each from the next coarser grid, at 1.0 µs per cell-iteration (HT-06 resolved: 0.6 to 1.2) | 14 |
| Held-out resolved checks at off-grid points, fine grid only | 5 | about 1.4 h each | 7 |
| **Total** | **98** | | **25** |

Table 2. Run plan, 4 ranks per run. The hours are estimates scaled from the measured HT-06 rates, not measurements.

The porous coefficients for each pitch come from duct theory, as in HT-06 (Shah and London friction, Steinke and Kandlikar K(∞), assumed Stephan heat transfer). None is fitted to the resolved runs. At each anchor pitch and 100 W/cm², both resistance and pressure drop must be within 5 % of the corresponding resolved values at both flows. This checks agreement between models at those points only.

## 3. Conditions before running

- **HT-05 remains open.** The four-grid record meets the numerical limits, with 0.50 % resistance uncertainty and −2.1 % pressure error. The original setups and monitor histories are needed to verify matching conditions and settling before the lookup study can start.
- **More cells across the channel for pressure drop.** HT-05 shows that a grid with 4, 6, 9 or 13 cells across a channel loses 12.9, 6.3, 2.9 and 1.4 % of the developed friction. That is a property of the second-order stencil, and the closed form gives it exactly (`scripts/cfd/heat_transfer/ht05_closed_form.py`). For HT-06 the predicted developed friction errors on 4, 6 and 8 cells across are −13.7, −7.2 and −4.4 % for its 0.300 mm channel. Total fin-block pressure bias remains unestablished. The anchors should use about 8, 12 and 16 cells across, and the 0.4 mm pitch gets the same counts.
- **Report the limits of the comparison.** On the [HT-03 fine grid, Tables 3 and 5](runs/ht-03-micro-channel/README.md#2-temperatures), predicted thermocouple temperature rises above the water inlet were 1 to 14 % high and total pressure drops were 23 to 29 % high. Those errors apply to HT-03 alone. Hardware accuracy for the proposed table remains unestablished.

## 4. Validation against measurements

State an acceptance criterion for each quantity before comparing predictions with vendor or laboratory measurements. Report measurement uncertainty and the comparison for each tested geometry and operating range. Following [NASA’s CFD validation guidance](https://www.grc.nasa.gov/www/wind/valid/tutorial/valassess.html), claim validation only for measured quantities that meet their criteria within that range and geometry.

For example, a port-to-port pressure-drop curve at 0.6 mm pitch and 100 W/cm² can support a claim only for that pressure drop over the measured flows at that geometry and heat flux. Accuracy remains unestablished at other pitches, heat fluxes and flows, and for fin-block pressure drop, thermal resistance, busiest-channel flow share and heat balance.

## Continual improvement

- Extend measurement coverage across pitches and heat fluxes, recording pressure-tap locations and thermal boundary conditions with each curve.
- Add a fourth axis, the fin height, only after the first table is used and a design question needs it.
