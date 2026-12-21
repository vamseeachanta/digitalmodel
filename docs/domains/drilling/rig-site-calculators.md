# Circulating and sliding in a 6,000 ft example well

At 100 strokes/min, fluid takes **9.88 min down the pipe** and **37.65 min
back up the annulus**. A 5 bbl return line adds 0.53 min to the time from
the bit to the sampling point. The calculation assumes steady flow, a full
system, no losses and no slip between the fluid and a tracer.

The well and motor inputs below are synthetic. The actual hole enlargement,
pump efficiency and motor performance are **not established** without caliper,
pump and motor data. This example calculates fluid transit and a geometric
slide. It does not predict cuttings arrival or establish operating limits.

| Quantity | Default field units | `units="si"` |
|---|---|---|
| Diameters and piston stroke | in | mm |
| Measured length, TVD and offsets | ft | m |
| Volume and capacity | bbl and bbl/ft | m³ and m³/m |
| Pump delivery and flow | bbl/stroke and U.S. gal/min | m³/stroke and L/min |
| Density, pressure and gradient | ppg, psi and psi/ft | kg/m³, kPa and kPa/m |
| Motor speed factor and torque | rev/U.S. gal and ft·lbf | rev/L and N·m |
| Motor yield | °/100 ft | °/30 m |

Table 1. Each calculation uses one column. Both columns use SPM, minutes
and degrees. Circulation and motor functions use the paired units directly.

## Pump delivery

A triplex has three 6 in pistons with 12 in stroke and 90% volumetric
efficiency. Delivery per cycle is 3 × 9π × 12 × 0.9 = 291.6π in³. Divide
by 9,702 in³/bbl for delivery, or by 231 in³/U.S. gal and multiply by 100
for flow. A double-acting duplex with 2 in rods would instead sweep
2 × (9π + 8π) × 12 × 0.9 = 367.2π in³ per cycle.

```pycon
>>> from digitalmodel.well.drilling import rig_calcs as rig
>>> pump = rig.pump_output(6, 12, 0.9, 100)
>>> round(pump.volume_per_stroke, 6), round(pump.flow_rate, 2)
(0.094423, 396.58)
>>> duplex = rig.pump_output(6, 12, 0.9, 100, kind="duplex", rod_diameter=2)
>>> round(duplex.volume_per_stroke, 6), round(duplex.flow_rate, 2)
(0.118903, 499.39)
>>> metric = rig.pump_output(152.4, 304.8, 0.9, 100, units="si")
>>> round(metric.volume_per_stroke, 6), round(metric.flow_rate, 2)
(0.015012, 1501.2)

```

## Volumes and lag

A 5 in OD, 4 in ID string runs through 3,000 ft of 10 in casing ID and
3,000 ft of nominal 8 in open hole. Assume 12.5% additional gross open-hole
volume. The effective squared diameter is 8² × 1.125 = 72 in². Subtract
the unchanged 25 in² pipe OD squared to obtain 47 in² for the lower annulus.

Let K = 3π/9,702 convert squared diameter in in² to bbl/ft. Pipe volume is
6,000 × 16K. Annular volume is 3,000 × (75 + 47)K. Open-end displacement
is 6,000 × (25 − 16)K and closed-end displacement is 6,000 × 25K.
Active surface volume is 100 bbl including the return line.

```pycon
>>> rows = [rig.Section(3000, 10, 5, 4), rig.Section(3000, 8, 5, 4, 1.125)]
>>> volumes = rig.system_volumes(rows, surface_volume=100)
>>> round(volumes.pipe, 3), round(volumes.annulus, 3), round(volumes.total, 3)
(93.257, 355.542, 548.799)
>>> round(volumes.hole, 3), round(volumes.open_end, 3), round(volumes.closed_end, 3)
(501.256, 52.457, 145.714)

```

The pipe and annulus contain 288,000π and 1,098,000π in³ respectively.
Divide each by 291.6π in³/stroke, then by 100 SPM. The sampling point adds
5 × 9,702 / (291.6π) strokes to the annular trip. Keep fractional strokes
until the final display.

```pycon
>>> times = rig.circulation_times(volumes.pipe, volumes.annulus, pump.volume_per_stroke,
...                               100, return_line_volume=5)
>>> for leg in (times.surface_to_bit, times.bottoms_up, times.lag):
...     print(round(leg.strokes, 2), round(leg.minutes, 2))
987.65 9.88
3765.43 37.65
3818.39 38.18

```

## Pressure at 5,000 ft true vertical depth

With 10 ppg mud, the field gradient is 0.052 × 10 = 0.52 psi/ft.
An assumed 260 psi of annular loss adds 260 / (0.052 × 5,000) = 1 ppg
to the circulating density. The 6,000 ft measured length sizes the volumes.
The vertical fluid column determines the pressure.

```pycon
>>> head = rig.hydrostatic_pressure(10, 5000)
>>> rig.pressure_gradient(10), head
(0.52, 2600.0)
>>> rig.equivalent_mud_weight(head + 260, 5000), rig.ecd(10, 5000, 260)
(11.0, 11.0)
>>> si_head = rig.hydrostatic_pressure(rig.to_si(10, "ppg"), 1524, units="si")
>>> round(si_head, 2), round(rig.from_si(si_head, "psi"), 2)
(17908.46, 2597.4)

```

At standard gravity the exact field coefficient is 12/231 from the inch
and U.S. gallon definitions. The rounded field coefficient 0.052 gives a
pressure 0.100% higher, or 2.60 psi higher here. The SI calculation uses
9.80665 m/s². Unit conversion itself uses the shared registry.

## Motor and slide

Assume 0.25 rev/U.S. gal. At 60 rotary rpm the bit speed is 60 + 396.575 ×
0.25 rpm. Stopping surface rotation removes 60 rpm. For the example curve
(0 psi, 0 ft·lbf), (200 psi, 1,000 ft·lbf), (400 psi, 1,800 ft·lbf),
300 psi is halfway along the second interval. The interpolated torque is
1,000 + 0.5 × 800 = 1,400 ft·lbf. Pressure outside the table is rejected.

```pycon
>>> round(rig.bit_rpm(60, pump.flow_rate, 0.25), 2), round(rig.bit_rpm(0, pump.flow_rate, 0.25), 2)
(159.14, 99.14)
>>> rig.motor_torque(300, rig.EXAMPLE_TORQUE_TABLE_PSI_FT_LBF)
1400.0

```

At 6,000 ft measured depth the well heads east at 30° inclination. Assume
6°/100 ft motor yield and target 36° at the same azimuth. The 6° build
requires 100 ft at high side (0° toolface). The arc radius R is 3,000/π ft.
The vertical gain is R(sin 36° − sin 30°), the eastward gain is
R(cos 30° − cos 36°) and the northward gain is zero. Horizontal offsets
start at the current station.

```pycon
>>> start = rig.SurveyStation(6000, 30, 90, tvd=5000)
>>> slide = rig.inverse_slide(start, 36, 90, motor_yield=6)
>>> round(slide.length, 2), round(slide.toolface_deg, 2)
(100.0, 0.0)
>>> end = rig.project_slide(start, 6, slide.toolface_deg, slide.length)
>>> round(end.md, 2), round(end.inclination_deg, 2), round(end.azimuth_deg, 2)
(6100.0, 36.0, 90.0)
>>> round(end.tvd, 2), round(end.north, 2), round(end.east, 2)
(5083.83, 0.0, 54.44)

```

## Method references

- *Fluid Facts Engineering Handbook*, chapter 5, equations 5-8 through 5-14,
  for pump delivery, volumes and circulation. The example uses circular areas
  with the [NIST unit definitions](https://www.nist.gov/pml/special-publication-811/nist-guide-si-appendix-b-conversion-factors/nist-guide-si-appendix-b8).
- Bourgoyne et al., *Applied Drilling Engineering*, chapter 4, for hydrostatics
  and circulating pressure.
- *Navi-Drill Motor Handbook*, 13th edition, Technical Basics and pp. 5-2 to
  5-3, for displacement motor speed and torque relationships. The example
  table contains illustrative values only.
- Sawaryn and Thorogood, [A Compendium of Directional Calculations Based on
  the Minimum Curvature Method](https://doi.org/10.2118/84246-PA), for the
  single-arc survey and toolface geometry.
