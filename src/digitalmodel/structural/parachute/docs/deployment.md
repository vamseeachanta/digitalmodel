# Parachute frame opening loads

**The assumed frame exceeds the yield limit at both speeds.** The rail bends
reach a von Mises stress envelope of 218,520 psi at 200 mph and 341,437 psi
at 250 mph with one canopy, against 63,000 psi. These linear elastic demands
flag exceedances. They cannot predict redistribution after yield or establish
the capacity of installed hardware.

| Speed and trial canopy | Steady lbf | Opening lbf | Yield ratio | Intensity ratio | Rail bolts | Underbody bolts | Pin bending |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 200 mph, one 12 ft | 16,199 | 24,298 | 3.47 | 5.94 | 2.71 | 0.42 | 13.75 |
| 250 mph, one 12 ft | 25,311 | 37,966 | 5.42 | 9.29 | 4.23 | 0.66 | 21.48 |
| 250 mph, two 10 ft | 35,154 | 52,731 | 7.53 | 12.90 | 5.88 | 0.92 | 29.84 |

Table 1. Maximum ratios for selected modes. The limit is 1.0 for each mode.
The underbody bolts alone meet their combined stress limit. The corresponding
weld ratios are 1.58, 2.47 and 3.44, so all three underbody connection checks fail.

The [sizing chart implementation](../stroud_sizing.py) switches to dual
canopies at 200 mph under the 2026 NHRA Heritage Series rulebook (p. 78).
Both single-canopy cases are speed comparisons only.
The dual case is a hypothetical simultaneous resultant. The single-canopy
mount excludes dual use. Neither case qualifies a 250 mph installation.

## Run and inspect

From the repository root with NumPy and PyYAML available, run the following
command for the complete calculation in JSON.

```sh
PYTHONPATH=src python3 -m digitalmodel.structural.parachute.deployment
```

The Python API allows replacement of trial dimensions and limits. For example,
the following sensitivity changes the wall thickness and pin span.

```python
from digitalmodel.structural.parachute.deployment import DeploymentInputs, assess_deployment
from digitalmodel.structural.parachute.deployment_checks import Hardware

report = assess_deployment(DeploymentInputs(tube_wall_in=0.125), Hardware(pin_span_in=1.9))
for case in report["cases"]:
    print(case["speed_mph"], case["config"], case["opening_lbf"])
    print(case["members"][case["governing_member"]])
    print(case["connections"][case["governing_connection"]])
```

Each check gives demand and limit in psi, their ratio and the result at full
precision. Member and connection summaries take the maximum ratio. Either
side of a symmetric pair can govern within floating-point roundoff.

## Load path and reactions

The [drag example](../../../../../examples/reporting/parachute-drag-chute-assessment-wrk-1362.yaml)
supplies the trial inputs. At each speed the
[NASA drag equation](https://www1.grc.nasa.gov/beginners-guide-to-aeronautics/drag-equation/)
gives steady force per canopy as `ρ V² Cd π D² / 8`. Use ρ = 0.002378 slug/ft³,
V in ft/s (mph × 22/15), Cd = 1.4 and D in ft. The assumed opening factor
Cx = 1.5 multiplies steady drag once at the deployment speed. Only canopy
pull enters the frame. Dividing by the assumed 3,600 lbf vehicle weight
gives the instantaneous chute contribution to deceleration in g.

1. The tether pulls the bracket at N1 rearward along global −Y. The arm
   carries tension through the cross pin at N2 to the spine and weld at N0.
   The collinear bracket load preserves the coupler reaction and loads the arm.
2. The spine, V-struts and transverse bar transfer axial force, shear,
   bending and torsion to the rail plates at N7 and N10.
3. The lower crossbar and its returns transfer the remaining longitudinal
   force and balancing vertical forces to N12 and N14.

| Case | N7 right rail | N10 left rail | N12 right underbody | N14 left underbody |
| --- | --- | --- | --- | --- |
| 200 single | 3066, 10588, 968 | −3066, 10588, 968 | 4113, 1561, −968 | −4113, 1561, −968 |
| 250 single | 4790, 16544, 1513 | −4790, 16544, 1513 | 6427, 2439, −1513 | −6427, 2439, −1513 |
| 250 dual | 6653, 22977, 2102 | −6653, 22977, 2102 | 8926, 3388, −2102 | −8926, 3388, −2102 |

Table 2. Global reactions on the frame in lbf, rounded in X, Y, Z order
(right, forward, up). The JSON includes all three reaction moments in lbf in.
Only the Y components sum to the opening pull.

The [3D geometry](../frame_geometry_3d.py) supplies the 16 members. The
calculation assumes 1.750 in OD, 0.120 in wall, normalized 4130 steel, rigid
joints, straight chords through bends and six restrained degrees of freedom
at each mount. Two Euler–Bernoulli bending planes share one axial stiffness.
Torsional stiffness is GJ/L with J = 2I. End actions act on each member in
local axes. Local x runs from start to end, y follows global Z crossed with
local x, and z completes the right-handed system. Tension gives negative
start and positive end axial actions.

## Stress and connection criteria

The [structural method, sections 2–5](../../../../../docs/domains/structural/parachute/structural-analysis-method.md)
and [material assumptions](../../../../../docs/domains/structural/parachute/material-properties-4130.md)
give the starting equations. The following limits are screening assumptions.

- At each end, use resultant bending M and transverse shear V. Combine
  `σ = |N|/A + Mr/I` with `τ = 2V/A + |T|r/J`, where r is the outer radius.
  This envelope can combine peak components from different points on the
  circumference. Compare `√(σ² + 3τ²)` with both yield and 0.6 times yield.
- The ASME stress intensity definition in
  [NSTX Structural Design Criteria §2.3.2](https://nstx.pppl.gov/nstx/Engineering/NSTX_Eng_Site/Technical/General/NSTX_CRIT-0001-01a.pdf#page=11)
  gives the largest principal stress difference, here `√(σ² + 4τ²)`.
  The separate 37,800 psi comparison limit is a project assumption.
  No ASME code case or allowable for this vehicle frame has been established.
- N1 and N2 use a trial 0.500 in pin in double shear. A central load F on
  a 2 in simple span L gives bending moment FL/4. Shear and bending limits
  are 54,000 and 72,000 psi. At N4 two transverse fasteners share the spine
  load, with demand bounded by `F/2 + M/s` on each at spacing s = 2 in.
  Bearing uses a 0.250 in plate and 37,800 psi, limited at N2 to the smaller
  of the plate thickness and two tube walls.
- Each other joint uses a full circular weld per incident tube. A trial
  0.120 in fillet leg gives a throat of 0.707 times the leg. The normal
  and shear envelopes include bending and twist of the thin ring. Their
  resultant traction limit is 21,000 psi.
- Each mounting plate also has a trial three-by-two grid of six M8 bolts on
  2 in centres, with local plate axes X,Z at the rails and X,Y underneath.
  [NASA RP-1228, pp. 17–19](https://ntrs.nasa.gov/api/citations/19900009424/downloads/19900009424.pdf#page=21)
  describes elastic fastener group distribution. Add direct shear and the
  in-plane moment contribution vectorially at each bolt. Include direct
  normal force and overturning about both axes, counting compression by
  magnitude. Compare von Mises stress on the
  [36.6 mm² threaded area](https://www.rocksideltd.co.uk/PDFS/24-GRADE%2010.9%20BOLT%20%26%20NUT%20%28ISO%29.pdf)
  to 72,200 psi (approximately 60% of the trial class 10.9 proof stress of 830 MPa).
  Check plate bearing separately using the largest bolt shear.

Installed adequacy remains unverified. It requires measured sections, actual
support and fastener layouts, weld geometry, material certificates and a
qualified opening load or tether force history. The model omits inflation
timing, line dynamics, off-axis loads, local bend effects, buckling, prying,
tear-out and thread pullout. Equilibrium and cantilever tests verify the
calculation mechanics only.
