# Monopile hanging from a jack-up: coupled periods during lowering

For a generic 2,500 t monopile on a four-legged jack-up in 40 m of water, the pile and the
jack-up drive each other most while the pile tip is in the first 7 m of water. Their periods
are then about 6 s each, inside the wave band. Below about 10 m the swing period of the pile
lengthens and the two separate. At the seabed the pile period falls from 17 s to about 6 s in
0.3 m of soil, and keeps falling as the pile goes in.

The result depends on the sway period of the jack-up, which is assumed here. Use it to see
what matters, not to set limits for an operation.

![Periods, coupling and forces against tip depth](hanging-monopile/sweep.png)

| Tip depth (m) | In soil (m) | Pile alone (s) | Coupled 1 (s) | Coupled 2 (s) | Coupling | Gripper, Tp 6 s (MN) | Gripper, Tp 8 s (MN) | Gripper, Tp 10 s (MN) | Base shear, Tp 6 s (MN) | Base shear, Tp 8 s (MN) | Base shear, Tp 10 s (MN) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| 0 | 0 | 6.0 | 6.7 | 5.3 | 0.76 | 0.2 | 0.1 | 0.1 | 1.2 | 0.9 | 0.7 |
| 5 | 0 | 6.3 | 6.8 | 5.7 | 0.66 | 0.8 | 0.6 | 0.5 | 2.9 | 1.7 | 1.4 |
| 10 | 0 | 6.8 | 6.9 | 6.3 | 0.14 | 1.2 | 1.3 | 1.0 | 4.7 | 3.3 | 2.5 |
| 15 | 0 | 7.6 | 7.7 | 6.5 | 0.04 | 0.9 | 2.6 | 1.8 | 2.6 | 3.5 | 2.6 |
| 20 | 0 | 8.8 | 9.0 | 6.4 | 0.06 | 0.6 | 2.5 | 3.4 | 1.5 | 2.9 | 4.0 |
| 30 | 0 | 12.4 | 12.6 | 6.3 | 0.02 | 0.3 | 0.6 | 2.2 | 0.9 | 0.7 | 2.0 |
| 40 | 0 | 17.3 | 17.6 | 6.2 | 0.01 | 0.4 | 0.3 | 0.5 | 1.0 | 0.7 | 0.6 |
| 40.3 | 0.3 | 6.4 | 6.8 | 5.9 | 0.61 | 1.2 | 1.8 | 1.4 | 5.7 | 5.2 | 3.8 |
| 41 | 1 | 3.2 | 6.3 | 3.1 | 0.08 | 0.7 | 0.9 | 0.8 | 2.6 | 2.3 | 1.9 |
| 45 | 5 | 2.3 | 6.3 | 2.1 | 0.36 | 0.7 | 0.8 | 0.7 | 2.4 | 2.1 | 1.8 |
| 50 | 10 | 2.2 | 6.2 | 2.0 | 0.33 | 0.7 | 0.8 | 0.7 | 2.5 | 2.1 | 1.8 |
| 60 | 20 | 1.8 | 5.1 | 1.7 | 0.16 | 0.6 | 0.5 | 0.4 | 0.9 | 0.8 | 0.8 |
| 75 | 35 | 1.0 | 4.3 | 1.0 | 0.02 | 0.8 | 0.5 | 0.3 | 0.9 | 0.6 | 0.5 |

The jack-up alone sways at 5.8 s. Forces are significant single amplitudes (twice the
standard deviation) in a JONSWAP sea with Hs 1.5 m and peak factor 3.3. They assume that the
pile stays at that depth. Near the seabed it does not: the peak at 40.3 m lasts for seconds
during a lowering.

Coupling is twice the smaller share of hull motion in the two slowest modes. It is 0 when only
one of them moves the hull and 1 when both move it equally.

## What drives the result

| Case | Jack-up alone (s) | Strongest coupling | At tip depth (m) |
| --- | --- | --- | --- |
| Base case | 5.8 | 0.76 | 0 |
| Leg stiffness x 0.6 | 7.4 | 0.71 | 18 |
| Leg stiffness x 2 | 4.4 | 0.12 | 0 |
| Gripper 1e7 N/m | 5.8 | 0.71 | 0 |
| Gripper 1e8 N/m | 5.8 | 0.78 | 0 |
| Crane tip 20% higher | 5.8 | 0.20 | 0 |
| Pile 20% heavier | 5.8 | 0.76 | 0 |

Coupling is strong where the swing period of the pile meets the sway period of the jack-up. A
softer jack-up moves that point deeper, where the wave load on the pile is larger. The gripper
stiffness hardly matters while the pile hangs. The crane height does, because it sets the
pendulum stiffness.

In the longer seas, the largest gripper force does not come from the coupling. It comes later,
when the swing period passes the peak period of the sea: 17 m deep for a Tp of 8 s, and 23 m
for 10 s.

## Lowering in time

![Lowering in an irregular sea](hanging-monopile/lowering.png)

Lowered at 0.05 m/s in a sea with Tp 8 s, the pile has a natural period within 15% of Tp for
about 250 s of the 1,280 s run. The largest gripper force in eight seeds is between 2.1 and
4.0 MN, with the tip 13 to 22 m deep. Slower lowering means longer near resonance.

![Force per metre of wave amplitude](hanging-monopile/rao.png)

## Method

The model is planar and linear, with three freedoms: hull sway, pile sway and pile rotation.

- **Pile.** A rigid uniform tube. The water inside moves with it, and the added mass outside is
  that of a full cylinder.
- **Hoist wire.** A pendulum spring, hook load over wire length, from the pile top to the crane tip.
- **Gripper.** A linear spring between hull and pile, with no gap.
- **Jack-up.** One mass on legs that are fixed at the hull and held by a rotational spring at
  the spudcan. The hull weight reduces the leg stiffness. The hull does not rotate.
- **Soil.** Lateral springs that stiffen with depth. Shaft friction takes over the pile weight
  with the square of penetration, until the hook is slack at 10 m.
- **Waves.** MacCamy-Fuchs diffraction on the pile and Morison inertia on the legs, with the
  phase between legs.
- **Damping.** 5% of critical in every coupled mode.

The code is in `src/digitalmodel/marine_ops/installation/`: `hanging_monopile.py` (model),
`hanging_monopile_checks.py`, `hanging_monopile_lowering.py` and `hanging_monopile_report.py`.
The [example](../../../examples/workflows/hanging-monopile/README.md) gives the inputs and how
to run it.

## Checks

The runner repeats these checks and fails if one is outside its limit.

| Check | Largest difference | Limit |
| --- | --- | --- |
| Beam finite element model, pile 30 times stiffer, two slowest modes | 0.1% to 20 m in soil, 0.8% at 35 m | 1% |
| Beam finite element model, real pile, to 20 m in soil | 1.5% | 2% |
| Beam finite element model, real pile, at 35 m in soil | 7% slowest mode, 15% second | 20% |
| Hand formula, jack-up alone | 1.0% | 2% |
| Hand formula, pile swinging in a rigid gripper | below 0.01% | 1% |
| Published swing period, 0 to 50 m draft (Burghgraef 2024, Figure 29) | 0.15% | 2% |
| Published coupled jack-up mode, 0 to 50 m draft (same, Figure 25) | 6% | 10% |

The beam model is a separate calculation. It has its own matrices, pile axial force and leg
bending, and shares only the inputs. At full penetration the pile bends enough to matter, so
the rigid pile gives periods that are too short there. Use the beam model for a pile more than
about two diameters into the soil.

The published curves were read from plots, to about 0.05 s and 0.02 s. The tests also compare
the time-domain run with the spectrum at a fixed depth (within 8%), and the base shear with
horizontal equilibrium of the whole system.

### Hand calculation

For the pile at 20 m draft in a rigid gripper, with the hull held still:

- Length above the gripper: 110 - 20 - 18 = 72 m. Below: 38 m. Wire: 150 - 90 = 60 m.
- Weight 24.53 MN, buoyancy of the steel 0.58 MN, hook load 23.94 MN.
- Stiffness: 23.94 x (72 + 72^2 / 60) - 24.53 x (72^2 - 38^2) / 220 - 0.58 x 28 = 3,359 MN m/rad.
- Inertia of the steel: 2.5 x (110^2 / 12 + 17^2) = 3,243 thousand t m2.
- Water, inside and outside: 0.1919 x (38^3 - 18^3) / 3 = 3,136 thousand t m2.
- Period: 2 pi x sqrt((3,243 + 3,136) / 3,359) = 8.66 s. The model gives 8.66 s.

### Trend against published work

- **In the water.** Burghgraef (2024) finds that the swing period stays near 8.4 s for the first
  10 m of draft and then grows to about 21 s at 50 m. The jack-up mode rises by about 1 s to a
  peak near 20 m and then falls. This model gives both shapes, with the jack-up peak 6% lower.
  That source uses a full three-dimensional jack-up and does not state its gripper stiffness.
  A value of 3e7 N/m is used here.
- **In the soil.** Li (2016) reports that natural periods fall as penetration grows, as here. For
  a jack-up, the same author reports that the gripper force changes little with penetration
  from 2 to 10 m. This model agrees, within 6%. That source also finds a smaller force for
  longer waves. This model does not show that, because its jack-up sways near 6 s. That source
  treats the jack-up as fixed.
- **"Penetration".** The public description of this effect says that the pile period lengthens
  after the first 10 m of penetration. The model agrees for depth in the water. In soil the
  period shortens.

OrcaFlex was not run. The beam model is the independent tool here.

## Limits

- One direction only. No hull roll, yaw or crane flexibility.
- No gripper gap, wave drag, current, second-order load or vortex shedding.
- Linear soil with no tip shear, plug or cyclic softening. The soil values are assumed.
- Added mass does not change with wave period. In the published case, that change shortens the
  swing period by up to about 4%.
- The sway period of the jack-up is assumed. Replace it with a measured or site-specific period
  before drawing any conclusion about a real unit.

## Sources

- J.S. Burghgraef (2024), *The dynamic behavior of a monopile during the lowering phase through
  the splash zone utilizing a jack-up vessel*, MSc thesis, TU Delft.
  <https://resolver.tudelft.nl/uuid:83620b89-29d7-4548-b72b-7ab7031e7ed1>. Inputs from Tables 1,
  3, 8 and 20; stiffness from Equation 156; curves read from Figures 25 and 29.
- L. Li (2016), *Dynamic Analysis of the Installation of Monopiles for Offshore Wind Turbines*,
  PhD thesis 2016:139, NTNU. Section 3.4, and Paper 6, sections 4.1.2 and 4.2. The stiffness of a
  gripper cylinder is given there as about 1e7 to 1e8 N/m, with 3e7 N/m used.
- R.C. MacCamy and R.A. Fuchs (1954), *Wave Forces on Piles: A Diffraction Theory*, Beach Erosion
  Board Technical Memorandum 69.
