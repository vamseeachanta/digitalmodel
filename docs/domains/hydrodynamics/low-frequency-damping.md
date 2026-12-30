# Low-frequency damping of moored ships and barges

Damping rises as keel clearance falls, but no single percentage fits a berth. For the synthetic ship at 10 m draft, waves radiated in sway give 0.9% of critical damping at a clearance of 200% of draft and 6.1% at 5%. Loading a ship in the same water depth lowers the clearance and also adds mass, so its percentage may hardly change. Mooring stiffness and a nearby bank matter as much as clearance. These are screening values: no measured damping has been compared with them.

Reference study, revision 1, 21 December 2026, [issue #5003](https://github.com/vamseeachanta/digitalmodel/issues/5003).

## What the codes and papers say

The clauses were read in held copies on 21 December 2026 and are paraphrased. None gives a percentage of critical damping for a ship at a berth.

| Source | Where | What it says | Number given |
| --- | --- | --- | --- |
| API RP 2SK (2005) | 5.1.5, p. 18-19; I.7.6, p. 158; 5.6 step 6, p. 21-22 | Names hull drag, wave drift, mooring and riser damping. Says the estimate is uncertain and that leaving parts out can overstate the motion. | None for a ship at a berth. A deepwater study gives 20 to 40% for a spar and about critical for a semisubmersible, with lines and risers. Yaw may be derived from sway. |
| ISO/DIS 19901-7 (2004) | 8.3.3, p. 21; equation (8) | Same four sources and the same warning on uncertainty. | None. Same yaw rule. |
| DNV-OS-E301 (2010) | Ch. 2 Sec. 1 C612, p. 31-32 | Same sources plus thrusters. Requires the effect of current to be considered and recommends comparison with model tests. | None. |
| DNV-RP-F205 (2010) | 5.2.3, p. 21-22 | Treats radiated waves as negligible for most slow-drift cases, which are deepwater cases. Bases hull drag on decay tests. | None in the text; Figure 5-1 is for one FPSO. |
| Journee and Massie, Offshore Hydromechanics (2001) | 10.4.4, p. 10-25 | Reports that some papers use a fixed share for slow surge on a soft spring. | About 5% of critical, surge only, no source test given. |
| OCIMF MEG4 (2018); PIANC WG 153B (2022) | Not checked for damping | Not established in this study. | Not established. |

Table 1. Guidance on low-frequency damping.

Two open papers were also read. [Kilner (1960)](https://icce-ojs-tamu.tdl.org/icce/article/download/2199/1893/0) measured sway added mass of 2.1 to 4.0 times the ship mass as clearance fell from 78 to 20% of draft, and 0.08 to 0.11 in surge. [HR Wallingford SR 232 (1990)](https://eprints.hrwallingford.com/260/1/SR232.pdf) shows that a solid quay a few metres away changes both added mass and damping sharply near one resonant period, and that friction under the keel then matters.

## Method

Critical damping is 2 (M + Ma) w, with w = 2 pi / T and T the natural period of the ship on its mooring. A percentage has no meaning unless mass, added mass and period are stated with it.

- Hull drag: B = 8 / (3 pi) x 0.5 rho Cd L T w a for sway amplitude a, which gives a share of 2 / (3 pi) x Cd a / (Cb B (1 + Ma/M)). With a current along the hull, the cross-flow force is averaged over the cycle.
- Radiated waves, ship: the hull is a thin barrier in shallow water that passes flow only under the keel. Long waves spread from it in plan. The clearance enters through the length of the channel under the keel and its end losses in potential flow.
- Radiated waves, barge: the cross section is solved with a free surface by finite differences, because the period is too short for the long-wave method.
- Surge: two equal and opposite long-wave sources at bow and stern, B = rho w (B T)^2 [1 - J0(kL)] / (2 h). Fine ends give less.

## Effect of keel clearance

![Figure 1. Sway damping from radiated waves. Table 2 is the table view.](figures/low-frequency-damping.svg)

Figure 1. Sway damping from radiated waves. Table 2 is the table view.

| Draft (m) | Depth (m) | Clearance / draft | Added mass / mass | Period (s) | Wave damping (kN s/m) | Waves (% critical) | Drag, 1 m sway, Cd 1 (% critical) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 5 | 5.25 | 0.05 | 4.48 | 69.2 | 6,739 | 30.6 | 0.2 |
| 5 | 5.50 | 0.10 | 3.82 | 64.9 | 5,354 | 25.9 | 0.2 |
| 5 | 6.00 | 0.20 | 2.93 | 58.6 | 3,778 | 20.3 | 0.2 |
| 5 | 7.50 | 0.50 | 1.73 | 48.8 | 1,908 | 12.3 | 0.3 |
| 5 | 10.00 | 1.00 | 1.06 | 42.4 | 947 | 7.0 | 0.4 |
| 5 | 15.00 | 2.00 | 0.65 | 38.0 | 398 | 3.3 | 0.5 |
| 10 | 10.50 | 0.05 | 4.50 | 98.0 | 1,910 | 6.1 | 0.2 |
| 10 | 11.00 | 0.10 | 3.74 | 91.0 | 1,631 | 5.6 | 0.2 |
| 10 | 12.00 | 0.20 | 2.82 | 81.8 | 1,252 | 4.8 | 0.2 |
| 10 | 15.00 | 0.50 | 1.70 | 68.7 | 701 | 3.2 | 0.3 |
| 10 | 20.00 | 1.00 | 1.11 | 60.7 | 365 | 1.9 | 0.4 |
| 10 | 30.00 | 2.00 | 0.77 | 55.6 | 155 | 0.9 | 0.5 |

Table 2. Hull 180 x 30 m, block coefficient 0.80, mooring stiffness 1,000 kN/m, open water. [Full table](low-frequency-damping.csv). At 10 m draft the damping coefficient grows 12.3 times from a clearance of 200% to 5% of draft, while the share of critical goes from 0.9 to 6.1%.

## What else changes it

| Change | Period (s) | Waves (% critical) | Drag (% critical) |
| --- | --- | --- | --- |
| Reference: 5 m draft, clearance equal to draft | 42.4 | 7.0 | 0.4 |
| Mooring half as stiff | 59.4 | 3.7 | 0.4 |
| Mooring twice as stiff | 29.9 | 13.0 | 0.4 |
| Beam 40 m instead of 30 m | 47.2 | 7.3 | 0.3 |
| Length 240 m instead of 180 m | 50.1 | 6.7 | 0.4 |
| Sway amplitude 3 m instead of 1 m | 42.4 | 7.0 | 1.3 |
| Drag coefficient 3 instead of 1 | 42.4 | 7.0 | 1.3 |
| Current 1 m/s along the hull | 42.4 | 7.0 | 3.4 |
| Vertical bank 30 m from the centreline | 45.1 | 1.8 | 0.4 |
| Vertical bank 100 m from the centreline | 43.0 | 12.8 | 0.4 |

Table 3. One change at a time from the reference. Halving or doubling the mooring stiffness moves the wave part from 7.0% to 3.7 or 13.0%. A vertical bank 30 m away cuts it to 1.8%; one 100 m away raises it to 12.8%. A current of 1 m/s along the hull raises the drag part from 0.4 to 3.4%.

A ship held off the berth by its lines is on a softer spring than one bearing on fenders. The same hull and water therefore give a lower share in the first state than in the second.

## Surge and yaw

| Draft (m) | Clearance / draft | Period (s) | Surge (% critical) | Yaw (% critical) |
| --- | --- | --- | --- | --- |
| 5 | 1.00 | 30 | 3.3 | 3.3 |
| 5 | 1.00 | 60 | 1.7 | 0.2 |
| 5 | 1.00 | 100 | 0.7 | 0.0 |
| 10 | 0.20 | 30 | 5.4 | 5.1 |
| 10 | 0.20 | 60 | 2.5 | 0.3 |
| 10 | 0.20 | 100 | 1.0 | 0.0 |

Table 4. Radiated waves only, at a stated period. Surge uses an added mass of 0.10 M and blunt ends, so it is an upper estimate. Yaw uses a gyration radius of 0.25 L. Codes also allow yaw to be taken from sway as B L^2 / 12 about midships.

## Box barge on piles or spuds

| Depth (m) | Period (s) | Added mass / mass | Damping (kN s/m) | Waves (% critical) |
| --- | --- | --- | --- | --- |
| 3 | 2 | 0.02 | 604 | 4.5 |
| 3 | 3 | 0.05 | 591 | 6.4 |
| 3 | 4 | 0.07 | 535 | 7.6 |
| 3 | 6 | 0.12 | 471 | 9.7 |
| 6 | 2 | 0.02 | 622 | 4.7 |
| 6 | 3 | 0.07 | 634 | 6.8 |
| 6 | 4 | 0.12 | 502 | 6.8 |
| 6 | 6 | 0.17 | 348 | 6.8 |

Table 5. Barge 120 x 20 m, 1 m draft, block coefficient 0.85, side on, open water on both sides. Pile and soil damping are not included.

## Checks

| Depth (in) | Clearance / draft | Measured added mass / mass | This method, open water |
| --- | --- | --- | --- |
| 7.2 | 0.20 | 4.00 | 3.17 |
| 8.2 | 0.37 | 2.89 | 2.33 |
| 9.5 | 0.58 | 2.36 | 1.82 |
| 10.7 | 0.78 | 2.14 | 1.57 |

Table 6. Sway added mass against Kilner (1960), Table 1. The method is 19 to 27% low with the right trend. The model was in a 5 ft wide flume and the method assumes open water; side walls raise the added mass.

- Damping from the force on the hull agrees with the energy carried away by the waves to 0.1%, with and without a bank.
- The cross-section method reproduces the closed-form damping of a full-depth piston within 1%.
- In deep water it agrees with the source-panel solver in `section_radiation_2d.py` within 5% on added mass and damping, for three sections.
- At long periods the two sway methods agree within 10%.
- A hull with no flow under it recovers the added mass of a flat plate, rho pi (L/2)^2 h, within 2%.
- These check the arithmetic and the added mass. No measured damping has been compared.

## Limits

- Friction and flow separation under the keel are not included. They add damping, most at small clearance.
- Constant depth. Slopes, slipways and other hulls alongside are not modelled. A solid quay close to the hull is outside the method.
- Fender, rope, pile and soil energy losses are not included.
- Drag coefficients in shallow water are inputs. Values against clearance are not established here.
- Do not add hull drag to a model that already applies current drag to the moving hull.

## How a project uses this

Keep the project's hull, depth, mooring stiffness and results in the project, and cite this page and the module version. Give the solver a coefficient in N s/m, and report the mass, added mass and period behind any percentage.

```sh
python -m digitalmodel.hydrodynamics.low_frequency_damping_report --input examples/hydrodynamics/berth-damping.json
python -m digitalmodel.hydrodynamics.low_frequency_damping_report --write
```

## Continual improvement

- Read DTIC report ADA362378, navy tests of sway damping in shallow water. A search summary reports data against draft and depth. The site refused an automated request. The report itself is unread.
- Read van Oortmerssen (1976) and Wichers (1988) for tanker tests, and compare damping, not only added mass.
- Add friction under the keel, as SR 232 does for a ship at a quay.
- Check MEG4 and PIANC WG 153B for any damping guidance.
- Compare one berth with a diffraction solver that includes the bed slope.
