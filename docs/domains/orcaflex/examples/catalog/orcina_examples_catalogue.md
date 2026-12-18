# Orcina OrcaFlex Examples: Catalogue and Gap Review

**Of Orcina's 51 published examples, this repository holds 47 in converted form. Four are not: K05 is new, L06 and Z09 are missing, and L07 is held but not converted. One converted example, K06, has since been rebuilt with a better method.** The most useful techniques to take from them are full-QTF drift loads (L07), the QTF convergence procedure (L06) and 6x6 matrix constraints (K06).

Site read on 2026-12-18: all 14 category pages at <https://www.orcina.com/resources/examples/>, and the published PDF descriptions. K05, K06, L06 and L07 were read in full; the others were checked for model content, versions and licence wording.

## What changed on the site since 2026-06-10

| Date | Change |
|---|---|
| 2026-09-10 | K06 rebuilt: rigid modules of 6D buoys, joined by constraints with 6x6 stiffness and damping matrices |
| 2026-12-14 | OrcaFlex 12.0 released. K05 (22MW rotor) published. All other examples and their PDFs re-issued the same day |
| 2026-12-17 | K02 re-issued again |

The re-issue date alone does not show whether a model changed: Orcina's news describes a model change only for K06. The converted copies held here were written by OrcaFlex 11.5e and 11.6b.

## Licence

Orcina publishes no licence for the example files. This was checked by searching the example pages, the 51 PDF descriptions, the main website pages, and the contents list and introduction of the online help.

- The help says "Copyright Orcina Ltd. 1987-2026. All rights reserved."
- The site's robots.txt asks automated clients not to fetch the example zip files.

So redistribution is not clearly allowed, and these rules apply:

- Do not add Orcina's model files, scripts, meshes or PDFs to this public repository.
- Keep them in the private repository `digitalmodel-data`, under `data/orcina-examples/<code>/<site date>/`. The full set is about 1.35 GB zipped, so store only what is needed, starting with the list under "Files to fetch and convert".
- Publish only this catalogue, original notes and generic models.

Orcina's GitHub tools are different: `turbine-controllers`, `bts-header-parser` and `orcfxapi-migrate` at <https://github.com/Orcina-Ltd> are under the MIT licence.

**Open point.** This repository already holds converted copies of Orcina models, and a few originals, under `raw/`, `yml/`, `modular/` and `../library/`. They predate this review, and this review neither adds nor removes any. The owner needs to decide whether to ask Orcina for permission or move them to private storage.

## Techniques to adopt, ranked

Ranked by how widely each would improve the models built with this repository. The first four come from new, changed or missing examples. The next two come from held examples whose method the code does not use.

| Rank | Technique | From | Improves | What is lacking today | Issue |
|---|---|---|---|---|---|
| 1 | Full-QTF slow drift, with drift damping, manoeuvring load and a chosen dividing period | L07 | Moorings, diffraction, floating wind | All held models use Newman's approximation; the typed generator has no drift settings | #4817 |
| 2 | QTF free-surface inputs and a stepwise convergence study | L06 | Diffraction, TLPs | The OrcaWave inputs stop at the panelled zone | #4818 |
| 3 | 6x6 matrix constraints between rigid bodies, solved without a perturbation factor | K06 | Lifting, installation, renewables | The typed constraint has no matrix data | #4819 |
| 4 | Beam-model blades built from windIO, with separate structural and aerodynamic resolution | K05 | Renewables | Built: [IEA 15 MW rotor](../modular/typed/iea15_beam_rotor/README.md). Not yet loaded with a 12.0 licence | #4820 |
| 5 | Load-offset curves from a grid of vessel positions | C10 | Moorings | Only the drilling riser code sweeps offsets in OrcaFlex | #4822 |
| 6 | Automated lay table between the near and far limits | E08 | Installation | No lay table or limit search | #4823 |
| 7 | Vessel motion from a recorded time history | Z09 | Installation, lifting, risers | Little: the drilling riser model builder already does this | none |

One migration task sits beside these. OrcaFlex 12.0 cannot open turbine text files saved by earlier versions, so the six turbine examples must be saved as binary files in 11.6 first (#4821).

Two held techniques are covered by existing work: breakout resistance for pipeline buckling and walking (M01, #4662) and fenders (C09, #2434).

### OrcaFlex 12.0 features without an example yet

These are in the 12.0 release notes and worth watching for in later examples:

- Pipe-soil resistance over repeated cycles, with separate left and right profiles, and horizontal resistance from pipeline cover: pipelines and riser touchdown zones.
- Diffraction data with forward speed: towing and transit.
- Viscous wave drift on semi-submersible columns to DNV-OS-E301: semi moorings and floating wind.
- Aerodynamic drag on Morison elements: floating wind and topsides.
- Wave scatter conversion by simulation: riser and mooring fatigue in broad-banded seas.
- A machine-readable schema of every data name: checking generated YAML.
- The line type wizard no longer offers rope, hose or umbilical types, so those need sourced data.

## Files to fetch and convert

Conversion to YAML needs an OrcaFlex licence, so it waits for a desktop session.

| Order | Example | What to do | OrcaFlex version |
|---|---|---|---|
| 1 | K01, K02, K03, L02, L04, L05 | Open the held YAML and save it as binary data (#4821) | 11.6, while it is installed |
| 2 | L07 | Export the held June `.sim` (#691) | The June file predates 12.0 |
| 3 | K06 | Fetch the reworked version and export it | Not stated; the matrix method needs at least 11.6 |
| 4 | L06 | Fetch; OrcaWave files, some already YAML | Not stated; its spring-damper option needs 11.5 |
| 5 | K05 | Fetch and export | 12.0 only |
| 6 | Z09 | Fetch and export; lowest value | Not stated |

## Catalogue

Status: **converted** means the OrcaFlex model is held as YAML; **held** means only the original files are held; **missing** means no usable model is held; **new** means first published since 2026-06-10.

### A: Production risers

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| A01 | Catenary and wave systems | Four flexible riser shapes: catenary, lazy, steep and pliant wave | Reynolds-dependent drag, bend stiffeners, buoyancy modules, tethers and clamps | 2026-12-14 | converted |
| A02 | Midwater arch systems | Lazy, steep and pliant S risers over a midwater arch | Arch buoys, line supports as gutters, line and shape contact, bridles | 2026-12-14 | converted |
| A03 | Jumper to high tower | Flexible jumpers from a spread-moored FPSO to a riser tower | Bellmouths, several wave trains, slug flow, line contact | 2026-12-14 | converted |
| A04 | Disconnecting turret system | Turret that disconnects from its vessel and sinks clear | Releasing the constraint that holds the turret, elastic contact shapes | 2026-12-14 | converted |
| A05 | Steel catenary riser systems | Steel catenary and lazy-wave risers on semi, spar and FPSO | Stress joints, flex joints, strakes, coatings, API RP 2RD check | 2026-12-14 | converted |
| A06 | SHEAR7 interface | Fatigue from vortex shedding through the SHEAR7 link | SHEAR7 export and drag amplification import | 2026-12-14 | converted |

### B: Drilling risers

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| B01 | Drilling riser | Tensioned drilling riser with the drill string inside | Pipe-in-pipe contact, tensioner links and winches, constraints | 2026-12-14 | converted |
| B06 | Running BOP | Lowering a BOP on guide wires | Winches, guide-wire contact, irregular waves | 2026-12-14 | converted |

### C: Moorings

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| C03 | Turret moored FPSO | Turret-moored FPSO free to weathervane | Constraint as the turret bearing, Newman drift loads | 2026-12-14 | converted |
| C05 | Single point mooring | Vessel on a three-leg single-point mooring, one-hour sea | 3D buoy node, irregular waves, offset and line loads | 2026-12-14 | converted |
| C06 | CALM buoy | CALM buoy with tanker, hawser and floating hose | Spar buoy as one or many cylinder stacks, short-wave limit, coupled analysis | 2026-12-14 | converted |
| C07 | Metocean buoy in deep water | Metocean buoy on a long deepwater mooring | Spar buoy, clump weights, regular wave | 2026-12-14 | converted |
| C08 | Fish farm | Two linked fish farm cages | Net panels as equivalent lines, 3D and 6D buoys | 2026-12-14 | converted |
| C09 | Fenders | Vessel against quayside fenders | Constraint with non-linear stiffness and damping, buoy-to-shape contact | 2026-12-14 | converted |
| C10 | Multiple statics | Load-offset curves from a grid of vessel positions | Python-driven statics grid, Excel output | 2026-12-14 | converted; its Python script is not held |

### D: Riser installation

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| D02 | Pull in analysis | Pulling a laid line into a wellhead funnel | Prescribed starting shape along a route, winch pull-in, contact shapes | 2026-12-14 | converted |
| D03 | Lay on tower | Laying a riser over a subsea tower | Line payout, auxiliary winch, clamp placement | 2026-12-14 | converted |
| D04 | J-tube pull in | J-tube pull-in from a lay vessel | Line-in-line contact, supports as chute, statics position control | 2026-12-14 | converted |

### E: Pipelay and recovery

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| E01 | Simple rigid stinger | Rigid stinger, simple and explicit geometry | Pipelay supports, roller positions | 2026-12-14 | converted |
| E02 | Rigid hinged stinger | Hinged rigid stinger with a piggyback cable | Tensioners as winches, line contact to the cable, DNV-OS-F201 check | 2026-12-14 | converted |
| E03 | Detailed hinged stinger | Hinged stinger built from lines | Stinger frame loads, tensioner winch | 2026-12-14 | converted |
| E04 | Articulated stinger | Three-section articulated stinger | Pivoting roller boxes through constraints | 2026-12-14 | converted |
| E05 | Pipe davit lift | Lifting a pipe end from the seabed with davits | Several winches, seabed lift-off | 2026-12-14 | converted |
| E08 | Lay table automation | Lay table built by script | Limit search on anchor position, acceptance criteria, Excel output | 2026-12-14 | converted; its Python script is not held |

### F: Payload handling

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| F01 | Lowering hydrodynamics | Lowering through the splash zone: cone, manifold, trapped water | Slam data, structure split into many objects, trapped water | 2026-12-14 | converted |
| F02 | Passive compensation | Passive heave compensation of a lift | Constraint and link as the compensator | 2026-12-14 | converted |
| F03 | PID controlled active winch | Active heave compensation with a PID controller | Winch driven by a Python external function | 2026-12-14 | converted |
| F04 | Payload transfer | Moving a payload between two vessels | Crane motion through constraints, two calculated vessels | 2026-12-14 | converted |
| F06 | Spool piece manoeuvring | Lowering a spool piece | Pre-bent lines, slam on lines and buoys, line feeding | 2026-12-14 | converted |
| F07 | Suction anchor lowering | Lowering a suction anchor | Added mass change as water is trapped under the cap | 2026-12-14 | converted |

### G: Deployment

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| G04 | Anchor last deployment | Anchor-last deployment of an oceanographic mooring | Free fall after release, slack line | 2026-12-14 | converted |

### H: Offloading systems

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| H01 | Chinese lantern | Chinese lantern risers under a CALM buoy | Distributed buoyancy, bend stiffeners | 2026-12-14 | converted |
| H02 | Jacket to semisub | Cable hung between a jacket and a semi | Fixed jacket and moving semi both as vessels, irregular sea | 2026-12-14 | converted |
| H03 | Floating and stowed lines | Floating hose stowed against an FSU, then released | Timed release, hull contact | 2026-12-14 | converted |

### I: Towed systems

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| I01 | Streamer array | Seismic streamer array under tow | Wings, towed buoys, long lines | 2026-12-14 | converted |

### J: Defence

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| J01 | Deployment with sub | Submarine laying a sensor array | Towed line, staged release | 2026-12-14 | converted |

### K: Renewables

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| K01 | 5MW spar FOWT | 5 MW turbine on a spar | Turbine object, Python controller, user-defined results | 2026-12-14 | converted; see note 1 |
| K02 | 10MW fixed-bottom OWT | 10 MW turbine on a monopile | Soil springs in six directions, ROSCO controller, TurbSim wind | 2026-12-17 | converted; see note 1 |
| K03 | 15MW semi-sub FOWT | 15 MW turbine on the VolturnUS-S semi | ROSCO controller, OrcaWave diffraction data, nacelle as a 6D buoy | 2026-12-14 | converted; see note 1 |
| K05 | 22MW rotor | 22 MW turbine rotor on its own | 12.0 beam blades, windIO import by script, native ROSCO controller | 2026-12-14 | new; not held; needs OrcaFlex 12.0 |
| K06 | FPV array | 8 by 8 floating solar array | Rigid modules, double-sided constraints with 6x6 matrices, array built by script | 2026-12-14 | converted, but the pre-September version; see note 2 |

### L: Diffraction

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| L01 | Default vessel | Default vessel hydrodynamics in OrcaWave | First-order diffraction, mesh, control surface | 2026-12-14 | converted |
| L02 | OC4 Semi-sub | OC4 semi for floating wind | Diffraction with a large modelled superstructure, external stiffness | 2026-12-14 | converted; see note 1 |
| L03 | Semi-sub multibody analysis | Semi split into four floating bodies | Multibody diffraction, pontoons and braces as lines | 2026-12-14 | converted |
| L04 | Sectional bodies | Semi split into open sectional bodies | Sectional diffraction, multibody group, connection choices | 2026-12-14 | converted; see note 1 |
| L05 | Panel pressures | Panel pressures through Python | Pressure from OrcaWave results and in the time domain | 2026-12-14 | converted; see note 1 |
| L06 | Full QTF diffraction analysis | Full sum-frequency QTFs for a TLP | Free-surface zones, convergence study, restart runs | 2026-12-14 | missing; run script and QA summary only |
| L07 | Wave drift load analysis | Slow drift of a tanker at a CALM buoy in shallow water | Full difference-frequency QTFs, drift damping, dividing period | 2026-12-14 | held; original June zip on the data share, not converted (#691) |

### M: Pipelines

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| M01 | Pipeline lateral buckling & walking | Pipeline lateral buckling and walking | Breakout resistance profile, sleepers, tabular hot contents | 2026-12-14 | converted |

### Z: Miscellaneous

| Code | Example | What it models | Model features it shows | Site date | Status |
|---|---|---|---|---|---|
| Z02 | Line on line slide | Object sliding down a wire | Line contact as a slider, line clashing as a brake | 2026-12-14 | converted |
| Z09 | Vessel time history | Vessel moved by a recorded motion file | Primary and superimposed motion from time history text files | 2026-12-14 | missing; placeholder and the two motion text files only |

Note 1: contains a turbine, so OrcaFlex 12.0 cannot open the held YAML (#4821). Orcina says it intends to replace K01, K02, K03, L02, L04 and L05 with beam-model versions.

Note 2: the held copy joins its modules with the older coefficient method (#4819).

## Keeping this up to date

`python scripts/update_orcaflex_examples.py` compares the site with `../metadata/orcina_site_index.json` and lists new, changed and withdrawn examples. It downloads nothing unless asked. After updating the rows here, record the site with `--write-index`; a test checks that the two agree.
