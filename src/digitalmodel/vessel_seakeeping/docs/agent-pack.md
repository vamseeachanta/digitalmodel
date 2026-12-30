# Vessel seakeeping knowledge pack

Engineering calculations (EC) · source revision `a4f93b328` · screening

## 1. Purpose and scope

Determine whether the vessel meets the required operability, counting a sea
state as operable only when every requested motion meets its criterion in it.
When the available response amplitude operators (RAOs) leave a sea state
unresolved, report the range of possible operability before drawing a conclusion.

## 2. Inputs and outputs

| Public symbol | Inputs and result | Source |
| --- | --- | --- |
| `router` | RAOs, weighted sea states and criteria to operability bounds, status and CSV paths | [src/digitalmodel/vessel_seakeeping/workflow.py:L40-L155] |

Table 1. Public definitions and their implementation.

Call `digitalmodel.vessel_seakeeping.workflow.router` with a `vessel_seakeeping`
block. Supply at least two strictly increasing positive angular frequencies
(rad/s) and one nonnegative RAO magnitude per frequency for each named motion.
Use a positive `required_operability_pct` and a positive `gamma` (1 to 7 for
JONSWAP). Each sea state needs positive significant height (m) and peak period
(s). Relative weights default to one and must be nonnegative with a positive
total. All numbers and the weight total must be finite. Omit unused options
instead of setting them to null.

The returned configuration replaces the block with per-motion summaries
and repeats `screening_status` at the top level. `joint_operability_pct` and
`joint_operability_upper_pct` give the joint bounds and `joint_sea_states` the
verdict and failing motions of each sea state. `screening_status` compares the
joint bounds with the requirement. The two CSVs hold sea-state
responses and summaries respectively.

A motion may set `limit: <axis>` in place of a positive `criterion` when the block has
`motion_limits: {vessel_class, operation}` and, optionally, a project `file`.
The packaged file cites NORDFORSK (1987) via Stevens and Parsons (2002),
Tables 7 and 8. Its values are RMS and are doubled to the significant amplitude.
Axes are `vertical_acceleration`, `lateral_acceleration` (g) and `roll` (deg).
The motion unit must match the limit unit. For the packaged Table 7 limits,
supply acceleration RAOs at the bridge. Table 8 names no location. For those
limits the workflow assumes acceleration RAOs at the work or passenger
location for the selected operation.

Project files must name a source and supply positive values. The workflow
doubles `rms` values and uses `significant` values directly. The result records
the file, source, statistic and original limit by motion name under `motion_limits`.
Use distinct names to retain each record. Repeated names keep the last record
for that name, while all motions contribute to joint operability.
A limits file with a repeated mapping key, or with a time-formatted number such
as an unquoted `12:30` (YAML 1.1 base 60, read as 750), is refused.

## 3. Method and governing sources

[src/digitalmodel/vessel_seakeeping/workflow.py:L1-L18] describes the linear
transfer. Multiply wave spectral density by squared RAO magnitude, then compare
twice the square root of the response variance with the amplitude criterion.
The lower percentage counts only confirmed operable weight. The upper adds
unresolved weight. See [src/digitalmodel/hydrodynamics/seakeeping.py:L152-L343].

## 4. Worked examples and regression examples

`tests/hydrodynamics/test_fail_open_pro05_hy.py::test_hy02_vessel_workflow_reports_undetermined_operability`
uses equal weights at 8 and 30 s, 1 m significant height, a unit heave RAO over
0.4–2 rad/s and a 5 m criterion. The 8 s state meets the criterion. The 30 s
peak at 2π/30 rad/s lies below the band. Confirmed weight gives 50% and the
unresolved half raises the upper bound to 100%. A 60% target is undetermined.
The same evidence meets a 40% target.

## 5. QA gates and executable checks

Run `python -m pytest tests/hydrodynamics/test_fail_open_pro05_hy.py tests/docs/test_routed_pack_functions.py`.
Check band coverage (G0), summaries and reasons in both CSVs (G1), the
independent weight sum (G2) and explicit status propagation (G5).

## 6. Known failure modes and pitfalls

A false `passes` value alone cannot distinguish failure from incomplete evidence.
Read `status`. A definite failure in any motion takes precedence over an
unresolved motion. The lowest lower bound identifies `governing_dof`.

## 7. Lessons log

Discarding the long-period state and renormalising the remaining weight would
report full operability in the example. Preserve the unresolved share and reason.

## 8. Ownership

The hydrodynamics maintainer owns the workflow. The vessel engineer verifies
RAO units, frequency coverage, exposure weights and motion thresholds.

## 9. Dependencies and implementation inventory

`operability_analysis` in `digitalmodel.hydrodynamics.seakeeping` runs separately
for each motion. The workflow accepts JONSWAP, PM and Bretschneider spectra.

## 10. Coverage and open items

NOT_EVALUATED — directional combinations, simultaneous joint probability of
motion limits, vessel-specific RAO validation and clause-level compliance.
