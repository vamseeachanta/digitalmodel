# Riser results exchange

The exporter writes `strength.json` and, for a fatigue simulation,
`fatigue-<sea_state_id>.json` from completed simulation results and a frozen case
row. Extraction is read-only. Synthetic fixtures exercise the exchange without a
licensed binding. Native engineering qualification remains outstanding.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 1 | 2026-10-26 | Introduce extraction and validation for consistent downstream results. |
| 2 | 2026-10-25 | Reconcile exported arithmetic and identify unsupported inputs in a versioned assumption record. |
| 3 | 2026-12-28 | Separate physical contact, maximum utilisation and maximum stress range. Require the new fields on retry. |

## Run from the simulation loop

Run the command after a completed calculation, inside the loop's existing
interactive desktop process with the licensed Python environment available:

```bash
python -m digitalmodel.riser_results export --sim completed.sim --case R10-W1-SCR --out results/R10-W1-SCR/
```

An operating-system service process or remote launch can fail licence acquisition;
the command does not create an interactive desktop or acquire a different licence.
The equivalent in-process call is `export_results(sim, input_file, case_row,
extraction, out, adapter)`. The loop can inject `NativeAdapter(binding)` using its
already loaded binding. The module's explicit `load_adapter()` factory is the only
place that imports that binding. Importing the package or asking for command help
does not load it. Exporting never invokes a solver calculation.

Use `--manifest extraction.json` to select metadata explicitly. Otherwise the
command reads `completed.export.json` beside `completed.sim`. Relative input
references resolve from the manifest directory. The sidecar contains the frozen
matrix row, the actual simulation input file and the extraction settings. The
following abbreviated row retains example matrix values. Their unsupported
physical basis is **assumed, based on previous experience**, as recorded in
[screening basis version 1](basis-v1.md). Frozen means retained input identity;
it does not establish qualified data. Retain the complete frozen row in
operational sidecars:

```json
{
  "case_row": {
    "case_id": "R10-W1-SCR",
    "outside_diameter_mm": "273.100",
    "wall_thickness_mm": "25.600",
    "checked_wall_mm": "19.4000",
    "fatigue_stationary_seconds": "3600",
    "fatigue_seas": "F03;F04;F05"
  },
  "input_file": "completed.dat",
  "extraction": {
    "line": "riser",
    "analysis_type": "dynamic",
    "load_condition": "extreme",
    "smys_MPa": 450,
    "design_case_factor": 1.2,
    "load_case": {
      "id": "nominal-fatigue-F03",
      "wave": {"toward_deg": 180},
      "current": {"speed_m_s": 0},
      "offset": 0
    },
    "period_s": [150, 3750],
    "contact_tolerance_m": 0,
    "fibres_deg": [0, 90, 180, 270],
    "scf": 1.2,
    "sea_state": {
      "id": "F03",
      "Hs_m": 2.112264,
      "Tp_s": 6.59,
      "direction_deg": 180,
      "occurrence": 0.015
    },
    "variables": {
      "effective_tension": "Effective tension",
      "bending_moment": "Bend moment",
      "von_mises_stress": "Max von Mises stress",
      "top_angle": "Declination",
      "longitudinal_stress": "ZZ stress",
      "clearance": "Seabed clearance"
    }
  }
}
```

Agreement with licensed native readback is **assumed**. No completed reference
simulation was checked. Confirm the variable names, units and sign conventions
for the installed version and line formulation before use. Zero contact
tolerance and four fibres are example extraction choices. Convergence is
unverified. Orcina defines [seabed clearance](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Lineresults,Contact.htm)
at nodes using the outer contact diameter. This result is unavailable for
3D seabeds.

Preserve the configured stationary interval, seed, wave/current definitions and offset in
`load_case`. A strength simulation omits `sea_state`; a functional static result
sets `analysis_type` to `static`, `load_condition` to `functional` and
`design_case_factor` to 1. Static results carry null dynamic quantities and no
fatigue file.

Each output directory represents **one simulation**, including its load case,
sea and seed. Select distinct directories for different simulations, for example
`results/R10-W1-SCR/nominal-fatigue-F03/`. All files retain `case_id` and
`load_case` identity. A digest-matched completed export is reused without another
native read only after validation. Older strength files without the contact
and range station fields cannot establish which stations were checked.
Preserve older, partial or mismatched exports and extract into a fresh directory. The exporter neither combines strength envelopes
across simulations nor selects a governing simulation for the study.

## Engineering basis and units

SI native outputs are read as m, kN, kN.m, kPa and degrees; other native unit
systems are rejected. The adapter boundary also supports explicit N, N.m, Pa,
MPa, mm and radians, with dimensional conversions tested independently. The three strength
range graphs must share a grid. The adapter checks the equivalent and signed
stress identifiers and their kPa units against native variable metadata.
Clearance is sampled at line nodes. Every static or dynamic adapter snapshot
must supply `contact_nodes`, the nonempty, strictly increasing sequence of
finite, nonnegative node coordinates in the snapshot length unit. Supply
these coordinates even when they coincide with the stress grid (`arc_length`).
The exporter rejects snapshots without them before writing any results.
Re-extract with an adapter that reads line nodes if the original adapter
sampled clearance at stress stations.

The touchdown zone
includes the stress stations swept by contact and both neighbours wherever
a bound falls between stations. An exact grid match needs only that station
at the bound. No stress interpolation is used.

| Field in `touchdown` | Meaning |
| --- | --- |
| `contact_arc_m` | Static physical contact on the line in metres. Null for a dynamic result. |
| `dynamic_arc_min_m`, `dynamic_arc_max_m` | Minimum and maximum physical contact during the record, in metres. Both null for a static result. |
| `arc_length_m`, `utilisation` | Stress station with the largest equivalent-stress utilisation in the zone and its value. The lowest arc wins a tie. |
| `stress_range_arc_m`, `fibre_deg`, `stress_range_MPa` | Fixed station, fibre and largest signed longitudinal stress range in the zone. All three are null for a static result. |

For example, with synthetic contact at 15 m, an 80 MPa longitudinal range at
10 m can govern range while 396 MPa equivalent stress at 20 m governs strength.
At the assumed 360 MPa allowable, the touchdown utilisation is 396 / 360 = 1.10,
above unity. The range and strength records retain their respective stations.

`von_mises_utilisation` uses the larger of static and dynamic maximum equivalent
stress at each station. The allowable is `C_f * (2/3) * SMYS`, labelled
**API RP 2RD legacy WSD**, as carried by
`src/digitalmodel/structural/analysis/wall_thickness_codes/api_rp_2rd.py`,
`ApiRp2rdStrategy`. That strategy establishes the repository's basic factor,
but does not establish extreme `C_f=1.2`. The enforced functional `C_f=1` and
extreme `C_f=1.2` are **assumed, based on previous experience**, in
[screening basis version 1, strength inputs](basis-v1.md#strength-screening-inputs).
The output records that reference and assumption status in `utilisation_method`.
Example SMYS 450 MPa and section dimensions have the same assumption status;
the resulting extreme allowable of 360 MPa is a derived screening value.
This reuses the repository label and code basis without claiming a current
standard edition or a complete code check. No licensed standard is used.

The adapter requires explicit native `StressOD` and `StressID` on every line
type. Their checked wall must match `checked_wall_mm` from the frozen row; nominal
wall remains distinct and no further corrosion or tolerance deduction is applied.
Native stress readback must confirm membrane, pressure, true/effective wall force,
biaxial bending and governing fibres. Independent load envelopes are not combined
to invent simultaneous equivalent stress. `envelopes` retains static values and
dynamic minima/maxima; the primary tension and bending arrays are dynamic maxima
(or static values for a static result). Compression remains visible in minima.

Final touchdown is the first station of the contiguous contact tail connected to
the grounded end. Earlier contacts are retained separately. For each sampled
instant, the adapter finds that station from clearance. Signed longitudinal stress
histories are extracted at every fixed material station swept by the final
contact and at hang-off, for every configured outer-surface fibre. Touchdown range
is the largest signed history range, with its physical station and fibre. A
moving spatial maximum and scalar equivalent-stress extrema are never rainflow
inputs. All stations of the contact zone are required; omitted or duplicate
station/fibre histories cause failure. Spatial contact and circumferential
resolution require later convergence checks.

Rainflow reuses the existing stack kernel extracted from
`src/digitalmodel/structural/fatigue_apps/rainflow_counter.py` into
`src/digitalmodel/structural/rainflow_cycles.py`. The earlier public wrapper still
delegates to this same kernel. Full counts remain 1 and residual half counts 0.5;
plateaux are reduced to reversals before counting. The source module cites
ASTM E1049-85; no standard document is opened or reproduced.

Fatigue uses the supplied [public FAT80 comparison](https://strathprints.strath.ac.uk/52862/),
section 3.2.1 and Figure 16: range 80 MPa at 2 million cycles, slope 3. The study
extends `N = 2000000 * (80 / range_MPa)^3` with one slope and no endurance cutoff.
Configured SCF multiplies ranges once; `thickness_correction` is a further
multiplier on stress range before applying the recorded S-N curve.
SCF 1.2, no mean-stress benefit and unity thickness correction are **assumed,
based on previous experience**, with weld and environment treatment unqualified.
The [fatigue screening inputs](basis-v1.md#fatigue-screening-inputs) also identify
the annual hours, sea conditions, occurrences and durations as assumptions.
Exact range/count histograms avoid damage error from
bin-centre substitution. Annual damage is history damage times
`8760 * 3600 / duration_s * occurrence`; occurrences are fractions without
renormalisation. The recorded interval must cover the frozen stationary duration.
The example does not provide a complete occurrence table for all three seas;
their combined annual coverage is unverified.

Every station/fibre retains its histogram and annual contribution. The document's
`damage_per_year` is the maximum station/fibre contribution for **this sea**.
Consumers must sum sea contributions at the **same station and fibre first**,
then take the spatial maximum; adding independent per-sea maxima is invalid.
`life_years` is only reciprocal benchmark annual damage and is null at zero damage.
Each document screens one sea state. Air-equivalent benchmark damage alone
cannot establish service life.

## Shared validation and provenance

The adapter accepts completed SI results with increasing, nonnegative node
coordinates. The strength grid increases from zero. Contact must lie within
the grid. Numerical profiles and histories must be nonempty, one-dimensional
and aligned with their station or time axis. Measurements must be finite reals,
including Python and NumPy integers. Boolean, complex, masked, time-valued
and missing measurements are rejected. Only the frozen case row accepts
positive decimal text for dimensions and duration. Dynamic fibres are unique
angles in [0, 360) degrees. Equivalent stresses and ranges are nonnegative.

Downstream consumers import `read_document` and `validate_document` from
`digitalmodel.riser_results`. Call `validate_document(document, "strength")` or
`validate_document(document, "fatigue")` after reading. These checks enforce
required schema fields, finite numbers, aligned increasing arcs, extrema,
nonnegative equivalent stresses, utilisation as stress / allowable, consistency
with the larger static/dynamic stress envelope, allowable/method labels,
timestamps, digests, occurrence fractions, both hotspot regions and unique
material points. Strength validation reconstructs the zone from physical
contact, checks the governing station and utilisation, and requires a dynamic
range station inside the zone. On retry with a fatigue file, the range and
fibre must match a largest touchdown range in the saved station histories.
A strength file alone cannot verify the range against those histories.
Fatigue validation requires histograms, positive `duration_s`
and `annual_hours_basis`, and station damage. It independently recomputes annual
cycles and damage using occurrence, SCF and the recorded S-N curve and thickness
multiplier, then checks governing damage and reciprocal life. Incomplete or
arithmetically inconsistent existing exports are rejected on retry.

Validation and export retry enforce the FAT80 slope and intercept when
either the curve name or its source contains FAT80. The source alone also
identifies the paper by DOI `10.1016/j.matdes.2015.04.046` or by either
Strathprints address, `strathprints.strath.ac.uk/52862` or
`strathprints.strath.ac.uk/id/eprint/52862`. Matching ignores case and
allows spaces, punctuation and underscores between FAT and 80. A longer
class number, record number or DOI ending in additional digits is distinct.

JSON with nonfinite constants or duplicate keys is rejected. Additional evidence
fields are permitted so consumers can retain provenance.

`run` records SHA-256 of the input and result bytes, result basename, UTC timestamp,
frozen matrix-row digest and extraction-settings digest. Input and result bytes
are checked again after extraction to detect concurrent changes. No absolute
source location is written into `run`. Files are validated before output creation
and opened exclusively to avoid replacing existing data. The two-file write is
not a filesystem transaction; an interruption may leave a partial export, which
is detected on a retry.

## Checks and remaining qualification

```bash
PYTHONPATH=src python -m pytest tests/riser_results -q -p no:cacheprovider
```

Fixtures are labelled synthetic. Tests cover hand-calculated utilisation,
constant-amplitude damage, full/half rainflow counts, dimensional conversions,
contact selection, static nulls, malformed schemas, fixed material histories,
provenance, retries, the command interface and import-time binding isolation.

Orcina documents [variable names and units](https://www.orcina.com/webhelp/OrcFxAPI/Content/html/Pythonreference,OrcaFlexObject.htm#varDetails),
[node arc lengths](https://www.orcina.com/webhelp/OrcFxAPI/Content/html/Pythonreference,OrcaFlexLineObject.htm#NodeArclengths)
and [cross-section positions](https://www.orcina.com/webhelp/OrcFxAPI/Content/html/Pythonreference,ObjectExtra.htm).
In [OrcFxAPI 12.0.0](https://pypi.org/project/OrcFxAPI/12.0.0/),
`ObjectExtra.setRadialPos` treats integer `1` as `RadialPos.Outer` and a
float as a specified radius.
`test_native_metadata_and_outer_fibre_requests` checks these requests on a
synthetic line. For contact at the 24 m node, the adapter requests [stress histories](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Lineresults,Stressstrain.htm)
at the adjacent 20 m and 30 m stress stations. The adapter retains the
qualification warning in `data_basis`.

For licensed verification, compare the export with independently displayed
results for the same line, period and fibres. Record the solver version,
nodal clearances, maximum von Mises stress and signed ZZ stress extrema.
Check the contact node, governing strength station and range station separately.

Actual native identifiers, stress definitions, stress-section pressure-force
reconciliation, contact conventions, licence access, mesh/step/duration/seed
convergence and independent engineering review remain unverified. Top angle is
absolute from vertical; flex-joint socket excursion and hardware capacity are not
evaluated. Additional fatigue regions at buoyancy transitions and hog/sag remain
outside the two-region exchange. No output represents qualified fatigue adequacy
or complete code compliance.


## Continual improvement

Compare node contact and both governing stations with licensed native readback
and study sensitivity to mesh spacing and fibre resolution.
