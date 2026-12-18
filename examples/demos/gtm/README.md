# GTM Demo Suite -- Parametric Engineering Reports

The stored numbered demo reports are **internal screening, not for clients**. The May 2026 packs are retired from outward use ([#2688](https://github.com/vamseeachanta/digitalmodel/issues/2688)).

> 5 demos | 1,292 cases | Overnight engineering screening for marine installation contractors

Each demo sweeps a realistic parameter space, runs engineering calculations, and produces a branded HTML report with interactive Plotly charts. Reports are self-contained single-file HTML -- open in any browser, print to PDF.

## Quick Start

All demos run from the `digitalmodel` repo root:

```bash
cd digitalmodel

# Run any demo (e.g. Demo 1):
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_01_dnv_freespan_viv.py

# Regenerate report from cached results (no recalculation):
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_01_dnv_freespan_viv.py --from-cache
```

## Vessel suitability comparison

The [vessel demo](demo_vessel_suitability.py) ranks illustrative classes for a
requested operation. The [sample inputs](inputs/vessel_suitability.json) compare
a 240 t mudmat lift at 2,000 m and a 16 in S-lay job at 7 m. Open
`output/vessel_suitability_report.html` in a browser and print to PDF.

```bash
gtm=examples/demos/gtm
python3 "$gtm/demo_vessel_suitability.py" --from-cache

# Copy the sample, keep one or more scenarios in the JSON list and edit the requirements.
mkdir -p "$gtm/output/custom_vessels"
cp -n "$gtm/inputs/vessel_suitability.json" "$gtm/output/custom_vessels/jobs.json"
python3 "$gtm/demo_vessel_suitability.py" --input "$gtm/output/custom_vessels/jobs.json"
python3 "$gtm/demo_vessel_suitability.py" --from-cache --output-dir "$gtm/output/custom_vessels"
```

`--input` always recalculates and defaults to the ignored `output/custom_vessels/`
directory. `--output-dir` puts both files in the specified directory. With no
arguments the demo reuses the bundled comparison if present. `--force` refreshes
the bundled scenarios under `suitability` in
[`results/vessel_comparison_matrix.json`](results/vessel_comparison_matrix.json)
and keeps the historical demo 3–5 summaries. `--from-cache` reads only the matrix,
including the original requirements, limits, assumptions and source links.

Use the fields in the corresponding sample. All are required. Enter wind and
current in m/s and loads in metric tonnes.

- **Lifts** use `mudmat`, `jumper`, `manifold`, `subsea_structure`, `installation`
  or `heavy_lift`. Supply a factored hook load and required wire MBL separately.
  The screen interpolates SWL within the catalog curve, checks DP and depth,
  and compares the available weather window and peak RAO motion estimates
  against the requested limits. Use the worst conditions for the supplied window.
- **Pipelay** uses `pipelay`. Both classes support `S-lay`. A `J-lay` or
  `reel-lay` request fails the method check. Supply top tension, stinger length
  and departure angle from the lay study. Planning speed is the midpoint of the
  catalog rate range. Daily cost is an illustrative index of 1 for the barge
  and 2.5 for the PLV, divided by planning speed to estimate units per km.

**GO** requires meeting every limit. A failure scores zero and lists all failed
criteria. Passing classes rank by mean percentage reserve, with the smallest
reserves highlighted. For each upper limit use `1 − value / maximum` and for
each lower limit use `1 − minimum / value`. A range uses the smaller of the two.
DP class and lay method affect eligibility only. Vessel ID breaks ties.
Compare scores within a scenario. They measure spare capacity.

Public sources in each catalog describe class analogues. All numeric envelopes
are demo assumptions. This comparison supports shortlisting only. Detailed vessel
performance and motion feedback remain under [#467](https://github.com/vamseeachanta/digitalmodel/issues/467).

## Demos

### Demo 1: DNV Freespan / VIV Screening

**Script:** `demo_01_dnv_freespan_viv.py` (1,257 lines) | **Cases:** 680

Parametric VIV screening per DNV-RP-F105 simplified methodology:

- 3 pipeline sizes (8", 12", 16") x 8 spans x 5 currents x 4 gap ratios = 480 pipeline cases
- 1 rigid jumper (8") x 8 spans x 5 currents x 5 gap ratios = 200 jumper cases
- 5 interactive charts: span screening heatmaps, gap ratio sensitivity, current profiles

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_01_dnv_freespan_viv.py
```

---

### Demo 2: Pipeline Wall Thickness -- Multi-Code Comparison

**Script:** `demo_02_wall_thickness_multicode.py` (1,343 lines) | **Cases:** 72

Compares wall thickness requirements across three design codes:

- 6 pipe sizes (6" to 20")
- 3 design codes: DNV-ST-F101, API RP 1111, PD 8010-2
- 4 internal pressures (10, 15, 20, 25 MPa)
- 5 lifecycle phases per pipe
- 5 interactive charts: code comparison matrices, utilisation envelopes

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_02_wall_thickness_multicode.py
```

> **Note:** Full-calc mode uses the `digitalmodel` library (via `PYTHONPATH=...src`). Cached mode has no library dependency.

---

### Demo 3: Deepwater Mudmat Installation

**Script:** `demo_03_deepwater_mudmat_installation.py` (1,223 lines) | **Cases:** 180

5-phase installation screening for subsea mudmat foundations:

- 2 vessels (Large CSV 5,000te, Medium CSV 2,500te)
- 6 water depths (500--3,000 m)
- 3 mudmat sizes (50te, 100te, 200te)
- 5 significant wave heights (1.0--3.0 m)
- 5 phases per case: lift-off, in-air, splash, lowering, landing

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_03_deepwater_mudmat_installation.py
```

---

### Demo 4: Shallow Water Pipeline Installation (S-Lay)

**Script:** `demo_04_shallow_water_pipelay.py` (1,642 lines) | **Cases:** 60

Self-contained S-lay catenary mechanics -- no external pipeline modules:

- 2 vessels (Large PLV 600te, Shallow Water Barge 250te)
- 5 pipe sizes (8", 12", 16", 20", 24") -- all X65
- 6 water depths (7--30 m)
- Evaluates overbend strain, sagbend stress, top tension, and stinger departure angle

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_04_shallow_water_pipelay.py
```

---

### Demo 5: Deepwater Rigid Jumper Installation

**Script:** `demo_05_deepwater_rigid_jumper_installation.py` (1,229 lines) | **Cases:** 300

5-phase jumper installation plus tie-in alignment assessment:

- 2 vessels (Large CSV 5,000te, Medium CSV 2,500te)
- 6 water depths (500--3,000 m)
- 5 rigid jumper lengths (20--100 m, 8" OD X65)
- 5 significant wave heights (1.0--3.0 m)
- Phases: lift-off, in-air bending, splash zone slamming, lowering, tie-in alignment (50 mm tolerance)

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_05_deepwater_rigid_jumper_installation.py
```

## Common Flags

| Flag | Behaviour |
|------|-----------|
| *(none)* | Calculate if no cache exists, else reuse cache |
| `--from-cache` | Skip engineering calculations, regenerate report from cached JSON |
| `--force` | Recalculate everything, overwrite existing cache |

Cached results live in `results/` as JSON. Use `--from-cache` for fast chart iteration.

## Data Files

All input data lives in `data/`:

| File | Description |
|------|-------------|
| `csv_hlv_vessels.json` | Construction / heavy-lift vessel specs (crane capacity, RAOs) |
| `design_codes.json` | Wall thickness code parameters (DNV, API, PD 8010) |
| `freespan_scenarios.json` | Freespan geometry and current profiles for Demo 1 |
| `mudmat_structures.json` | Mudmat dimensions, weights, and lift points |
| `pipelay_vessels.json` | Pipelay vessel specs (tensioner, stinger geometry) |
| `pipelines.json` | Pipeline material and coating properties |
| `rigid_jumpers.json` | Rigid jumper geometry and material data |

## Supporting Modules

### `report_template.py` (620 lines)

Shared HTML report generator used by all 5 demos. Key API:

```python
from report_template import GTMReportBuilder

report = GTMReportBuilder(
    title="Wall Thickness Multi-Code Comparison",
    subtitle="72 parametric cases across 6 pipe sizes and 3 design codes",
    demo_id="demo_02",
    case_count=72,
)
report.add_section("Methodology", methodology_html)
report.add_chart("chart_id", plotly_fig)
report.add_table("table_id", pandas_df)
report.add_live_mode_teaser()  # compatibility method: adds the internal-screening notice
report.build("output/demo_02_wall_thickness_report.html")
```

### `calc_values.py` (203 lines)

Pipe property calculator -- steel/coating/concrete weights, submerged weight, moment of inertia, natural frequency inputs. Uses API 5L pipe dimensions.

## Output

- `output/` -- Generated HTML reports (one per demo)
- `results/` -- Cached JSON results plus cross-demo comparison matrices (`structure_comparison_matrix.json`, `vessel_comparison_matrix.json`)

## Dependencies

```
numpy
pandas
plotly
```

Demo 2 additionally imports from `digitalmodel` (via `PYTHONPATH=...src`) when running in full-calc mode. All other demos are fully self-contained.

## Related Issues

- [#2091](https://github.com/vamseeachanta/workspace-hub/issues/2091) -- This README
- [#1800](https://github.com/vamseeachanta/workspace-hub/issues/1800) -- GTM demo umbrella issue
