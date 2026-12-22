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

**Script:** `demo_01_dnv_freespan_viv.py` | **Cases:** 680

Free spans against the in-line and cross-flow screens of DNV-RP-F105 (February 2006),
Sec. 2.3.3 and 2.3.4. The limits come from the `SpanAllowableLength` calculator:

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

#### S-lay barge references

The sweep still uses the illustrative 250 te barge in `vessels`. The four
public references under `_sheet_references["PLV-002"]` in the
[demo catalogue](data/pipelay_vessels.json) support comparison only.
Installed tension excludes optional equipment, winches and squeeze force.

| Operator and barge | Installed tension (tf) | Pipe diameter (in) | Operating depth (m) | Length × beam (m) | Displacement (t) | Stinger length (m) |
| --- | --- | --- | --- | --- | --- | --- |
| [McDermott DB30][db30] | 249.5 total for 2 | 4–60 | Min 6.096 | 128.016 × 48.1584 | not established | not established |
| [Saipem Castoro 12][castoro] | 1 × 30 = 30 | Max 40 | 1.4–12 | 106 × 29.35 | 3,818.99 full load | not established |
| [Saipem Endeavour][endeavour] | 2 × 130 = 260 | 6–60 | not established | 146.3 × 42 | 38,199.9 | 38 |
| [Allseas Sandpiper][sandpiper] | 2 × 75 = 150 | 8–60 | Max 150 | 120 × 32 | not established | not established |

The table reports tension in tonnes-force (tf) and displacement in tonnes (t).
The catalogue converts inches to metres at 0.0254 m/in. Where only one bound
is shown, the other is **not established**. Stinger angle ranges and typical
lay rates are **not established** for all four barges.

- **DB30.** Offshore, November 2013, row 22 gives 550 kips for both tensioners.
  Multiplying by 0.45359237 tf/kip gives 249.4758035 tf before rounding.
  Length, beam and minimum depth use 420, 158 and 20 ft at 0.3048 m/ft.
  The survey requires case-specific assessment of maximum depth. Recorded
  experience supplies no operating limit.
- **Castoro 12.** The [March 2023 brochure][castoro], page 2, includes ramps
  in the length used here. The depth bounds come from [Saipem's 2025 annual
  report, printed page 52][annual] and [BOEM 2019-070, §6.3.1, page 63][boem].
  Tensioner speed does not establish daily production.
- **Saipem Endeavour.** The [2025 sheet][endeavour], page 2, lists the stinger.
  Its use as the shallow-water mini ramp described in the [annual report][annual]
  is **not established**. The minimum draft gives no operating depth.
- **Sandpiper.** The [February 2026 sheet][sandpiper], printed page 12, gives
  overall lengths with and without the stinger. Their difference does not
  establish its length. [Sea trials, 26 March 2024][trials] confirm S-lay.
  The [operator's depth limit][depth] applies before deeper-water modifications.

[db30]: https://img.offshore-mag.com/files/base/ebm/os/document/2019/06/1113pipelayposter.5cf6889d85ed5.pdf?dl=1113pipelayposter.5cf6889d85ed5.pdf
[castoro]: https://www.saipem.com/sites/default/files/2023-03/Castoro%2012%20-%20Brochure.pdf
[endeavour]: https://www.saipem.com/sites/default/files/2025-10/Saipem_Endeavour_datasheet_2025_0.pdf
[sandpiper]: https://www.allseas.com/sites/d10p.allseas.com/files/2026-02/sandpiper-vessel-specs-2026.pdf
[annual]: https://www.saipem.com/sites/default/files/2026-04/Annual_Report_2025.pdf
[boem]: https://www.govinfo.gov/content/pkg/GOVPUB-I-6bce2d11b0f3ee9cd181574057c283af/pdf/GOVPUB-I-6bce2d11b0f3ee9cd181574057c283af.pdf
[trials]: https://www.allseas.com/en/who-we-are/news-and-media/sea-trials-sandpiper-completed
[depth]: https://www.allseas.com/en/who-we-are/our-fleet/sandpiper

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

#### OrcaFlex installation references

The separate `orcaflex_reference` entry in [rigid_jumpers.json](data/rigid_jumpers.json)
describes the 10.75-inch OD pipe. The 300 screening cases above still use the
8-inch series. The [Excel workbook](inputs/rigid_jumpers.xlsx) and
[YAML tables](inputs/rigid_jumpers.yml) come from four OrcaFlex 11.6b exports
at 1,996 m water depth. Lengths exclude the connectors.

| Route | Sections | Pipe length | Splash zone | Deep zone, AHC off |
| --- | ---: | ---: | --- | --- |
| manifold_to_plet | 25 | 71.6416 m | [SZ](../../../docs/domains/orcaflex/jumper/manifold_to_plet/monolithic/SZ.yml) | [DZ_AHCoff](../../../docs/domains/orcaflex/jumper/manifold_to_plet/monolithic/DZ_AHCoff.yml) |
| plet_to_plem | 21 | 74.9894 m | [SZ](../../../docs/domains/orcaflex/jumper/plet_to_plem/monolithic/SZ.yml) | [DZ_AHCoff](../../../docs/domains/orcaflex/jumper/plet_to_plem/monolithic/DZ_AHCoff.yml) |

Run from the repository root. The first command creates a fresh workbook
for editing. Use `extract` with a `.yml` suffix to refresh the reviewable tables.
Generation defaults to the checked-in YAML when `--inputs` is omitted.

```bash
export PYTHONPATH=src
module=digitalmodel.marine_ops.installation.rigid_jumper
python -m "$module" extract rigid_jumpers.xlsx
python -m "$module" generate manifold_to_plet SZ models --inputs rigid_jumpers.xlsx \
    --depths 500 1500 --hs 1 2.5
python -m "$module" generate plet_to_plem DZ_AHCoff models
```

Edit blue numeric cells as literals. Keep the identifiers and row counts.
The `Pipe` row applies to all three variants. `Geometry` stores section length,
target segment length and signed pre-bend curvatures. `Clamps` moves each
attached sling with its clamp. The selected export supplies the original
starting shapes, RAOs, winch controls and stage durations. Review starting
shapes and mesh consistency after length, curvature or rigging edits.

Each depth and Hs pair gets a separate modular model. Sweep flags override
the input rows. SZ uses JONSWAP Hs and Tz, with 10 and 300 s stages.
DZ_AHCoff uses regular Dean stream H and T, with 10, 10 and 1 s stages.
Edit `regular_h_m` for DZ. Its `--hs` option is rejected. Depth moves the
seabed only. The generation check rejects a seabed at or above the lowest
jumper or connector starting node. Both deep exports contain sling starting
points below the reference seabed. These guesses are preserved for comparison.

For an unedited baseline, compare the source with the emitted master.
The first command checks the total vertical reaction below the slings using
the initial immersion, pipe and contents, coating layers, free-flooded
connectors and clamps. It requires a wholly dry or wholly submerged payload.
The second requires a licensed OrcaFlex installation with OrcFxAPI and any
required model dependencies. The exports declare an external AHC function.

```bash
master=models/plet_to_plem/DZ_AHCoff/depth_1996.0_h_2.0/master.yml
python -m "$module" validate plet_to_plem DZ_AHCoff "$master" --loads-only
python -m "$module" validate plet_to_plem DZ_AHCoff "$master"
```

Full validation runs statics on both files and compares crane and sling
tensions, jumper end elevations, peak absolute effective tension and bending
moment. It fails on solve errors or disagreement beyond the greater of
1e-5 relative and 1e-5 in the reported units. These are regression tolerances.
Only a successful native run establishes agreement of those solver results.

### Demo 6: Sacrificial-Anode Cathodic Protection (Offshore Structures)

**Script:** `demo_06_marine_structure_cp.py` | **Cases:** 144

Screening sweep over `digitalmodel.cathodic_protection.marine_structure_cp`.
The demo reimplements no DNV-RP-B401 calculation:

- 3 structures (4-leg jacket, XL monopile, subsea PLET frame)
- 4 climate regions (tropical, subtropical, temperate, arctic)
- 3 design lives (15, 25, 40 years)
- 4 coating-breakdown profiles (bare, good, aged, premium)

Each case carries `screening_status` (`SIZED` / `ERROR`). It records whether
the module returned a complete sizing. It is not a design acceptance. The
report embeds plotly.js, so its five charts draw without network access. The
B401 edition shown is the edition the module reports. See the
[demo_06 runbook](docs/demo_06_runbook.md).

```bash
PYTHONPATH=examples/demos/gtm:src uv run python \
    examples/demos/gtm/demo_06_marine_structure_cp.py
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
