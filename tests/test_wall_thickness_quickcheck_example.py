# ABOUTME: Tests the wall-thickness quick-check example.
# ABOUTME: Exercises sweep cache, arrestor branch selection, and offline HTML artifact.
"""Tests for the wall-thickness quick-check example.

Verifies the "quick calc" example artifact at
``examples/structural/wall_thickness_quickcheck/quick_check.py``:

- ``--from-cache`` runs with no engine call and no network (offline determinism).
- The committed cache fixture matches a fresh ``--compute`` run (the engine and
  the cached numbers agree — the fixture is not stale).
- The single stable command prints a PASS summary and an ``ARTIFACT:`` line
  pointing at a self-contained Plotly HTML report that is actually written.
"""

import importlib.util
import json
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

REPO_ROOT = Path(__file__).resolve().parents[1]
EXAMPLE_DIR = REPO_ROOT / "examples" / "structural" / "wall_thickness_quickcheck"
SCRIPT = EXAMPLE_DIR / "quick_check.py"
CACHE = EXAMPLE_DIR / "data" / "quickcheck_cache.json"


def _load_module():
    spec = importlib.util.spec_from_file_location("wt_quickcheck", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    # Register before exec so the @dataclass decorator can resolve annotations.
    sys.modules["wt_quickcheck"] = module
    spec.loader.exec_module(module)
    return module


# ---------------------------------------------------------------------------
# Fixture / file presence
# ---------------------------------------------------------------------------

def test_example_files_exist():
    assert SCRIPT.exists(), f"missing example script: {SCRIPT}"
    assert CACHE.exists(), f"missing committed cache fixture: {CACHE}"


def test_cache_fixture_is_valid_json_with_two_codes():
    payload = json.loads(CACHE.read_text(encoding="utf-8"))
    assert payload["schema_version"] == 3
    assert payload["case"]["codes"] == ["DNV-ST-F101", "API-RP-1111"]
    assert payload["case"]["pressure_basis"] == "design"
    assert payload["case"]["buckle_arrestors"] == "with"
    assert payload["sweep"]
    assert payload["standard_walls"]
    assert {"with_arrestors", "without_arrestors"} <= set(payload["selection"])


@pytest.mark.unit
def test_headline_rule_selects_smallest_passing_standard_wall():
    module = _load_module()
    payload = module.run_from_cache()

    # With the corrected DNV collapse solver (see
    # tests/test_wall_thickness_collapse_solver.py) and per-check load
    # premises, the collapse-governed minimum is 17.10 mm on the minimum wall
    # t1 (#5141), and SCH 80 (17.475 mm / 0.688 in) is the first passing
    # standard wall. DNV collapse governs (U = 0.93).
    with_arrestors = payload["selection"]["with_arrestors"]
    selected_wall = with_arrestors["selected_standard_wall_mm"]
    assert selected_wall == pytest.approx(17.475, abs=0.01)
    assert with_arrestors["selected_standard_wall_in"] == pytest.approx(0.688, abs=0.001)
    assert with_arrestors["governing_check"] == "DNV-ST-F101 collapse"

    all_standard_walls = sorted(w["wall_mm"] for w in payload["standard_walls"])
    smaller_standard_walls = [wall for wall in all_standard_walls if wall < selected_wall]
    assert smaller_standard_walls
    for wall in smaller_standard_walls:
        point = module.find_sweep_point(payload, wall)
        assert not module.point_passes(point, include_propagation=False)

    point = module.find_sweep_point(payload, selected_wall)
    assert module.point_passes(point, include_propagation=False)
    assert not module.point_passes(point, include_propagation=True)


@pytest.mark.unit
@pytest.mark.parametrize("branch", ["with_arrestors", "without_arrestors"])
def test_published_nonstandard_minimum_passes_at_published_precision(branch):
    """#4277 item 41: the printed 0.001 mm minimum passes when used as a wall.

    At main the arrestor branch printed 14.909 mm, whose unrounded DNV
    collapse utilisation is 1.0000288 (above unity). The minimum is now
    rounded up and rechecked; 0.001 mm less must fail, so it stays minimal.
    """
    module = _load_module()
    include_propagation = branch == "without_arrestors"
    published = module.run_from_cache()["selection"][branch][
        "nonstandard_minimum_wall_mm"
    ]
    workflow = REPO_ROOT / "examples" / "workflows" / "wall-thickness-quickcheck"
    config = yaml.safe_load((workflow / "input.yml").read_text(encoding="utf-8"))
    cache = workflow / config["wall_thickness"]["quickcheck"]["cache"]
    workflow_selection = json.loads(cache.read_text(encoding="utf-8"))["selection"][branch]
    assert workflow_selection["nonstandard_minimum_wall_mm"] == published
    assert module.find_nonstandard_minimum(include_propagation) == published
    assert module.engine_wall_passes(published, include_propagation)
    assert not module.engine_wall_passes(
        round(published - 0.001, 3), include_propagation
    )


@pytest.mark.unit
def test_without_arrestors_branch_remains_visible_and_propagation_governed():
    payload = _load_module().run_from_cache()
    without_arrestors = payload["selection"]["without_arrestors"]

    assert without_arrestors["selected_standard_wall_mm"] == pytest.approx(28.575, abs=0.001)
    assert without_arrestors["selected_standard_wall_in"] == pytest.approx(1.125, abs=0.001)
    assert "propagation" in without_arrestors["governing_check"]
    assert 25.0 <= without_arrestors["nonstandard_minimum_wall_mm"] <= 26.0


@pytest.mark.unit
def test_buckle_arrestor_sizing_uses_selected_pipe_and_crossover_pressure():
    payload = _load_module().run_from_cache()
    sizing = payload["buckle_arrestor_sizing"]

    assert sizing["pipe_wall_mm"] == pytest.approx(
        payload["selection"]["with_arrestors"]["selected_standard_wall_mm"], abs=0.001
    )
    assert sizing["arrestor_wall_mm"] > sizing["pipe_wall_mm"]
    assert sizing["arrestor_length_m"] > 0.6
    assert sizing["governing_code"] == "DNV-ST-F101"
    assert sizing["crossover_pressure_mpa"] >= payload["external_pressure_mpa"]


@pytest.mark.unit
def test_buckle_arrestor_wall_passes_the_engine_propagation_check():
    """The arrestor wall is the smallest 0.1 mm step the engine accepts.

    Sec. 5 D501: t2 = D (p_e gamma_SC gamma_m / (35 alpha_U SMYS))^0.4
    = 323.9 x (15.083 x 1.14 x 1.15 / (35 x 0.96 x 448))^0.4 = 22.79 mm, plus
    3 mm corrosion allowance = 25.79 mm. The former 25.5 mm has U = 1.033.
    """
    module = _load_module()
    sizing = module.run_from_cache()["buckle_arrestor_sizing"]
    wall = sizing["arrestor_wall_mm"]
    assert wall == pytest.approx(25.8)

    def propagation(wall_mm):
        codes = module.run_engine_point(wall_mm, digits=None)["codes"]
        return max(
            code["checks"][name]
            for code in codes
            for name in module.PROPAGATION_CHECKS[code["code_label"]]
        )

    assert propagation(wall) <= 1.0 < propagation(wall - 0.1)


@pytest.mark.unit
def test_workflow_cache_is_the_example_cache():
    """The workflow bundles a copy of the example cache; both are rebuilt together."""
    workflow_cache = (
        REPO_ROOT / "examples/workflows/wall-thickness-quickcheck/data/quickcheck_cache.json"
    )
    assert json.loads(workflow_cache.read_text(encoding="utf-8")) == json.loads(
        CACHE.read_text(encoding="utf-8")
    )


# ---------------------------------------------------------------------------
# --from-cache mode: offline, deterministic, end-to-end via the stable command
# ---------------------------------------------------------------------------

@pytest.mark.unit
def test_from_cache_runs_offline_and_writes_artifact(tmp_path):
    """The stable allowlist command runs with no network and emits the report."""
    out_html = tmp_path / "report.html"
    result = subprocess.run(
        [
            sys.executable,
            str(SCRIPT),
            "--from-cache",
            "--output",
            str(out_html),
        ],
        cwd=str(REPO_ROOT),
        env={"PYTHONPATH": str(REPO_ROOT / "src")},
        capture_output=True,
        text=True,
        timeout=120,
    )
    assert result.returncode == 0, result.stderr
    stdout = result.stdout

    # Short text summary on stdout.
    assert "Pipeline Wall Thickness" in stdout
    assert "DNV-ST-F101" in stdout
    assert "API-RP-1111" in stdout
    assert "Headline wall" in stdout
    assert "Without arrestors" in stdout

    # Artifact line points at a real, self-contained HTML report.
    artifact_lines = [ln for ln in stdout.splitlines() if ln.startswith("ARTIFACT: ")]
    assert len(artifact_lines) == 1
    artifact_path = Path(artifact_lines[0].split("ARTIFACT: ", 1)[1].strip())
    assert artifact_path == out_html.resolve()
    assert out_html.exists()

    html = out_html.read_text(encoding="utf-8")
    assert "<!DOCTYPE html>" in html
    assert "X65" in html  # inputs echoed for traceability
    assert "Utilization Sweep" in html
    assert "Selected Wall Utilizations" in html
    assert "Propagation Buckling Branch" in html
    assert "Buckle Arrestor Sizing" in html
    # Inline Plotly: self-contained and large enough to carry plotly.js.
    assert out_html.stat().st_size > 1_000_000
    # Offline: no external resource fetches.
    for token in ("src=\"http", "<script src", "rel=\"stylesheet\" href=\"http"):
        assert token not in html


# ---------------------------------------------------------------------------
# Determinism: committed cache matches a fresh engine compute
# ---------------------------------------------------------------------------

@pytest.mark.unit
def test_cache_matches_fresh_compute():
    """The fixture is not stale: --compute reproduces the cached numbers."""
    module = _load_module()
    fresh = module.run_compute()
    cached = module.run_from_cache()

    assert fresh["selection"] == cached["selection"]
    assert fresh["sweep"] == cached["sweep"]
    assert fresh["buckle_arrestor_sizing"] == cached["buckle_arrestor_sizing"]


@pytest.mark.unit
def test_from_cache_is_deterministic():
    """Two cache loads yield identical numbers."""
    module = _load_module()
    a = module.run_from_cache()
    b = module.run_from_cache()
    assert a == b


@pytest.mark.parametrize("key, value", [
    ("selection", {}), ("governing_utilisation", False),
    ("governing_utilisation", float("nan")), ("governing_utilisation", 1.2),
    ("selected_standard_wall_in", 0.5),  # 17.475 / 25.4 rounds to 0.688.
    ("nonstandard_minimum_wall_mm", -1), ("selected_standard_wall_mm", None),
    ("selected_standard_wall_mm", 12.7), ("arrestor_wall_mm", 0),
    ("pipe_wall_mm", 10), ("arrestor_length_m", False), ("additional_wall_mm", -10),
    ("crossover_pressure_mpa", 0), ("arrestor_wall_mm", 10),
    ("external_pressure_mpa", float("nan")), ("water_depth_m", -10),
    ("both_inch_fields", 0.5), ("checks", {}),
    ("collapse", False), ("collapse", 1.4), ("collapse", None), ("collapse", []),
])
def test_router_refuses_invalid_cached_wall_before_reporting(tmp_path, key, value):
    from digitalmodel.structural.wall_thickness_quickcheck import WallThicknessQuickCheck

    payload = json.loads(CACHE.read_text())
    if key == "selection":
        payload[key] = value
    elif key == "external_pressure_mpa":
        payload[key] = value
    elif key == "water_depth_m":
        payload["case"][key] = value
    elif key == "both_inch_fields":
        payload["selection"]["with_arrestors"]["selected_standard_wall_in"] = value
        _load_module().find_sweep_point(payload, 17.475)["wall_thickness_in"] = value
    elif key == "checks":
        _load_module().find_sweep_point(payload, 17.475)["codes"][1][key] = value
    elif key in payload["buckle_arrestor_sizing"]:
        payload["buckle_arrestor_sizing"][key] = value
    elif key == "collapse":
        point = _load_module().find_sweep_point(payload, 17.475)
        point["codes"][0]["checks"][key] = value
    else:
        payload["selection"]["with_arrestors"][key] = value
    (tmp_path / "input.json").write_text(json.dumps(payload))
    params = dict(cache="input.json", output_html="out.html",
                  output_json="out.json", output_csv="out.csv")
    with pytest.raises(ValueError):
        WallThicknessQuickCheck().router({
            "_config_dir_path": tmp_path, "wall_thickness": {"quickcheck": params},
        })
    assert not list(tmp_path.glob("out.*"))


def _route(tmp_path, payload):
    from digitalmodel.structural.wall_thickness_quickcheck import WallThicknessQuickCheck

    (tmp_path / "input.json").write_text(json.dumps(payload))
    params = dict(cache="input.json", output_html="out.html",
                  output_json="out.json", output_csv="out.csv")
    return WallThicknessQuickCheck().router({
        "_config_dir_path": tmp_path, "wall_thickness": {"quickcheck": params},
    })


def _drop_propagation(payload, module):
    for point in payload["sweep"]:
        for code in point["codes"]:
            for name in module.PROPAGATION_CHECKS[code["code_label"]]:
                code["checks"].pop(name)
    payload["selection"]["without_arrestors"] = module.select_standard_wall(
        payload, include_propagation=True, nonstandard_minimum_mm=17.102,
    )


def _depth_2000_with_matching_pressure(payload, module):
    payload["case"]["water_depth_m"] = 2000.0
    pa = module.external_pressure_from_depth(2000.0)  # 1025 * 9.81 * 2000 = 20110500 Pa
    payload["external_pressure_pa"] = round(pa, 3)
    payload["external_pressure_mpa"] = round(pa / 1e6, 6)


# Second-reader round 2: each mutation published a passing report before.
ROUND2_MUTATIONS = {
    # Engine collapse U = 1.608716 at 14.909 mm; sweep walls 15.0-17.0 mm fail.
    "unsafe_minimum": lambda p, m: p["selection"]["with_arrestors"].update(
        nonstandard_minimum_wall_mm=14.909),
    # Crossover 4.848 MPa < external 15.082875 MPa.
    "insufficient_arrestor": lambda p, m: p["buckle_arrestor_sizing"].update(
        arrestor_wall_mm=17.475, additional_wall_mm=0, crossover_pressure_mpa=4.848),
    "missing_propagation_checks": _drop_propagation,
    # 1025 * 9.81 * 2000 / 1e6 = 20.1105 MPa, not the cached 15.082875 MPa.
    "depth_only": lambda p, m: p["case"].update(water_depth_m=2000.0),
    # Consistent pressure, but the sweep was computed at 1500 m.
    "depth_and_pressure": _depth_2000_with_matching_pressure,
    "pressure_pa_only": lambda p, m: p.update(external_pressure_pa=20110500.0),
    "pressure_pa_nan": lambda p, m: p.update(external_pressure_pa=float("nan")),
    "pressure_pa_missing": lambda p, m: p.pop("external_pressure_pa"),
    "collapse_missing_everywhere": lambda p, m: [
        point["codes"][0]["checks"].pop("collapse") for point in p["sweep"]],
    "code_missing": lambda p, m: [point["codes"].pop() for point in p["sweep"]],
    "empty_sweep": lambda p, m: p.update(sweep=[]),
}


@pytest.mark.parametrize("name", sorted(ROUND2_MUTATIONS))
def test_router_refuses_round2_false_passes(tmp_path, name):
    payload = json.loads(CACHE.read_text())
    ROUND2_MUTATIONS[name](payload, _load_module())
    with pytest.raises(ValueError):
        _route(tmp_path, payload)
    assert not list(tmp_path.glob("out.*"))


def test_unmodified_cache_still_routes(tmp_path):
    cfg = _route(tmp_path, json.loads(CACHE.read_text()))
    assert cfg["wall_thickness"]["quickcheck"]["selection"]["with_arrestors"][
        "nonstandard_minimum_wall_mm"] == 17.102
    assert cfg["wall_thickness"]["quickcheck"]["buckle_arrestor_sizing"][
        "crossover_pressure_mpa"] == 15.095


def test_validator_accepts_numpy_integers_and_refuses_timedelta():
    import numpy as np

    from digitalmodel.structural.wall_thickness_quickcheck import _validate_cache

    module = _load_module()
    payload = json.loads(CACHE.read_text())
    payload["case"]["water_depth_m"] = np.int32(1500)
    _validate_cache(payload, module)
    for bad in (np.timedelta64(15), np.True_, None, "15.082875", complex(15.082875, 0)):
        payload = json.loads(CACHE.read_text())
        payload["external_pressure_mpa"] = bad
        with pytest.raises(ValueError):
            _validate_cache(payload, module)


def _digitalmodel_imports(path):
    """Module files (not packages) a file imports by absolute ``digitalmodel`` imports, at any depth."""
    import ast

    src = REPO_ROOT / "src"
    found = set()
    for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
        names = []
        if isinstance(node, ast.ImportFrom) and node.level == 0 and (node.module or "").startswith("digitalmodel"):
            names = [node.module] + [f"{node.module}.{alias.name}" for alias in node.names]
        elif isinstance(node, ast.Import):
            names = [alias.name for alias in node.names if alias.name.startswith("digitalmodel")]
        for name in names:
            base = src.joinpath(*name.split("."))
            # Package __init__ files load at collection, which the record does not see.
            if base.with_suffix(".py").is_file():
                found.add(base.with_suffix(".py").relative_to(REPO_ROOT).as_posix())
    return found


def test_workflow_source_record_matches_router_imports():
    """The fast gate runs this workflow's reference test when a file in its record changes.

    Each module the router imports must be in the record, and each ``common/``
    module in the record must be imported by some file of the record (a stale
    entry left ``common/_screening.py`` in place of ``common/validate.py``)."""
    record = json.loads((REPO_ROOT / "scripts/ci/workflow_sources.json").read_text(encoding="utf-8"))
    entry = set(record["workflows"]["wall-thickness-quickcheck"])
    router = "src/digitalmodel/structural/wall_thickness_quickcheck.py"
    assert router in entry
    assert _digitalmodel_imports(REPO_ROOT / router) <= entry
    imported = set().union(*(_digitalmodel_imports(REPO_ROOT / f) for f in entry if f.endswith(".py")))
    stale = {f for f in entry if f.startswith("src/digitalmodel/common/") and f not in imported}
    assert not stale, f"record lists modules nothing in it imports: {sorted(stale)}"


@pytest.mark.parametrize("branch,minimum", [("with_arrestors", 17.001), ("without_arrestors", 25.501)])
def test_router_refuses_unsafe_minimum_between_sweep_points(tmp_path, branch, minimum):
    module = _load_module()
    payload = module.run_from_cache()
    # At 25.501 mm, propagation U = 15.082875 * 1.311 /
    # (35 * 0.96 * 448 * (22.501 / 323.9)**2.5) = 1.032743.
    assert not module.engine_wall_passes(minimum, branch == "without_arrestors")
    payload["selection"][branch]["nonstandard_minimum_wall_mm"] = minimum
    with pytest.raises(ValueError, match="minimum"):
        _route(tmp_path, payload)
    assert not list(tmp_path.glob("out.*"))


def test_router_rejects_overstated_minimum_in_same_sweep_interval(tmp_path):
    module = _load_module()
    payload = module.run_from_cache()
    # 17.450 / 17.102 - 1 = 2.035%. Even 0.001 mm less still passes.
    assert module.engine_wall_passes(17.449, False)
    payload["selection"]["with_arrestors"]["nonstandard_minimum_wall_mm"] = 17.450
    with pytest.raises(ValueError, match="minimum"):
        _route(tmp_path, payload)


@pytest.mark.parametrize("change", ["label", "omission"])
def test_cached_schedule_must_match_example_series(tmp_path, change):
    module = _load_module()
    payload = module.run_from_cache()
    if change == "label":
        # 0.688 * 25.4 = 17.475 mm rounded, but SCH 60 is 0.562 * 25.4 = 14.275 mm.
        module.find_sweep_point(payload, 17.475)["standard_labels"] = ["SCH 60"]
        payload["selection"]["with_arrestors"]["selected_standard_label"] = "SCH 60"
    else:
        # Removing the first passing wall (28.575 mm) would select 33.325 mm.
        payload["standard_walls"] = [w for w in payload["standard_walls"] if w["wall_mm"] != 28.575]
        payload["selection"]["without_arrestors"] = module.select_standard_wall(
            payload, include_propagation=True, nonstandard_minimum_mm=25.793)
    with pytest.raises(ValueError):
        _route(tmp_path, payload)
    assert not list(tmp_path.glob("out.*"))
