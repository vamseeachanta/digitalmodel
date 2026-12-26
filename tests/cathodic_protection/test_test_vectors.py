"""Run the cathodic-protection YAML test vectors against the public API (#2213).

``tests/fixtures/test_vectors/cathodic_protection/*.yaml`` were read by
nothing before this file. Each vector file has ``worked_examples`` with
``description`` / ``inputs`` / ``outputs`` / ``use_as_test`` (there is no
``function`` key), so every file is mapped here by *output key*: the
``_MAPPINGS`` table names, per file and per output key, the callable that
turns the example's ``inputs`` into that output. Numeric outputs are asserted
within the example's ``tolerance`` (absolute; falls back to the file-level
``outputs[0].tolerance``, then to 1e-3 relative); integer outputs exactly.

Vector files revised by #2213 carry a ``revision_note`` explaining which
expected values were re-derived and why.
"""

from __future__ import annotations

import json
import math
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any, Callable

import pytest
import yaml

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection import api_rp_1632, dnv_rp_b401, iso_15589_2
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
    Climate,
    DepthBand,
    DesignPhase,
    PaintCategory,
    coating_breakdown_constants,
    design_current_density,
    design_driving_voltage,
)
from digitalmodel.cathodic_protection.dnv_rp_f103 import (
    protected_length as f103_protected_length,
)
# fuel_system_cp no longer re-exports the criterion (#2247: check_protection deleted).
from digitalmodel.cathodic_protection.api_rp_1632 import (
    PROTECTION_POTENTIAL_CSE as FUEL_PROTECTION_POTENTIAL_CSE,
)
from digitalmodel.cathodic_protection.fuel_system_cp import (
    COATING_BREAKDOWN_FACTOR,
    CoatingType,
    FuelPipeSegment,
    effective_bare_area,
    pipe_surface_area,
)

VECTOR_DIR = Path(__file__).resolve().parents[1] / "fixtures" / "test_vectors" / "cathodic_protection"
_RECORDER_DIR = Path(__file__).resolve().parent  # holds _vector_read_recorder.py
B401_EDITION = "2021"
F103_EDITION = "2010"

Resolver = Callable[[dict[str, Any]], Any]


# ---------------------------------------------------------------------------
# Per-file resolvers: output key -> callable(inputs) -> value
# ---------------------------------------------------------------------------


def _b401_current_demand(i: dict[str, Any]) -> float:
    if "climate" in i:
        # Table 10-1 / 10-2 lookup path.
        density = design_current_density(
            Climate(i["climate"]), DepthBand(i["depth_band"]), DesignPhase(i["phase"]),
            edition=i["edition"],
        ).value
    else:
        density = i["current_density_A_m2"]
    return dnv_rp_b401.current_demand(
        i["surface_area_m2"], density, i["breakdown_factor"], edition=B401_EDITION
    )


def _b401_breakdown(i: dict[str, Any]) -> float:
    if "category" in i:
        a, b = coating_breakdown_constants(
            PaintCategory(i["category"]), DepthBand(i["depth_band"]), edition=i["edition"]
        )
        return dnv_rp_b401.coating_breakdown_factor(a.value, b.value, i["t_years"], edition=B401_EDITION)
    return dnv_rp_b401.coating_breakdown_factor(i["a"], i["b"], i["t_years"], edition=B401_EDITION)


def _b401_resistance(i: dict[str, Any]) -> float:
    if "exposed_area_m2" in i:
        return kernel.short_flush_or_bracelet(i["rho"], i["exposed_area_m2"])
    return dnv_rp_b401.anode_resistance_slender_standoff(
        i["rho"], i["L_a"], i["r_a"], proximity_factor=i.get("proximity_factor", 1.0),
        edition=B401_EDITION,
    )


def _fuel_segment(i: dict[str, Any]) -> FuelPipeSegment:
    return FuelPipeSegment(
        segment_id="vector",
        length_m=i["length_m"],
        outer_diameter_m=i["outer_diameter_m"],
        coating_type=CoatingType[i["coating_type"]],
        soil_resistivity_ohm_m=i.get("soil_resistivity_ohm_m", 50.0),
    )


def _fuel_final_factor(i: dict[str, Any]) -> float:
    # effective_bare_area / pipe_surface_area on a unit segment isolates
    # min(f_initial + 0.01 * years, 1.0) without re-implementing it here.
    segment = FuelPipeSegment(
        segment_id="unit",
        length_m=1.0,
        outer_diameter_m=1.0 / math.pi,
        coating_type=CoatingType[i["coating_type"]],
        soil_resistivity_ohm_m=50.0,
    )
    return effective_bare_area(segment, years=i["years"]) / pipe_surface_area(segment)


_MAPPINGS: dict[str, dict[str, Resolver]] = {
    "anode_count_b401.yaml": {
        "anode_count": lambda i: dnv_rp_b401.number_of_anodes(
            i["total_mass_kg"], i["anode_net_mass_kg"], i["round_to_even"], edition=B401_EDITION
        ),
    },
    "anode_mass_b401.yaml": {
        "anode_mass_kg": lambda i: dnv_rp_b401.anode_mass_requirement(
            i["I_mean_A"], i["T_design_years"], i["E_capacity"], i["u_f"], edition=B401_EDITION
        ),
    },
    "anode_resistance_b401.yaml": {
        "resistance_ohm": _b401_resistance,
    },
    "api_rp_1632_underground.yaml": {
        "resistance_ohm": lambda i: api_rp_1632.anode_resistance_vertical_rod(i["rho"], i["L"], i["d"]),
        "driving_voltage_V": lambda i: api_rp_1632.anode_driving_voltage(i["anode_type"]),
        "current_per_anode_A": lambda i: api_rp_1632.current_per_anode(
            i["anode_type"], i["rho"], i["L"], i["d"]
        ),
        "current_demand_A": lambda i: api_rp_1632.current_demand(
            i["surface_area_m2"], i["current_density_mA_m2"]
        ),
        "anode_count": lambda i: api_rp_1632.number_of_anodes(
            i["surface_area_m2"], i["current_density_mA_m2"], i["anode_type"], i["rho"], i["L"], i["d"]
        ),
        "life_years": lambda i: api_rp_1632.anode_life_years(
            i["W_anode_kg"], i["anode_type"], i["I_per_anode_A"]
        ),
    },
    "coating_breakdown_b401.yaml": {
        "breakdown_factor": _b401_breakdown,
    },
    "current_demand_b401.yaml": {
        "current_demand_A": _b401_current_demand,
    },
    "fuel_system_cp.yaml": {
        "effective_bare_area_m2": lambda i: effective_bare_area(_fuel_segment(i), years=i["years"]),
        "breakdown_factors": lambda i: {
            name: COATING_BREAKDOWN_FACTOR[CoatingType[name]] for name in i["coating_types"]
        },
        "final_factor": _fuel_final_factor,
        "criterion_v_cse": lambda i: FUEL_PROTECTION_POTENTIAL_CSE,
    },
    "iso_15589_2_pipeline.yaml": {
        "current_density_mA_m2": lambda i: iso_15589_2.initial_current_density(i["T_seawater_C"]),
        "breakdown_factor": lambda i: iso_15589_2.coating_breakdown_factor(
            i["fc_i"], i["fc_f"], i["t_years"], i["T_design_years"]
        ),
        "current_demand_A": lambda i: iso_15589_2.pipeline_current_demand(
            i["D"], i["L"], i["fc"], i["ic_mA_m2"]
        ),
        "resistance_ohm": lambda i: iso_15589_2.anode_resistance(i["rho"], i["L_a"], i["r_a"]),
        "output_current_A": lambda i: iso_15589_2.anode_output_current(
            i["R_a"], i["E_anode_V"], i["E_struct_V"]
        ),
        "anode_mass_kg": lambda i: iso_15589_2.anode_mass_requirement(
            i["I_mean_A"], i["T_design_years"], i["E_capacity"], i["u_f"]
        ),
    },
    "protected_length_f103.yaml": {
        "protected_length_m": lambda i: f103_protected_length(
            i["delta_E_me"], i["WT"], i["D"], i["rho_me"], i["f_cf"], i["i_cm"], edition=F103_EDITION
        ),
    },
    "sacrificial_anode_b401.yaml": {
        "net_mass_kg": lambda i: kernel.anode_mass(i["I_c"], i["T"], i["epsilon"], i["u"]),
        "anode_count": lambda i: kernel.anode_count(
            i["m_total"] if "m_total" in i else kernel.anode_mass(i["I_c"], i["T"], i["epsilon"], i["u"]),
            i["m_anode"],
        ),
        "resistance_ohm": lambda i: kernel.short_flush_or_bracelet(i["rho"], i["A"]),
        "bracelet_resistance_ohm": lambda i: kernel.short_flush_or_bracelet(i["rho"], i["A_bracelet"]),
        "driving_voltage_V": lambda i: design_driving_voltage(
            AnodeMaterial(i["material"]), edition=i["edition"],
            environment=AnodeEnvironment(i["environment"]),
        ).value,
        "current_output_A": lambda i: kernel.anode_current_output(i["E_c"] - i["E_a"], i["R_a"]),
        "current_per_anode_A": lambda i: kernel.anode_current_output(
            i["E_c"] - i["E_a"], kernel.short_flush_or_bracelet(i["rho"], i["A_bracelet"])
        ),
    },
}


# ---------------------------------------------------------------------------
# Collection
# ---------------------------------------------------------------------------


# Vector files in VECTOR_DIR that use a different schema and are run by their own
# test file, so they are not mapped here. Each must still exist with its runner.
_OWN_RUNNER: dict[str, str] = {
    # #5885 (#161): closed-form B401/F103 vectors keyed by example id.
    "closed_form_b401.yaml": "test_closed_form_b401_vectors_161.py",
}


def _load_vectors() -> list[tuple[str, dict[str, Any]]]:
    files = sorted(p for p in VECTOR_DIR.glob("*.yaml") if p.name not in _OWN_RUNNER)
    assert files, f"no vector files under {VECTOR_DIR}"
    return [(path.name, yaml.safe_load(path.read_text(encoding="utf-8"))) for path in files]


_VECTORS = _load_vectors()


def _example_cases() -> list[pytest.param]:
    cases = []
    for name, data in _VECTORS:
        default_tol = (data.get("outputs") or [{}])[0].get("tolerance")
        for idx, example in enumerate(data.get("worked_examples", [])):
            if not example.get("use_as_test", False):
                continue
            tol = example.get("tolerance", default_tol)
            for key, expected in example["outputs"].items():
                cases.append(
                    pytest.param(
                        name, example["inputs"], key, expected, tol,
                        id=f"{name}::{idx}::{key}",
                    )
                )
    return cases


def _assert_close(actual: Any, expected: Any, tol: float | None) -> None:
    if isinstance(expected, bool) or isinstance(expected, int) and not isinstance(actual, float):
        assert actual == expected
    elif isinstance(expected, dict):
        assert set(actual) == set(expected)
        for k, v in expected.items():
            _assert_close(actual[k], v, tol)
    elif tol is None:
        assert actual == pytest.approx(expected, rel=1e-3)
    elif tol == 0:
        assert actual == pytest.approx(expected, abs=0.0)
    else:
        assert actual == pytest.approx(expected, abs=tol)


def _enabled_ids(yaml_path: Path) -> set[str]:
    """Example ids marked ``use_as_test`` in a keyed vector file, read from the YAML itself."""
    data = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
    examples = data["worked_examples"]
    assert all("id" in ex for ex in examples), f"{yaml_path.name}: a worked example has no id"
    # Ids are compared as text with the recorder's report, so each id must be a string or
    # an integer (not a bool) and unique as text across all records: 1 and "1" are
    # ambiguous (#5896 review round 5), and so is an id used twice.
    ids = [ex["id"] for ex in examples]
    bad = [i for i in ids if isinstance(i, bool) or not isinstance(i, (str, int))]
    assert not bad, f"{yaml_path.name}: example ids must be strings or integers: {bad!r}"
    texts = [str(i) for i in ids]
    clashes = sorted({t for t in texts if texts.count(t) > 1})
    assert not clashes, f"{yaml_path.name}: example ids are ambiguous as text: {clashes}"
    return {ex["id"] for ex in examples if ex.get("use_as_test", False)}


def _executed_vector_reads(yaml_path: Path, runner: Path) -> tuple[int, dict]:
    """Run ``runner`` under pytest and return (exit code, recorder result).

    The ``_vector_read_recorder`` plugin checks that the runner's ``VECTORS`` is
    the YAML-backed mapping of ``yaml_path`` and logs the ids its collected tests
    read while they run (#5896 review round 2), keeping only reads made inside a
    test function whose call passed (round 4), not by hooks or fixtures run during
    that call (round 5). A runner whose file holds no
    tests, such as a comment-only one, collects nothing: pytest exit code 5. A
    runner that fails to import is a collection error (exit code 2), and that
    fails the assertion below like any other non-zero code.
    """
    with tempfile.TemporaryDirectory() as tmp:
        out = Path(tmp) / "reads.json"
        env = dict(os.environ,
                   VECTOR_RECORDER_YAML=str(yaml_path.resolve()),
                   VECTOR_RECORDER_RUNNER=str(runner.resolve()),
                   VECTOR_RECORDER_OUT=str(out))
        env["PYTHONPATH"] = os.pathsep.join(
            p for p in (str(_RECORDER_DIR), env.get("PYTHONPATH", "")) if p)
        proc = subprocess.run(
            [sys.executable, "-m", "pytest", "-q", "-o", "addopts=", "-p", "no:cacheprovider",
             "-p", "_vector_read_recorder", runner.name],
            cwd=runner.parent, env=env, capture_output=True, text=True, timeout=300,
        )
        # Exit code 5 means "no tests collected"; anything else but 0 is a failure.
        assert proc.returncode in (0, 5), (
            f"running {runner.name} failed ({proc.returncode}):\n{proc.stdout}{proc.stderr}"
        )
        result = json.loads(out.read_text(encoding="utf-8")) if out.is_file() else {}
    return proc.returncode, result


def _assert_runner_covers(yaml_path: Path, runner: Path) -> None:
    """The runner's tests, when run, read exactly the enabled example ids of ``yaml_path``."""
    assert yaml_path.is_file(), f"missing vector file {yaml_path}"
    assert runner.is_file(), f"missing runner {runner}"
    # The recorder reports ids as strings (JSON), so compare them as strings.
    enabled = set(map(str, _enabled_ids(yaml_path)))
    assert enabled, f"{yaml_path.name} has no enabled (use_as_test) examples"
    code, result = _executed_vector_reads(yaml_path, runner)
    assert code != 5, f"{runner.name} collects no tests"
    assert result, f"{runner.name}: the read recorder wrote no result"
    assert result["error"] is None, result["error"]
    used = set(result["reads"])
    missing = enabled - used
    assert not missing, f"{yaml_path.name} ids not used by any collected test: {sorted(missing)}"
    unknown = used - enabled
    assert not unknown, f"{runner.name} reads ids that are not enabled in the YAML: {sorted(unknown)}"


# Two-example fixture and loader from the #5896 round 2 review repro.
_AB_YAML = "worked_examples: [{id: A, use_as_test: true}, {id: B, use_as_test: true}]\n"
_AB_LOADER = (
    "import yaml\nfrom pathlib import Path\n"
    'VECTORS = {ex["id"]: ex for ex in yaml.safe_load(\n'
    '    Path(__file__).with_name("v.yaml").read_text()\n'
    ')["worked_examples"]}\n\n\n'
)


class TestVectorFiles:
    def test_every_vector_file_is_mapped(self):
        """Every YAML under the vector directory has a resolver table here."""
        assert {name for name, _ in _VECTORS} == set(_MAPPINGS)

    @pytest.mark.parametrize("name,runner", sorted(_OWN_RUNNER.items()))
    def test_unmapped_file_has_its_own_runner(self, name, runner):
        """A file left out of _MAPPINGS is run, example by example, by its named test.

        Naming the file is not enough (#5892 review): the runner must collect tests
        that between them use every enabled example id in the YAML.
        """
        _assert_runner_covers(VECTOR_DIR / name, Path(__file__).with_name(runner))

    def test_own_runner_guard_rejects_comment_only_runner(self, tmp_path):
        """Regression (#5892 review): a runner that only names the YAML in a comment fails."""
        name, runner = next(iter(sorted(_OWN_RUNNER.items())))
        yaml_copy = tmp_path / name
        yaml_copy.write_text((VECTOR_DIR / name).read_text(encoding="utf-8"), encoding="utf-8")
        fake = tmp_path / runner
        fake.write_text(f"# {name}\n", encoding="utf-8")
        with pytest.raises(AssertionError, match="collects no tests"):
            _assert_runner_covers(yaml_copy, fake)

    def test_own_runner_guard_rejects_partial_runner(self, tmp_path):
        """A runner whose collected tests skip an enabled example id fails."""
        name, runner = next(iter(sorted(_OWN_RUNNER.items())))
        yaml_copy = tmp_path / name
        yaml_copy.write_text((VECTOR_DIR / name).read_text(encoding="utf-8"), encoding="utf-8")
        first, *rest = sorted(_enabled_ids(yaml_copy), key=str)  # ids may mix int and str
        assert rest, "the fixture needs two or more enabled examples for this check"
        fake = tmp_path / runner
        fake.write_text(
            f"# {name}\nimport yaml\nfrom pathlib import Path\n"
            f"VECTORS = {{ex['id']: ex for ex in yaml.safe_load(\n"
            f"    Path(__file__).with_name({name!r}).read_text())['worked_examples']}}\n\n\n"
            f"def test_one():\n    assert VECTORS[{first!r}]\n\n\n"
            f"def helper_not_collected():\n    return VECTORS[{rest[0]!r}]\n",
            encoding="utf-8",
        )
        with pytest.raises(AssertionError, match="not used by any collected test"):
            _assert_runner_covers(yaml_copy, fake)

    @pytest.mark.parametrize("body,match", [
        # Round 2 review, case 1: a dictionary not loaded from the YAML.
        pytest.param(
            'VECTORS = {"A": 1, "B": 2}\n\n\ndef test_one():\n'
            '    assert VECTORS["A"] + VECTORS["B"] == 3\n',
            "not the YAML-backed mapping", id="unrelated-dict"),
        # Case 2: an uncollected class method with the same name as the test.
        pytest.param(
            _AB_LOADER + 'def test_one():\n    assert VECTORS["A"]\n\n\n'
            'class Helper:\n    def test_one(self):\n        assert VECTORS["B"]\n',
            r"not used by any collected test: \['B'\]", id="uncollected-method"),
        # Case 3: a nested function the test never calls.
        pytest.param(
            _AB_LOADER + 'def test_one():\n    assert VECTORS["A"]\n\n'
            '    def unused():\n        return VECTORS["B"]\n',
            r"not used by any collected test: \['B'\]", id="uncalled-nested"),
        # Case 4: a write to B, which reads nothing.
        pytest.param(
            _AB_LOADER + 'def test_one():\n    assert VECTORS["A"]\n    VECTORS["B"] = {}\n',
            r"not used by any collected test: \['B'\]", id="write-not-read"),
        # Round 3 review, point 1: an empty mapping, where get() misses return None.
        pytest.param(
            'VECTORS = {}\n\n\ndef test_one():\n'
            '    assert VECTORS.get("A") is None\n    assert VECTORS.get("B") is None\n',
            r"VECTORS lacks enabled ids: \['A', 'B'\]", id="empty-mapping"),
        # Point 1 variant: B deleted, then a failed lookup of B.
        pytest.param(
            "import pytest\n" + _AB_LOADER + 'def test_one():\n    assert VECTORS["A"]\n'
            '    del VECTORS["B"]\n    assert VECTORS.get("B") is None\n'
            '    with pytest.raises(KeyError):\n        VECTORS["B"]\n',
            r"not used by any collected test: \['B'\]", id="deleted-then-missed"),
        # Point 2: B replaced by a new value, then the replacement read.
        pytest.param(
            _AB_LOADER + 'def test_one():\n    assert VECTORS["A"]\n'
            '    VECTORS["B"] = {}\n    assert VECTORS["B"] == {}\n',
            r"not used by any collected test: \['B'\]", id="replaced-then-read"),
        # Round 3 note: a runner that fails to import exits 2, not 5, and is rejected.
        pytest.param(
            "import module_that_does_not_exist_5896\n" + _AB_LOADER
            + 'def test_one():\n    assert VECTORS["A"] and VECTORS["B"]\n',
            r"running test_runner\.py failed \(2\)", id="import-error"),
    ])
    def test_own_runner_guard_counts_only_executed_reads(self, tmp_path, body, match):
        """Regression (#5896 review round 2): only keys read while the tests run count."""
        yaml_path = tmp_path / "v.yaml"
        yaml_path.write_text(_AB_YAML, encoding="utf-8")
        runner = tmp_path / "test_runner.py"
        runner.write_text(body, encoding="utf-8")
        with pytest.raises(AssertionError, match=match):
            _assert_runner_covers(yaml_path, runner)

    @pytest.mark.parametrize("conftest,body,match", [
        # Round 4 review, point 1: only a skip condition reads B; test_a passes.
        pytest.param(
            "", "import pytest\n" + _AB_LOADER + 'def test_a():\n    assert VECTORS["A"]\n\n\n'
            "@pytest.mark.skipif(\"'inputs' not in VECTORS['B']\", reason='no inputs')\n"
            "def test_b():\n    assert False\n",
            r"not used by any collected test: \['B'\]", id="skip-condition-reads-b"),
        # Point 1 variant: the only test is skipped by a condition that reads both.
        pytest.param(
            "", "import pytest\n" + _AB_LOADER
            + "@pytest.mark.skipif(\"VECTORS['A'] and VECTORS['B']\", reason='x')\n"
            "def test_b():\n    assert False\n",
            r"not used by any collected test: \['A', 'B'\]", id="skipped-only"),
        # Point 1 variant: a conftest hook reads B outside any test.
        pytest.param(
            "def pytest_runtestloop(session):\n"
            '    assert session.items[0].module.VECTORS["B"]\n',
            _AB_LOADER + 'def test_a():\n    assert VECTORS["A"]\n',
            r"not used by any collected test: \['B'\]", id="hook-outside-item"),
        # A test that reads B and then skips itself, or reads B and xfails.
        pytest.param(
            "", "import pytest\n" + _AB_LOADER + 'def test_a():\n    assert VECTORS["A"]\n\n\n'
            'def test_b():\n    assert VECTORS["B"]\n    pytest.skip("later")\n',
            r"not used by any collected test: \['B'\]", id="read-then-skip"),
        pytest.param(
            "", "import pytest\n" + _AB_LOADER + 'def test_a():\n    assert VECTORS["A"]\n\n\n'
            '@pytest.mark.xfail(reason="x")\ndef test_b():\n    assert not VECTORS["B"]\n',
            r"not used by any collected test: \['B'\]", id="read-then-xfail"),
        # A fixture (setup) read of B: only the test call itself counts.
        pytest.param(
            "", "import pytest\n" + _AB_LOADER + "@pytest.fixture\ndef b():\n"
            '    return VECTORS["B"]\n\n\ndef test_a(b):\n    assert VECTORS["A"]\n',
            r"not used by any collected test: \['B'\]", id="fixture-read"),
        # Round 5 review, point 1: a hook implementation reads B during the passing call.
        pytest.param(
            "def pytest_pyfunc_call(pyfuncitem):\n"
            '    assert pyfuncitem.module.VECTORS["B"]\n',
            _AB_LOADER + 'def test_a():\n    assert VECTORS["A"]\n',
            r"not used by any collected test: \['B'\]", id="hook-during-call"),
        # Point 1 variant: a fixture set up during the call reads B; the test drops it.
        pytest.param(
            "", "import pytest\n" + _AB_LOADER + "@pytest.fixture\ndef b():\n"
            '    return VECTORS["B"]\n\n\ndef test_a(request):\n'
            '    request.getfixturevalue("b")\n    assert VECTORS["A"]\n',
            r"not used by any collected test: \['B'\]", id="getfixturevalue-in-call"),
        # Round 6 review, point 2: a fixture's thread reads B while the test call waits.
        pytest.param(
            "", "import threading\nimport pytest\n" + _AB_LOADER
            + "@pytest.fixture\ndef worker():\n    go = threading.Event()\n\n"
            "    def read_b():\n        go.wait()\n        assert VECTORS['B']\n\n"
            "    t = threading.Thread(target=read_b)\n    t.start()\n    return go, t\n\n\n"
            "def test_a(worker):\n    go, t = worker\n    go.set()\n    t.join()\n"
            '    assert VECTORS["A"]\n',
            r"not used by any collected test: \['B'\]", id="fixture-thread"),
        # Round 7 variant: the task's fixture is set up during the call (inside a hook).
        pytest.param(
            "", "import asyncio\nimport pytest\n" + _AB_LOADER
            + "@pytest.fixture\ndef loop():\n    loop = asyncio.new_event_loop()\n\n"
            "    async def read_b():\n        assert VECTORS['B']\n\n"
            "    task = loop.create_task(read_b())\n    yield loop\n    task.result()\n"
            "    loop.close()\n\n\n"
            'def test_a(request):\n    loop = request.getfixturevalue("loop")\n'
            "    loop.run_until_complete(asyncio.sleep(0))\n    assert VECTORS['A']\n",
            r"not used by any collected test: \['B'\]", id="getfixturevalue-task"),
    ])
    def test_own_runner_guard_counts_only_passing_calls(self, tmp_path, conftest, body, match):
        """Regression (#5896 review round 4): a read counts only inside a test call that passes."""
        yaml_path = tmp_path / "v.yaml"
        yaml_path.write_text(_AB_YAML, encoding="utf-8")
        if conftest:
            (tmp_path / "conftest.py").write_text(conftest, encoding="utf-8")
        runner = tmp_path / "test_runner.py"
        runner.write_text(body, encoding="utf-8")
        with pytest.raises(AssertionError, match=match):
            _assert_runner_covers(yaml_path, runner)

    @pytest.mark.parametrize("yaml_text,body", [
        pytest.param(_AB_YAML, _AB_LOADER + 'def test_a():\n    assert VECTORS["A"]\n\n\n'
                     'def test_b():\n    assert VECTORS.get("B")\n', id="ab"),
        # Unusual inputs: a NaN field, and integer ids read with NumPy integer keys.
        pytest.param(_AB_YAML.replace("id: A,", "id: A, x: .nan,"),
                     _AB_LOADER + 'def test_ab():\n    assert VECTORS["A"] and VECTORS["B"]\n',
                     id="nan-field"),
        pytest.param(_AB_YAML.replace("id: A", "id: 1").replace("id: B", "id: 2"),
                     "import numpy as np\n" + _AB_LOADER
                     + "def test_ab():\n    assert VECTORS[np.int32(1)] and VECTORS.get(np.int64(2))\n",
                     id="int-ids-numpy-keys"),
        # Round 5: the wrapped test callable may be a bound method.
        pytest.param(_AB_YAML, _AB_LOADER + "class TestAB:\n    def test_ab(self):\n"
                     '        assert VECTORS["A"] and VECTORS["B"]\n', id="class-method"),
        # Round 7: an asyncio task the test function itself starts still earns credit.
        pytest.param(_AB_YAML, "import asyncio\n" + _AB_LOADER
                     + "def test_ab():\n    async def read_b():\n        return VECTORS['B']\n\n"
                     "    assert asyncio.run(read_b()) and VECTORS['A']\n", id="own-asyncio-task"),
    ])
    def test_own_runner_guard_accepts_complete_runner(self, tmp_path, yaml_text, body):
        """A fixture passes when the running tests read every enabled id."""
        (tmp_path / "v.yaml").write_text(yaml_text, encoding="utf-8")
        runner = tmp_path / "test_runner.py"
        runner.write_text(body, encoding="utf-8")
        _assert_runner_covers(tmp_path / "v.yaml", runner)

    def test_own_runner_guard_rejects_example_without_id(self, tmp_path):
        """A worked example with no id fails with a named error, not a bare KeyError."""
        (tmp_path / "v.yaml").write_text(_AB_YAML.replace("id: A, ", ""), encoding="utf-8")
        runner = tmp_path / "test_runner.py"
        runner.write_text("def test_a():\n    pass\n", encoding="utf-8")
        with pytest.raises(AssertionError, match="a worked example has no id"):
            _assert_runner_covers(tmp_path / "v.yaml", runner)

    @pytest.mark.parametrize("yaml_text,match", [
        # Round 5 review, point 2: integer 1 and string "1" are both "1" as text.
        pytest.param('worked_examples: [{id: 1, use_as_test: true}, {id: "1", use_as_test: true}]\n',
                     r"ambiguous as text: \['1'\]", id="int-and-str"),
        # Point 2 variant: only the string id is enabled; reading the integer one must not pass.
        pytest.param('worked_examples: [{id: 1, use_as_test: false}, {id: "1", use_as_test: true}]\n',
                     r"ambiguous as text: \['1'\]", id="disabled-int-enabled-str"),
        pytest.param(_AB_YAML.replace("id: B", "id: A"), r"ambiguous as text: \['A'\]",
                     id="duplicate-id"),
        # Unusual ids: a bool (equal to 1 in Python) and a NaN.
        pytest.param(_AB_YAML.replace("id: A", "id: true"), "must be strings or integers",
                     id="bool-id"),
        pytest.param(_AB_YAML.replace("id: A", "id: .nan"), "must be strings or integers",
                     id="nan-id"),
    ])
    def test_own_runner_guard_rejects_ambiguous_ids(self, tmp_path, yaml_text, match):
        """Regression (#5896 review round 5): ids that collide as text are rejected."""
        (tmp_path / "v.yaml").write_text(yaml_text, encoding="utf-8")
        runner = tmp_path / "test_runner.py"
        runner.write_text(_AB_LOADER + "def test_one():\n    assert VECTORS[1]\n", encoding="utf-8")
        with pytest.raises(AssertionError, match=match):
            _assert_runner_covers(tmp_path / "v.yaml", runner)

    @pytest.mark.parametrize("yaml_text,key,match", [
        # Round 6 review, point 1: 1.0 finds the disabled integer 1, not the enabled "1.0".
        pytest.param('worked_examples: [{id: 1, use_as_test: false}, {id: "1.0", use_as_test: true}]\n',
                     "1.0", r"not used by any collected test: \['1\.0'\]", id="float-key-disabled-int"),
        # Point 1 variant: an equal key of another type reads the enabled integer 1.
        pytest.param('worked_examples: [{id: 1, use_as_test: true}, {id: "1.0", use_as_test: false}]\n',
                     "1.0", None, id="float-key-enabled-int"),
        pytest.param('worked_examples: [{id: 1, use_as_test: true}, {id: 2, use_as_test: true}]\n',
                     "np.float64(1.0)] and VECTORS[np.int32(2)", None, id="numpy-keys"),
    ])
    def test_own_runner_guard_credits_the_record_id(self, tmp_path, yaml_text, key, match):
        """Regression (#5896 review round 6, point 1): a read is credited to the id of the
        record it returned, not to the key the caller used."""
        (tmp_path / "v.yaml").write_text(yaml_text, encoding="utf-8")
        runner = tmp_path / "test_runner.py"
        runner.write_text("import numpy as np\n" + _AB_LOADER
                          + f"def test_one():\n    assert VECTORS[{key}]\n", encoding="utf-8")
        if match is None:
            _assert_runner_covers(tmp_path / "v.yaml", runner)
        else:
            with pytest.raises(AssertionError, match=match):
                _assert_runner_covers(tmp_path / "v.yaml", runner)

    @pytest.mark.parametrize("conftest,extra", [
        # Round 5 review, point 1: a conftest hook reads the radius record in each call.
        pytest.param("def pytest_pyfunc_call(pyfuncitem):\n"
                     '    assert pyfuncitem.module.VECTORS["equivalent_radius_1"]\n', "",
                     id="hook"),
        # Round 7 review: a fixture's asyncio task reads it while a passing test runs the loop.
        pytest.param("import asyncio\nimport pytest\n\n\n"
                     "@pytest.fixture\ndef loop(request):\n"
                     "    loop = asyncio.new_event_loop()\n\n    async def background():\n"
                     '        assert request.module.VECTORS["equivalent_radius_1"]\n\n'
                     "    task = loop.create_task(background())\n    yield loop\n"
                     "    task.result()\n    loop.close()\n",
                     "\n\ndef test_loop(loop):\n    import asyncio\n"
                     "    loop.run_until_complete(asyncio.sleep(0))\n", id="fixture-task"),
        # Round 8 review: a deep copy of the recording mapping, read by a passing test.
        pytest.param("", "\n\nimport copy\n\n\n"
                     "@pytest.fixture\ndef copied():\n"
                     "    clone = copy.deepcopy(VECTORS)\n"
                     '    assert clone["equivalent_radius_1"] is not VECTORS["equivalent_radius_1"]\n'
                     "    return clone\n\n\ndef test_copy(copied):\n"
                     '    assert copied["equivalent_radius_1"]\n', id="deepcopy"),
        # The same with a shallow copy, which shares the record objects themselves.
        pytest.param("", "\n\nimport copy\n\n\ndef test_copy():\n"
                     '    assert copy.copy(VECTORS)["equivalent_radius_1"]\n', id="shallow-copy"),
        # Round 8 review: a fixture set up during the call reads it through an
        # asyncio.Runner the test entered, so the read runs in a copy of the test's context.
        pytest.param("", "\n\nimport asyncio\n\n_RUNNERS = []\n\n\n"
                     "@pytest.fixture\ndef probe():\n"
                     "    async def read():\n"
                     '        assert VECTORS["equivalent_radius_1"]\n\n'
                     "    _RUNNERS[-1].run(read())\n\n\ndef test_probe(request):\n"
                     "    with asyncio.Runner() as runner:\n        _RUNNERS.append(runner)\n"
                     '        request.getfixturevalue("probe")\n', id="fixture-runner"),
    ])
    def test_own_runner_guard_rejects_hook_covering_renamed_test(self, tmp_path, conftest, extra):
        """Regression (#5896 review rounds 5, 7 and 8): the real runner with its radius test
        renamed fails even when a conftest hook, a fixture's asyncio task, a passing
        test reading a copy of the mapping, or a fixture running its read through the
        test's asyncio.Runner reads that id."""
        name, runner = next(iter(sorted(_OWN_RUNNER.items())))
        fixture = tmp_path / "fixtures" / "test_vectors" / "cathodic_protection" / name
        fixture.parent.mkdir(parents=True)
        fixture.write_text((VECTOR_DIR / name).read_text(encoding="utf-8"), encoding="utf-8")
        source = Path(__file__).with_name(runner).read_text(encoding="utf-8")
        assert "def test_equivalent_radius(" in source
        copy = tmp_path / "cp" / runner  # parents[1] of the copy is tmp_path, as in the runner
        copy.parent.mkdir()
        copy.write_text(source.replace("def test_equivalent_radius(", "def helper_equivalent_radius(")
                        + extra, encoding="utf-8")
        (copy.parent / "conftest.py").write_text(conftest, encoding="utf-8")
        with pytest.raises(AssertionError, match=r"not used by any collected test: \['equivalent_radius_1'\]"):
            _assert_runner_covers(fixture, copy)

    @pytest.mark.parametrize("name,data", _VECTORS, ids=[n for n, _ in _VECTORS])
    def test_schema(self, name, data):
        assert data["category"] == "cathodic_protection"
        assert data["legal_scan_passed"] is True
        examples = data["worked_examples"]
        assert examples, f"{name} has no worked examples"
        for example in examples:
            assert set(example) >= {"description", "inputs", "outputs", "use_as_test"}
            for key in example["outputs"]:
                assert key in _MAPPINGS[name], f"{name}: no resolver for output {key!r}"

    @pytest.mark.parametrize("name,inputs,key,expected,tol", _example_cases())
    def test_worked_example(self, name, inputs, key, expected, tol):
        actual = _MAPPINGS[name][key](inputs)
        _assert_close(actual, expected, tol)


class TestIso15589_2References:
    """#4276: the public fixture cites the 2004 edition as the module does."""

    @pytest.fixture(scope="class")
    def data(self):
        return yaml.safe_load((VECTOR_DIR / "iso_15589_2_pipeline.yaml").read_text(encoding="utf-8"))

    def test_no_stale_iso_references(self, data):
        refs = " | ".join(data["references"])
        assert "Table 1 (current densities)" not in refs
        assert "Section 5.2" not in refs
        assert "Section 7.3" not in refs

    def test_potentials_cited_to_table_1_and_6_2_2(self, data):
        refs = data["references"]
        assert any("ISO 15589-2:2004" in r and "Table 1" in r and "6.2.2" in r and "potential" in r
                   for r in refs)
        assert not any("Table 1" in r and "current densit" in r and "module basis" not in r
                       for r in refs)

    def test_current_densities_on_module_basis(self, data):
        refs = [r for r in data["references"] if "current densit" in r]
        assert refs and all("module basis" in r for r in refs)
        density_examples = [e for e in data["worked_examples"]
                            if "current_density_mA_m2" in e["outputs"]]
        assert [e["outputs"]["current_density_mA_m2"] for e in density_examples] == [150.0, 200.0, 175.0]
        assert all("module basis" in e["description"] for e in density_examples)
        # The legacy end values are the module constants.
        assert (iso_15589_2.IC_WARM, iso_15589_2.IC_COLD) == (150.0, 200.0)

    def test_no_manufacturing_clause_locators(self, data):
        """#4276 r4: 2004 sections 8.2-8.5 are anode manufacture, not design.

        Coating breakdown is 6.5; the other design steps carry no clause locator.
        """
        text = (VECTOR_DIR / "iso_15589_2_pipeline.yaml").read_text(encoding="utf-8")
        source = Path(iso_15589_2.__file__).read_text(encoding="utf-8")
        for body in (text, source):
            assert not re.search(r"(§|[Ss]ection )8\.[2-5]", body)
            assert "It was cited to 8.5" not in body
        assert any("6.5" in r and "coating breakdown" in r for r in data["references"])
        assert "6.5" in iso_15589_2.coating_breakdown_factor.__doc__

    def test_density_note_is_qualified(self):
        """#4276 r4: Fig. 2 is the mean density for exposed pipe; the final may
        equal it or be raised for storm exposure; no initial value for coated pipe."""
        source = Path(iso_15589_2.__file__).read_text(encoding="utf-8")
        assert "coated pipe" in source and "storm" in source
        assert "and the final equal to the mean" not in source
