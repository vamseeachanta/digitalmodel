"""Exercise the CLI against two local commits with synthetic calculations."""

import json
from pathlib import Path
import subprocess
import sys

import pytest

from scripts.reusable import numbers_diff

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/reusable/numbers_diff.py"
FUNCTION = "digitalmodel.sample:calculate"


@pytest.fixture
def repo(tmp_path):
    def git(*args):
        subprocess.run(["git", *args], cwd=tmp_path, check=True, capture_output=True)

    git("init", "-q")
    package = tmp_path / "src/digitalmodel"
    package.mkdir(parents=True)
    (package / "__init__.py").touch()
    (tmp_path / "pyproject.toml").touch()
    source = package / "sample.py"
    for side in ("old", "new"):
        source.write_text(
            "def calculate(old, new):\n"
            "    print('diagnostic')\n"
            f"    return {side}\n"
            "def broken():\n"
            "    return float('nan')\n"
            f"SCALE = {1 if side == 'old' else 2}\n"
            "def workability(windows, required_duration_hours, record_hours):\n"
            "    usable = [w for w in windows if w >= required_duration_hours]\n"
            "    return [SCALE * len(usable), SCALE * 100.0 * sum(usable) / record_hours]\n"
            "def pressure_test(p_d):\n"
            '    """Test pressure.\n\n    Args:\n        p_d: Design pressure [MPa].\n    """\n'
            "    return SCALE * 1.05 * 1.10 * p_d\n"
            "def seabed(density, height):\n"
            "    return SCALE * density * 9.80665 * height\n",
            encoding="utf-8",
        )
        git("add", ".")
        git("-c", "user.name=test", "-c", "user.email=test@example.invalid", "commit", "-qm", side)
    source.write_text("raise RuntimeError('dirty checkout')\n", encoding="utf-8")
    return tmp_path


def case(old, new, name="example", **kwargs):
    return dict(id=name, function=FUNCTION, inputs=dict(old=old, new=new), **kwargs)


def run(repo, cases, *args, base="HEAD^"):
    path = repo / "cases.yaml"
    text = cases if isinstance(cases, str) else json.dumps({"cases": cases})
    path.write_text(text, encoding="utf-8")
    return subprocess.run(
        [sys.executable, SCRIPT, base, "HEAD", path, *args],
        cwd=repo,
        capture_output=True,
        text=True,
        timeout=30,
    )


def test_replay_and_repeat(repo):
    records = [
        case(100, 101, "golden", expected=999, safe_direction="higher"),
        case(-200, -199, safe_direction="lower"),
        case(42, 42, "fixed"),
    ]
    first = run(repo, records)
    assert first.returncode == 0, first.stderr
    assert first.stdout == run(repo, records).stdout
    assert FUNCTION in first.stdout and "golden" in first.stdout
    assert '"old":100' in first.stdout and "101" in first.stdout
    assert "+1%" in first.stdout and "+0.5%" in first.stdout
    assert "safe" in first.stdout.split() and "unsafe" in first.stdout.split()
    assert all(word not in first.stdout for word in ("fixed", "999", "diagnostic"))
    assert "dirty checkout" in (repo / "src/digitalmodel/sample.py").read_text(encoding="utf-8")


def test_all_outputs_and_zero(repo):
    records = [
        case({"a": 2, "b": 0}, {"a": 1, "b": 1}, outputs={"one": "a", "two": "b"}),
        case(100, 100.01, "small"),
        case(0, 0, "unchanged"),
    ]
    result = run(repo, records)
    assert result.returncode == 1, result.stderr
    for token in ("-50%", "undefined", "one", "two", "small", "+0.01%", "unknown"):
        assert token in result.stdout
    assert "unchanged" not in result.stdout


def test_selection_and_precision(repo):
    records = [case(10**18, 101 * 10**16 + 1), case(1, 1, "fixed")]
    assert run(repo, records, "--case", "example").returncode == 1
    equal = run(repo, records, "--case", "fixed")
    assert equal.returncode == 0 and "0 changed" in equal.stdout
    assert run(repo, records, "--case", "missing").returncode == 2


@pytest.mark.parametrize(
    "records, message",
    [
        ([], "cases"),
        ([case(1, 2)] * 2, "duplicate"),
        ("cases: []\ncases: []", "duplicate"),
        ([{"id": "bad", "function": FUNCTION}], "inputs"),
        ([case(1, 2, safe_direction="guess")], "safe_direction"),
        ([{"id": "bad", "function": "os:system", "inputs": {}}], "digitalmodel"),
        ([case(1, 2, output="__class__")], "output"),
        ([case(1, 2, ouput="typo")], "ouput"),
        ([case(1, True)], "number"),
        ([{"id": "bad", "function": "digitalmodel.sample:broken", "inputs": {}}], "finite"),
        (
            "cases: [{id: bad, function: 'digitalmodel.sample:calculate', inputs: {old: .inf, new: 1}}]",
            "JSON",
        ),
    ],
)
def test_no_partial_result(repo, records, message):
    result = run(repo, records)
    assert result.returncode == 2
    assert message in result.stderr and not result.stdout


def test_raw_json_and_per_output_directions(repo):
    path = repo / "cases.json"
    path.write_text(
        """{"cases":[{"id":"loads","function":"digitalmodel.sample:calculate",
        "kwargs":{"old":{"value":1e2,"b":10},"new":{"value":99,"b":11}},
        "outputs":{"a":"value","b":"b"},"safe_direction":{"a":"lower","b":"lower"}}]}""",
        encoding="utf-8",
    )
    result = subprocess.run(
        [sys.executable, SCRIPT, "HEAD^", "HEAD", path],
        cwd=repo,
        capture_output=True,
        text=True,
        timeout=30,
    )
    assert result.returncode == 1, result.stderr
    _, first, second, summary = result.stdout.splitlines()
    assert "-1%" in first and "safe" in first.split()
    assert "+10%" in second and "unsafe" in second.split()
    assert "1 outside" in summary


def test_missing_result_in_second_commit(repo):
    records = [case(2, 3), case({"field": 1}, {}, "missing", output="field")]
    result = run(repo, records)
    assert result.returncode == 2 and not result.stdout
    assert "missing" in result.stderr and "field" in result.stderr


def test_bad_revision_and_dry(repo):
    records = [case(1, 2)]
    result = run(repo, records, base="missing-commit")
    assert result.returncode == 2 and "missing-commit" in result.stderr
    dry = run(repo, records, "--dry")
    assert dry.returncode == 0 and "example" in dry.stdout and "%" not in dry.stdout


@pytest.mark.parametrize(
    "text, same",
    [
        ("1:30", "90"),  # sexagesimal: 1 h 30 min would replay as 90, not 1.5
        ("012", "10"),  # octal: a design pressure of 12 would replay as 10
        ("0x1A", "26"),
        ("1_000", "1000"),
        ("1:30.5", "90.5"),
        ("yes", "true"),
    ],
)
def test_ambiguous_yaml_scalars_refused(repo, text, same):
    """YAML 1.1 converts these silently; both commits would agree on the wrong input."""
    records = f"cases: [{{id: lift, function: '{FUNCTION}', inputs: {{old: {text}, new: {same}}}}}]"
    result = run(repo, records)
    assert result.returncode == 2 and not result.stdout
    assert "ambiguous YAML value" in result.stderr and repr(text) in result.stderr


def test_exponent_and_plain_decimals_are_numbers(repo):
    records = (
        f"cases: [{{id: stiff, function: '{FUNCTION}', inputs: {{old: 1.0e6, new: 1.01e+6}}}},"
        f" {{id: count, function: '{FUNCTION}', inputs: {{old: 1e5, new: 100000}}}},"
        f" {{id: plain, function: '{FUNCTION}', inputs: {{old: -0.5, new: -0.505}}}}]"
    )
    result = run(repo, records)
    assert result.returncode == 0, result.stderr
    assert "+1%" in result.stdout and "-1%" in result.stdout
    assert "count" not in result.stdout and "2 changed of 3" in result.stdout


def unit_case(function, inputs, name="units", **kwargs):
    return dict(id=name, function=f"digitalmodel.sample:{function}", inputs=inputs, **kwargs)


def old_values(stdout):
    """Map output label to the old-commit value in the change table."""
    rows = [line.split(" | ") for line in stdout.splitlines()[1:-1]]
    return {row[1].strip(): row[2].strip() for row in rows}


WINDOW = dict(required_duration_hours=2, record_hours=100)


@pytest.mark.parametrize("function", ["endurance_hours", "size_fuel_chain"])
def test_voyage_distance_requires_unambiguous_units(function):
    module = "digitalmodel.alt_fuel_ship_sizing.lh2_fuel_chain"
    inputs = {"speed_kn": {"value": 12, "unit": "kn"}}
    record = {
        "id": "transit",
        "function": f"{module}:{function}",
        "units": {"distance_nm": "nmi", "speed_kn": "kn"},
        "inputs": inputs,
    }
    # NIST SP 811 B.9: 120 nmi * 1.852 km/nmi = 222.24 km. At 12 kn this takes 10 h.
    expected = {"return": 10}
    if function == "size_fuel_chain":
        inputs.update(
            shaft_power_kw=900,
            hotel_load_kw=100,
            eta_electric_drivetrain=0.9,
            eta_fuel_cell_lhv=0.5,
            tank={"new": f"{module}:TankParameters", "fields": {"insulation_heat_flux_w_per_m2": 1}},
        )
        record["outputs"] = {"kg": "required_fuel_mass_kg", "m3": "gross_tank_volume_m3"}
        # Model defaults for liquid hydrogen, consumed boil-off, reserve and ullage.
        fuel = (900 / 0.9 + 100) / 0.5 * 3.6 / 119.96 * 10 * 1.10
        expected = {"kg": fuel, "m3": fuel / 70.85 / 0.92}

    for distance, unit in [(120, "nmi"), (120, "nautical_mile"), (222.24, "km")]:
        inputs["distance_nm"] = {"value": distance, "unit": unit}
        assert numbers_diff.evaluate(numbers_diff.normalize(record)) == pytest.approx(expected)

    inputs["distance_nm"] = {"value": 120, "unit": "nm"}
    with pytest.raises(ValueError, match="ambiguous unit 'nm'.*nmi"):
        numbers_diff.evaluate(numbers_diff.normalize(record))


@pytest.mark.parametrize(
    "given, target",
    [("nmi", "nm"), ("nm", "nm"), ("nm/h", "kn"), ("nm/nm", "dimensionless")],
)
def test_ambiguous_nm_stops_replay_before_comparison(repo, given, target):
    quantity = {"value": 120, "unit": given}
    record = case(quantity, quantity, units={"old": target, "new": target})
    result = run(repo, [record])
    assert result.returncode == 2 and not result.stdout
    assert "ambiguous unit 'nm'" in result.stderr


@pytest.mark.parametrize("ambiguous", ["ton", "tons"])
def test_ship_impact_requires_explicit_mass_unit(ambiguous):
    from digitalmodel.foam_system.sizing import Citation
    from digitalmodel.technical_safety.accidental_loads import screen_ship_impact
    from digitalmodel.technical_safety.criteria import CitedValue, EditionCriteria

    citation = Citation("Synthetic screening basis", "test-A", "arithmetic fixture")
    criteria = EditionCriteria(
        standard=citation.standard,
        edition=citation.edition,
        status="project",
        values={
            "supply_vessel_collision_energy": CitedValue(
                value=13, unit="MJ", citation=citation
            )
        },
    )
    mass = {"value": 5000, "unit": ambiguous}
    spec = {
        "new": "digitalmodel.technical_safety.accidental_loads:ShipImpactInputs",
        "fields": dict(
            mass_kg=mass,
            speed_m_s=2,
            added_mass_coefficient=0.4,
            added_mass_citation=citation,
        ),
    }
    units = {"inputs.mass_kg": "kg"}
    # NIST SP 811 B.9 and Handbook 44 C-17. A short ton is 2000 lb, a long ton 2240 lb.
    for unit, kg, within in [
        ("tonne", 5_000_000, False),
        ("short_ton", 4_535_923.7, True),
        ("long_ton", 5_080_234.544, False),
    ]:
        mass["unit"] = unit
        inputs = numbers_diff.value(spec, units, key="inputs")
        result = screen_ship_impact(inputs, criteria)
        assert inputs.mass_kg == kg
        energy = 0.5 * kg * 1.4 * 2**2 / 1e6
        assert result.energy_mj == pytest.approx(energy)
        assert result.margin_mj == pytest.approx(13 - energy)
        assert result.within_design_energy is within

    mass["unit"] = ambiguous
    with pytest.raises(
        ValueError, match=f"ambiguous unit '{ambiguous}'.*tonne.*short_ton.*long_ton"
    ):
        numbers_diff.value(spec, units, key="inputs")


@pytest.mark.parametrize(
    "given, target",
    [
        ("kg", "ton"),
        ("kg", "tons"),
        ("ton", "ton"),
        ("tons/h", "kg/h"),
        ("ton/ton", "dimensionless"),
        ("dimensionless", "tons/tons"),
        ("ktons", "kg"),
    ],
)
def test_ambiguous_tons_stop_replay_before_comparison(repo, given, target):
    quantity = {"value": 1, "unit": given}
    record = case(quantity, quantity, units={"old": target, "new": target})
    result = run(repo, [record])
    assert result.returncode == 2 and not result.stdout
    assert "ambiguous unit" in result.stderr and "short_ton" in result.stderr


@pytest.mark.parametrize("unit", ["bbl", "bbls", "barrel", "barrels"])
def test_petroleum_barrels_in_stored_energy(unit):
    record = {
        "id": "oil",
        "function": "digitalmodel.code_checks.stored_energy:stored_energy",
        "units": {"volume_m3": "m3"},
        "inputs": {
            "volume_m3": {"value": 100, "unit": unit},
            "pressure_gauge": 10_000_000,
            "fluid_type": "liquid",
            "threshold_j": 300_000,
        },
        "outputs": {"volume": "inputs.volume_m3", "energy": "energy_j"},
    }
    result = numbers_diff.evaluate(numbers_diff.normalize(record))
    assert result["energy"] > record["inputs"]["threshold_j"]
    # NIST SP 811 B.9 and Handbook 44 Appendix C: 100 * 42 * 231 * 0.0254**3.
    assert result["volume"] == 15.8987294928
    # p**2 * V / (2 * K), using the liquid model's default K of 2.2 GPa.
    assert result["energy"] == pytest.approx(361_334.7612, abs=1e-9)


@pytest.mark.parametrize("unit", ["barrel", "barrels"])
def test_petroleum_barrel_rates(unit):
    assert numbers_diff.factor(f"{unit}/day", "bbl/day") == 1
    assert numbers_diff.factor("bbl/day", f"{unit}/day") == 1


@pytest.mark.parametrize("unit", ["mbbl", "Mbbl"])
def test_prefixed_barrels_refused_before_threshold_decision(unit):
    from digitalmodel.code_checks.stored_energy import stored_energy

    units = {"volume_m3": "m3"}
    # The old milli interpretation gave a false negative for a thousand barrels.
    small = numbers_diff.value({"value": 0.001, "unit": "bbl"}, units, key="volume_m3")
    assert stored_energy(small, 10_000_000, "liquid", threshold_j=300_000).exceeds_threshold is False

    # NIST SP 811 B.9 and Handbook 44 Appendix C: 1000 * 42 * 231 * 0.0254**3.
    volume = numbers_diff.value({"value": 1000, "unit": "bbl"}, units, key="volume_m3")
    assert volume == 158.987294928
    result = stored_energy(volume, 10_000_000, "liquid", threshold_j=300_000)
    assert result.energy_j == pytest.approx(3_613_347.612, abs=1e-9)
    assert result.exceeds_threshold is True

    with pytest.raises(ValueError, match="unprefixed bbl"):
        numbers_diff.value({"value": 1, "unit": unit}, units, key="volume_m3")


@pytest.mark.parametrize(
    "given, target",
    [
        ("mbbl/day", "bbl/day"),
        ("Mbbl/day", "bbl/day"),
        ("bbl/day", "Mbbl/day"),
        ("mbbls/day", "mbbls/day"),
        ("Mbarrels/Mbarrels", "dimensionless"),
    ],
)
def test_prefixed_barrels_refused_in_compound_units(repo, given, target):
    quantity = {"value": 1, "unit": given}
    record = case(quantity, quantity, units={"old": target, "new": target})
    result = run(repo, [record])
    assert result.returncode == 2 and not result.stdout
    assert "unprefixed bbl" in result.stderr


@pytest.mark.parametrize(("unit", "target"), [("pcf", "pound/ft3"), ("ppg", "pound/gallon")])
def test_engineering_density_units(unit, target):
    assert numbers_diff.factor(unit, target) == 1


@pytest.mark.parametrize("unit", ["unknown", "unknown/unknown"])
def test_matching_unknown_window_units_refused(repo, unit):
    record = unit_case(
        "workability",
        dict(windows=[{"value": 90, "unit": unit}], **WINDOW),
        units={"windows": unit},
        outputs={"usable": "0", "pct": "1"},
    )
    result = run(repo, [record], base="HEAD")
    assert result.returncode == 2 and not result.stdout
    assert "unknown" in result.stderr and "registered" in result.stderr


@pytest.mark.parametrize(
    "record, expected",
    [
        # 90 min is 1.5 h, shorter than the 2 h requirement: no usable window.
        (unit_case("workability", dict(windows=[{"value": 90, "unit": "min"}], **WINDOW),
                   units={"windows": "h"}, outputs={"usable": "0", "pct": "1"}), {}),
        # 120 min is exactly 2 h: one window, 100 * 2 / 100 = 2 %.
        (unit_case("workability", dict(windows=[{"value": 120, "unit": "min"}], **WINDOW),
                   units={"windows": "h"}, outputs={"usable": "0", "pct": "1"}),
         {"usable": "1", "pct": "2.0"}),
        # 120 bar is 12 MPa (docstring unit); 1.05 * 1.10 * 12 = 13.86 MPa.
        (unit_case("pressure_test", {"p_d": {"value": 120, "unit": "bar"}}),
         {"return": str(1.05 * 1.10 * 12.0)}),
        # 1000 ft is 304.8 m; 1025 * 9.80665 * 304.8 = 3,063,793.593 Pa.
        (unit_case("seabed", {"height": {"value": 1000, "unit": "ft"},
                              "density": {"value": 1025, "unit": "kg/m3"}},
                   units={"height": "m", "density": "kg/m3"}),
         {"return": str(1025 * 9.80665 * 304.8)}),
    ],
)
def test_explicit_units_converted(repo, record, expected):
    """Reviewer reproductions: the unit was dropped, so 90 min replayed as 90 h."""
    result = run(repo, [record])
    assert result.returncode == 1 if expected else result.returncode == 0, result.stderr
    assert old_values(result.stdout) == expected
    if not expected:
        assert "0 changed of 2" in result.stdout


@pytest.mark.parametrize(
    "inputs, units, message",
    [
        ({"windows": [{"value": 90, "unit": "min"}]}, {}, "not known"),
        ({"p_d": {"value": 12, "unit": "MPa"}}, {"p_d": "Pa"}, "documents"),
        ({"height": {"value": 1, "unit": "Hz"}}, {"height": "rad/s"}, "cannot be converted"),
        ({"height": {"value": 20, "unit": "degC"}}, {"height": "K"}, "offset"),
        ({"height": {"value": 1, "unit": "m,s"}}, {"height": "m"}, "invalid unit"),
        ({"height": {"value": 1, "unit": "m.."}}, {"height": "m"}, "invalid unit"),
        ({"height": {"value": 1, "unit": "m//s"}}, {"height": "m/s"}, "invalid unit"),
        ({"height": {"value": 1, "unit": "bananas"}}, {"height": "m"}, "registered"),
        ({"height": {"value": 1, "unit": "ft"}}, {"height": "s"}, "cannot be converted"),
        ({"height": {"value": True, "unit": "m"}}, {"height": "m"}, "real scalar"),
        ({"height": {"value": None, "unit": "m"}}, {"height": "m"}, "real scalar"),
        ({"height": {"value": "12", "unit": "m"}}, {"height": "m"}, "real scalar"),
        ({"height": {"value": [], "unit": "m"}}, {"height": "m"}, "at least one"),
    ],
)
def test_unverified_units_refused(repo, inputs, units, message):
    """Without a declared or documented unit, or with an unsafe conversion, nothing replays."""
    if "windows" in inputs:
        function, inputs = "workability", dict(inputs, **WINDOW)
    elif "p_d" in inputs:
        function = "pressure_test"
    else:
        function, inputs = "seabed", dict(inputs, density=1025)
    record = unit_case(function, inputs, units=units) if units else unit_case(function, inputs)
    result = run(repo, [record])
    assert result.returncode == 2 and not result.stdout
    assert message in result.stderr


def test_nan_quantity_refused(repo):
    records = (
        "cases: [{id: bad, function: 'digitalmodel.sample:seabed', units: {height: m},"
        " inputs: {density: 1025, height: {value: .nan, unit: m}}}]"
    )
    result = run(repo, records)
    assert result.returncode == 2 and "finite" in result.stderr
