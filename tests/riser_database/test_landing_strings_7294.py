"""Landing-string catalogue, neutral case specs and static runner (#7294).

The one cited row is the "Drill String" line of the public OrcaFlex example
B01 "Drilling riser" (Orcina, OrcaFlex 11.5e), read back from the converted
copy in docs/domains/orcaflex/examples/modular/B01/. Payload, overpull,
surface pressure and gravity are caller inputs in these tests (assumed
examples), not example values.
"""

import math

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.riser_database.landing_strings import (
    ROOT,
    SOURCE_FIELDS,
    base_case_spec,
    expand_matrix,
    landing_string_row,
    load_landing_strings,
    run_case,
    source_value,
)

ROW = "orcina-b01-drill-string"
CALLER = {"payload_n": 250000.0, "overpull_n": 50000.0, "surface_pressure_pa": 0.0,
          "gravity_m_s2": 9.80665, "source": "assumed example inputs for the test"}


def test_catalogue_numbers_equal_the_example_values():
    row = landing_string_row(ROW)
    for field in SOURCE_FIELDS:
        assert row[field] == pytest.approx(source_value(row, field), rel=1e-12), field
    assert row["outer_diameter_m"] == 0.1397 and row["string_length_m"] == 1035.0
    assert row["inside_fluid_density_kg_m3"] == 2200.0
    assert all(text.startswith("not established: ") for text in row["gaps"].values())


def test_loader_refuses_a_bore_at_or_above_the_outer_diameter(tmp_path):
    import json
    import shutil

    from digitalmodel.riser_database import landing_strings

    for name in ("schema.json", "sources.yml", "data.json"):
        shutil.copy(landing_strings.DATABASE_DIR / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text())
    data["records"][0]["inner_diameter_m"] = 0.2
    (tmp_path / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_landing_strings(tmp_path)


def test_base_case_is_a_valid_neutral_spec_and_keeps_the_gaps():
    spec = base_case_spec(ROW, **CALLER)
    validate_case_spec(spec)
    assert spec["structure"]["string_length_m"] == 1035.0
    assert spec["load_case"]["payload_n"] == 250000.0
    assert spec["structure"]["gaps"]["tool_joints"].startswith("not established")


def test_hook_load_equals_the_closed_form_weight_in_fluid():
    # Uniform string, one fluid inside and out, no surface pressure:
    # hook = payload + overpull + g L (rho_s A_s + rho_i A_i - rho_o A_o).
    result = run_case(base_case_spec(ROW, **CALLER))
    od, bore, length, g = 0.1397, 0.120396, 1035.0, 9.80665
    a_o, a_i = math.pi * od**2 / 4, math.pi * bore**2 / 4
    w_e = g * (7850.0 * (a_o - a_i) + 2200.0 * a_i - 2200.0 * a_o)
    assert result["hook_load_n"] == pytest.approx(300000.0 + w_e * length, rel=1e-12)
    assert result["hook_load_n"] == pytest.approx(526141.536, rel=1e-8)
    assert result["axial_stretch_m"] > 0


def test_worked_matrix_has_eighteen_cases_with_unique_ids():
    cases = expand_matrix(ROW, payloads_n=[100000.0, 250000.0, 400000.0],
                          overpulls_n=[0.0, 50000.0, 100000.0],
                          outside_fluid_densities_kg_m3=[1025.0, 2200.0], **{
                              k: v for k, v in CALLER.items()
                              if k not in ("payload_n", "overpull_n")})
    assert len(cases) == 18 and len({c["case_id"] for c in cases}) == 18
    hooks = [run_case(c)["hook_load_n"] for c in cases]
    # Lighter annulus fluid (seawater) gives less buoyancy, so a heavier hook.
    assert hooks[0] > hooks[1]


@pytest.mark.parametrize("bad", [{"payload_n": -1.0}, {"gravity_m_s2": 0.0},
                                 {"overpull_n": float("nan")}, {"source": ""}])
def test_caller_inputs_are_checked(bad):
    with pytest.raises(ValueError):
        base_case_spec(ROW, **(CALLER | bad))


@pytest.mark.parametrize("key", ["payloads_n", "overpulls_n", "outside_fluid_densities_kg_m3"])
@pytest.mark.parametrize("bad", [[], None])
def test_matrix_axes_required(key, bad):
    axes = dict(payloads_n=[0], overpulls_n=[0], outside_fluid_densities_kg_m3=[1025])
    axes[key] = bad
    with pytest.raises(ValueError, match=key):
        expand_matrix(ROW, **axes, gravity_m_s2=9.80665, surface_pressure_pa=0, source="example")


_CONNECTION = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
               "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
               "ConnectionzRelativeTo")


def test_payload_gap_names_what_hangs_below_end_b_in_the_example():
    """Read-back of the payload gap: B01 carries the string on below End B."""
    from digitalmodel.riser_database.drilling_riser_stackups import _read_include

    row = landing_string_row(ROW)
    source_dir = ROOT / row["source_dir"]
    lines = _read_include(source_dir, "07_lines.yml")["Lines"]
    ends = {line["Name"]: [c[0] for c in line[_CONNECTION]] for line in lines}
    end_b = ends[row["line_name"]][1]
    below = [line for line in lines if ends[line["Name"]][0] == end_b]
    assert [line["Name"] for line in below] == ["Drill String Below BOP"]
    buoys = {b["Name"]: b for b in _read_include(source_dir, "01_general.yml")["3DBuoys"]}
    text = row["gaps"]["payload"]
    assert "no hanger, completion or tool payload" not in text
    for line in below:
        line_type, length, _ = line["LineType, Length, TargetSegmentLength"][0]
        tip = buoys[ends[line["Name"]][1]]
        assert f"'{line['Name']}' ({length:g} m of {line_type})" in text
        assert f"3D buoy '{tip['Name']}' ({tip['Mass']:g} te, {tip['Volume']:g} m3)" in text
    assert f"only the {row['string_length_m']:g} m line above" in text


def test_matrix_density_uses_caller_source_in_ledger(monkeypatch):
    from digitalmodel.riser_database import landing_strings

    densities = []
    analyse = landing_strings.analyse_landing_string

    def capture(case):
        densities.append(case.external_fluid_density)
        return analyse(case)

    monkeypatch.setattr(landing_strings, "analyse_landing_string", capture)
    run_case(base_case_spec(ROW, **CALLER))
    for spec in expand_matrix(ROW, payloads_n=[100000], overpulls_n=[0],
                              outside_fluid_densities_kg_m3=[1300, 2200],
                              gravity_m_s2=9.80665, surface_pressure_pa=0, source="scenario"):
        run_case(spec)
    assert densities[0].status == "cited" and densities[0].value == 2200
    assert [(q.value, q.status, q.source) for q in densities[1:]] == [
        (1300, "assumed", "scenario"), (2200, "assumed", "scenario")]


def test_runner_requires_a_line_type():
    from digitalmodel.parametrics.case_spec import CaseSpecError

    spec = base_case_spec(ROW, **CALLER)
    spec["line_types"] = []
    with pytest.raises(CaseSpecError, match="line_types"):
        run_case(spec)
