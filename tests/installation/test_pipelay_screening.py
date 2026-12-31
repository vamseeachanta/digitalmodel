"""Synthetic installation cases; no field data or native solver oracle."""

import math
from dataclasses import asdict
from pathlib import Path

import pytest

from digitalmodel.citations import Citation, CitationResolutionError
from digitalmodel.installation.pipelay.screening import (
    ar_cable_tension,
    displacement_controlled_check,
    lay_geometry,
    pressure_screen,
)


CITATION_RECORDS = (
    dict(code_id="DNVGL-ST-F101", publisher="DNV", revision="2017",
         section="Sections 5.4.4-5.4.5", source_sibling="generic",
         wiki_path="wikis/engineering/wiki/standards/dnvgl-st-f101-2017.md"),
    dict(code_id="BSEE-TAP-434", publisher="BSEE", revision="2003",
         section="External Overpressure", source_sibling="generic",
         wiki_path="wikis/engineering/wiki/sources/bsee-tap-434-2003.md"),
    dict(code_id="DNV-OS-F101", publisher="DNV", revision="2013",
         section="Sec. 5 D", source_sibling="generic",
         wiki_path="wikis/engineering/wiki/standards/dnv-os-f101-2013.md"),
)


@pytest.fixture(autouse=True)
def citation_wiki(tmp_path, monkeypatch):
    """Synthetic metadata exercises validation, without qualifying real sources."""
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    for record in CITATION_RECORDS:
        path = tmp_path / record["wiki_path"]
        path.parent.mkdir(parents=True, exist_ok=True)
        metadata = "\n".join(f"{key}: {value}" for key, value in record.items()
                             if key != "wiki_path")
        path.write_text(f"---\n{metadata}\n---\n", encoding="utf-8", newline="\n")
    return tmp_path


def pressure_inputs():
    return dict(
        outer_diameter_m=0.5, wall_thickness_m=0.02,
        yield_strength_pa=400e6, youngs_modulus_pa=200e9,
        poisson_ratio=0.3, fabrication_factor=1.0, ovality=0.005,
        external_pressure_pa=2e6, minimum_internal_pressure_pa=0.0,
        gamma_m=1.15, gamma_sc=1.1,
    )


def test_worked_s_lay_example():
    # Independent hand check: w=1000 N/m, h=100 m, H=200000 N.
    # a=H/w=200 m; T=H+wh=300000 N; V=sqrt(T^2-H^2)
    # =223606.797750 N; L=V/w=223.606797750 m.
    # x=a*acosh(1+h/a)=200*acosh(1.5)=192.484730024 m.
    # eps_sag=D/(2a)=0.5/400=0.00125; eps_over=0.5/500=0.001.
    lay = lay_geometry(
        method="S-Lay", outer_diameter_m=0.5, suspended_height_m=100.0,
        submerged_weight_n_per_m=1000.0, horizontal_tension_n=200000.0,
        stinger_radius_m=250.0,
    )
    assert lay.top_tension_n == pytest.approx(300000)
    assert lay.top_vertical_force_n == pytest.approx(223606.797750)
    assert lay.suspended_length_m == pytest.approx(223.606797750)
    assert lay.touchdown_offset_m == pytest.approx(192.484730024)
    assert lay.sagbend_radius_m == pytest.approx(200)
    assert lay.sagbend_strain == pytest.approx(0.00125)
    assert lay.overbend_strain == pytest.approx(0.001)
    assert lay.departure_angle_from_horizontal_deg == pytest.approx(48.189685104)
    # Pel=2*200e9*(.02/.5)^3/(1-.3^2)=28.131868132 MPa.
    # Pp=2*400e6*.02/.5=32 MPa. Dividing the collapse cubic by
    # Pel*Pp^2 gives (1-p/Pel)*(1-(p/Pp)^2)-p/Pp*.005*25=0.
    # At 22.943424742 MPa this is -8.4e-12 (dimensionless).
    # Ppr=35*400e6*.04^2.5=4.48 MPa; g=1.15*1.1=1.265.
    pressure = pressure_screen(**pressure_inputs())
    assert pressure.elastic_collapse_pa == pytest.approx(28.131868132e6)
    assert pressure.plastic_collapse_pa == pytest.approx(32e6)
    assert pressure.collapse_pa == pytest.approx(22.943424742e6)
    assert pressure.propagation_pa == pytest.approx(4.48e6)
    assert pressure.collapse_utilisation == pytest.approx(0.11027124453)
    assert pressure.propagation_utilisation == pytest.approx(0.56473214286)
    assert pressure.collapse_passes and pressure.propagation_passes
    # Illustrative externally supplied characteristic strain .01 and exponent .8.
    # No direct axial strain relief: design compression=1.2*eps_sag=.0015.
    # U=(.0015*2/.01)^.8 + 2e6*1.265/22.943424742e6
    #  = .38167789096 + .11027124453 = .49194913549.
    check = displacement_controlled_check(
        design_compressive_strain=1.2 * lay.sagbend_strain,
        characteristic_strain_capacity=0.01, gamma_e=2.0,
        net_external_pressure_pa=pressure.net_external_pressure_pa,
        collapse_pressure_pa=pressure.collapse_pa,
        gamma_m=1.15, gamma_sc=1.1, interaction_exponent=0.8,
        displacement_controlled=True,
    )
    assert check.utilisation == pytest.approx(0.49194913549)
    assert check.passes
    # Separate A&R configuration: H_end=30 kN, V_end=40 kN,
    # cable wet weight 100 N/m * 100 m =10 kN, head=0 N.
    # T_static=sqrt(30^2+50^2)=58.309518948 kN; DAF=1.2 ->69.971422738.
    ar = ar_cable_tension(
        horizontal_end_force_n=30000, downward_end_force_n=40000,
        suspended_cable_length_m=100, cable_submerged_weight_n_per_m=100,
        submerged_head_weight_n=0, dynamic_factor=1.2,
    )
    assert ar.static_top_tension_n == pytest.approx(58309.518948)
    assert ar.design_top_tension_n == pytest.approx(69971.422738)
    assert ar.sources and pressure.sources and check.sources and lay.sources


def test_j_lay_uses_same_free_span_without_stinger():
    lay = lay_geometry(
        method="J-Lay", outer_diameter_m=0.5, suspended_height_m=1000,
        submerged_weight_n_per_m=1000, horizontal_tension_n=50000,
    )
    assert lay.top_tension_n == pytest.approx(1050000)
    assert lay.overbend_strain is None  # Not evaluated, not a true zero.
    assert lay.sagbend_strain == pytest.approx(0.005)
    # a*ln((a+h)/a + sqrt(((a+h)/a)^2-1))=50*ln(21+sqrt(440)).
    assert lay.touchdown_offset_m == pytest.approx(186.855112110)
    # Force closure independently of the geometry formula.
    assert math.hypot(50000, 1000 * lay.suspended_length_m) == pytest.approx(
        lay.top_tension_n
    )


@pytest.mark.parametrize("method,radius", [("S-Lay", None), ("J-Lay", 250), ("Reel-Lay", None)])
def test_method_and_stinger_contract(method, radius):
    with pytest.raises(ValueError):
        lay_geometry(method=method, outer_diameter_m=0.5, suspended_height_m=100,
                     submerged_weight_n_per_m=1000, horizontal_tension_n=200000,
                     stinger_radius_m=radius)


@pytest.mark.parametrize("key", ["outer_diameter_m", "suspended_height_m", "submerged_weight_n_per_m", "horizontal_tension_n", "stinger_radius_m"])
@pytest.mark.parametrize("bad", [0, -1, math.nan, math.inf, -math.inf])
def test_geometry_rejects_invalid_input(key, bad):
    args = dict(method="S-Lay", outer_diameter_m=0.5, suspended_height_m=100,
                submerged_weight_n_per_m=1000, horizontal_tension_n=200000,
                stinger_radius_m=250)
    args[key] = bad
    with pytest.raises(ValueError, match=key):
        lay_geometry(**args)


@pytest.mark.parametrize("key", list(pressure_inputs()))
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_pressure_rejects_nonfinite(key, bad):
    args = pressure_inputs()
    args[key] = bad
    with pytest.raises(ValueError, match=key):
        pressure_screen(**args)


@pytest.mark.parametrize("diameter_to_wall", [15, 45, 10, 50])
def test_propagation_applicability_is_enforced(diameter_to_wall):
    args = pressure_inputs()
    args["wall_thickness_m"] = args["outer_diameter_m"] / diameter_to_wall
    with pytest.raises(ValueError, match="15 < D/t < 45"):
        pressure_screen(**args)


@pytest.mark.parametrize("key,bad", [("wall_thickness_m", 0), ("wall_thickness_m", 0.3),
    ("yield_strength_pa", 0), ("youngs_modulus_pa", -1), ("poisson_ratio", 0.5),
    ("poisson_ratio", -1), ("fabrication_factor", 0), ("fabrication_factor", 1.1),
    ("ovality", -0.1), ("ovality", 1), ("external_pressure_pa", -1),
    ("minimum_internal_pressure_pa", -1), ("gamma_m", 0.9), ("gamma_sc", 0.9)])
def test_pressure_rejects_invalid_domain(key, bad):
    args = pressure_inputs()
    args[key] = bad
    with pytest.raises(ValueError):
        pressure_screen(**args)


GUIDE = Path(__file__).resolve().parents[2] / "docs/domains/installation/pipelay-screening.md"


def test_guide_distinguishes_measured_and_applied_ovality():
    for measured in (0.002, 0.004):
        result = pressure_screen(**{**pressure_inputs(), "ovality": measured})
        assert result.applied_ovality == 0.005
        assert result.collapse_pa == pytest.approx(22.943424742e6)
    text = GUIDE.read_text(encoding="utf-8").split("## Ovality carry-over")[1].split("##")[0]
    assert "applied ovality" in text and "0.005" in text


def test_ovality_floor_and_increase_are_reported():
    args = pressure_inputs()
    args["ovality"] = 0.0
    floor = pressure_screen(**args)
    assert floor.applied_ovality == 0.005
    at_floor = pressure_screen(**{**args, "ovality": 0.005})
    assert floor.collapse_pa == pytest.approx(at_floor.collapse_pa)
    assert floor.collapse_utilisation == pytest.approx(at_floor.collapse_utilisation)
    args["ovality"] = 0.02
    worse = pressure_screen(**args)
    assert worse.collapse_pa < floor.collapse_pa
    assert worse.collapse_utilisation > floor.collapse_utilisation


def test_pressure_failure_and_equal_pressure():
    args = pressure_inputs()
    args["external_pressure_pa"] = 25e6
    failure = pressure_screen(**args)
    assert not failure.collapse_passes and not failure.propagation_passes
    args["minimum_internal_pressure_pa"] = 25e6
    equal = pressure_screen(**args)
    assert equal.collapse_utilisation == equal.propagation_utilisation == 0
    args["minimum_internal_pressure_pa"] = 26e6
    with pytest.raises(ValueError, match="internal overpressure"):
        pressure_screen(**args)


def dcc_inputs():
    return dict(design_compressive_strain=0.005,
                characteristic_strain_capacity=0.01, gamma_e=2,
                net_external_pressure_pa=0, collapse_pressure_pa=20e6,
                gamma_m=1, gamma_sc=1, interaction_exponent=0.8,
                displacement_controlled=True)


def test_dcc_boundary_and_pressure_interaction():
    args = dcc_inputs()
    assert displacement_controlled_check(**args).utilisation == 1
    assert displacement_controlled_check(**args).passes
    args["net_external_pressure_pa"] = 1e6
    assert not displacement_controlled_check(**args).passes
    args["design_compressive_strain"] = 0
    args["net_external_pressure_pa"] = 20e6
    assert displacement_controlled_check(**args).utilisation == 1


@pytest.mark.parametrize("key", [k for k in dcc_inputs() if k != "displacement_controlled"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, -1])
def test_dcc_invalid_values(key, bad):
    args = dcc_inputs()
    args[key] = bad
    with pytest.raises(ValueError, match=key):
        displacement_controlled_check(**args)


@pytest.mark.parametrize("flag", [False, None, "yes", 1])
def test_dcc_refuses_unconfirmed_control(flag):
    args = dcc_inputs()
    args["displacement_controlled"] = flag
    with pytest.raises(ValueError, match="displacement_controlled"):
        displacement_controlled_check(**args)


def test_ar_weightless_cable_and_negative_values():
    args = dict(horizontal_end_force_n=30000, downward_end_force_n=40000,
                suspended_cable_length_m=100, cable_submerged_weight_n_per_m=0,
                submerged_head_weight_n=0, dynamic_factor=1)
    assert ar_cable_tension(**args).static_top_tension_n == 50000
    for key in args:
        for bad in [-1, math.nan, math.inf]:
            invalid = {**args, key: bad}
            with pytest.raises(ValueError, match=key):
                ar_cable_tension(**invalid)
    with pytest.raises(ValueError, match="dynamic_factor"):
        ar_cable_tension(**{**args, "dynamic_factor": 0.9})


def test_pressure_units_scale_and_length_units_cancel():
    # Pa -> MPa in the EXISTING consistent-unit helpers: check adapter uses
    # Pa and m throughout, without hidden kN or mm factors.
    from digitalmodel.code_checks.dnv_os_f101 import collapse_pressure, propagation_pressure
    si = pressure_screen(**pressure_inputs())
    assert si.collapse_pa / 1e6 == pytest.approx(collapse_pressure(
        500, 20, 400, 200000, 0.005, 0.3, 1))
    assert si.propagation_pa / 1e6 == pytest.approx(propagation_pressure(500, 20, 400, 1))


def test_result_is_strict_json_serialisable():
    import json
    json.dumps(asdict(pressure_screen(**pressure_inputs())), allow_nan=False)


def test_catenary_length_scaling_and_tension_trend():
    args = dict(method="S-Lay", outer_diameter_m=0.5, suspended_height_m=100,
                submerged_weight_n_per_m=1000, horizontal_tension_n=200000,
                stinger_radius_m=250)
    base = lay_geometry(**args)
    more_tension = lay_geometry(**{**args, "horizontal_tension_n": 400000})
    assert more_tension.sagbend_strain == pytest.approx(base.sagbend_strain / 2)
    assert more_tension.touchdown_offset_m > base.touchdown_offset_m
    # Geometric similitude: double all lengths, double H at fixed w.
    scaled = lay_geometry(**{**args, "outer_diameter_m": 1, "suspended_height_m": 200,
                             "horizontal_tension_n": 400000, "stinger_radius_m": 500})
    assert scaled.sagbend_strain == base.sagbend_strain
    assert scaled.overbend_strain == base.overbend_strain
    assert scaled.touchdown_offset_m == pytest.approx(2 * base.touchdown_offset_m)


@pytest.mark.parametrize("key,bad", [("characteristic_strain_capacity", 0),
    ("characteristic_strain_capacity", 1), ("design_compressive_strain", 1),
    ("interaction_exponent", 0), ("gamma_e", 0.9), ("gamma_m", 0.9),
    ("gamma_sc", 0.9), ("collapse_pressure_pa", 0)])
def test_dcc_zero_and_fraction_contract(key, bad):
    with pytest.raises(ValueError):
        displacement_controlled_check(**{**dcc_inputs(), key: bad})


def test_extreme_finite_values_fail_before_nonfinite_output():
    with pytest.raises(ValueError):
        lay_geometry(method="J-Lay", outer_diameter_m=0.5,
                     suspended_height_m=1e308, submerged_weight_n_per_m=1e308,
                     horizontal_tension_n=1e308)
    with pytest.raises(ValueError):
        pressure_screen(**{**pressure_inputs(), "youngs_modulus_pa": 1e308})
    with pytest.raises(ValueError):
        displacement_controlled_check(**{**dcc_inputs(),
            "characteristic_strain_capacity": 1e-300, "interaction_exponent": 2})
    with pytest.raises(ValueError):
        ar_cable_tension(horizontal_end_force_n=1e308, downward_end_force_n=1e308,
                         suspended_cable_length_m=100, cable_submerged_weight_n_per_m=0,
                         submerged_head_weight_n=0, dynamic_factor=2)


@pytest.mark.parametrize("record_index", range(3))
def test_citation_sidecar_is_validated_and_preserves_numbers(record_index):
    if record_index < 2:
        result = pressure_screen(**pressure_inputs())
        assert result.collapse_pa == pytest.approx(22.943424742e6)
        assert result.propagation_pa == pytest.approx(4.48e6)
        citation = result.citations[record_index]
    else:
        result = displacement_controlled_check(**dcc_inputs())
        assert result.utilisation == pytest.approx(1.0)
        citation = result.citations[0]
    assert isinstance(citation, Citation)
    for field, expected in CITATION_RECORDS[record_index].items():
        assert getattr(citation, field) == expected
    assert citation.source_project is None


@pytest.mark.parametrize("record_index", range(3))
def test_citation_missing_page_stops_calculation(citation_wiki, record_index):
    record = CITATION_RECORDS[record_index]
    path = citation_wiki / record["wiki_path"]
    path.rename(path.with_suffix(".unavailable"))
    with pytest.raises(CitationResolutionError, match="page_missing") as error:
        if record_index < 2:
            pressure_screen(**pressure_inputs())
        else:
            displacement_controlled_check(**dcc_inputs())
    assert error.value.code_id == record["code_id"]


@pytest.mark.parametrize("record_index", range(3))
@pytest.mark.parametrize("field,mismatch", [
    (field, mismatch)
    for field in ("code_id", "publisher", "revision", "section", "source_sibling")
    for mismatch in (False, True)
] + [("source_project", True)])
def test_citation_provenance_rejected(citation_wiki, record_index, field, mismatch):
    record = CITATION_RECORDS[record_index]
    path = citation_wiki / record["wiki_path"]
    original = path.read_text(encoding="utf-8")
    old_line = f"{field}: {record.get(field)}\n"
    new_line = f"{field}: unexpected\n" if mismatch else ""
    modified = (original.replace(old_line, new_line) if field != "source_project"
                else original.replace("---\n", f"---\n{new_line}", 1))
    path.write_text(modified, encoding="utf-8", newline="\n")
    with pytest.raises(CitationResolutionError, match=f"frontmatter_.*:{field}") as error:
        if record_index < 2:
            pressure_screen(**pressure_inputs())
        else:
            displacement_controlled_check(**dcc_inputs())
    assert error.value.code_id == record["code_id"]


def test_citation_sidecars_remain_json_serialisable():
    import json

    for result in (pressure_screen(**pressure_inputs()),
                   displacement_controlled_check(**dcc_inputs())):
        payload = json.loads(json.dumps(asdict(result), allow_nan=False))
        assert payload["citations"][0]["source_sibling"] == "generic"
        assert "\\" not in payload["citations"][0]["wiki_path"]


@pytest.mark.parametrize("record_index", range(3))
def test_citation_accepts_null_optional_project(citation_wiki, record_index):
    path = citation_wiki / CITATION_RECORDS[record_index]["wiki_path"]
    text = path.read_text(encoding="utf-8")
    path.write_text(text.replace("---\n", "---\nsource_project: null\n", 1),
                    encoding="utf-8", newline="\n")
    result = (pressure_screen(**pressure_inputs()) if record_index < 2
              else displacement_controlled_check(**dcc_inputs()))
    assert result.citations[-1].source_project is None


def test_citation_rejects_resolved_path_outside_wiki(citation_wiki, monkeypatch):
    from digitalmodel.installation.pipelay import screening

    source = citation_wiki / CITATION_RECORDS[0]["wiki_path"]
    outside = citation_wiki.parent / "outside-wiki.md"
    outside.write_text(source.read_text(encoding="utf-8"),
                       encoding="utf-8", newline="\n")
    monkeypatch.setattr(screening, "resolve_wiki_path", lambda *args, **kwargs: outside)
    with pytest.raises(CitationResolutionError, match="source_outside_wiki"):
        pressure_screen(**pressure_inputs())


def test_citation_unconfigured_wiki_stops_calculation(citation_wiki, monkeypatch):
    monkeypatch.setenv("LLM_WIKI_PATH", str(citation_wiki / "unavailable"))
    with pytest.raises(CitationResolutionError, match="wiki_unavailable") as error:
        pressure_screen(**pressure_inputs())
    assert error.value.code_id == "DNVGL-ST-F101"


@pytest.mark.parametrize("conflict", [
    "source_project: sample\nsource_project: null",
    "revision: 2021",
    "section: unexpected",
])
def test_duplicate_provenance_stops_calculation(citation_wiki, conflict):
    path = citation_wiki / CITATION_RECORDS[0]["wiki_path"]
    text = path.read_text(encoding="utf-8")
    path.write_text(text.replace("---\n", f"---\n{conflict}\n", 1), encoding="utf-8")
    with pytest.raises(CitationResolutionError, match="invalid_frontmatter"):
        pressure_screen(**pressure_inputs())


def test_legacy_locators_are_assumptions():
    pressure = pressure_screen(**pressure_inputs())
    strain = displacement_controlled_check(**dcc_inputs())
    assert "assumed" in pressure.citations[0].note.lower()
    assert "assumed" in strain.citations[0].note.lower()
    assert "equation (41)" in strain.citations[0].note
    guide = " ".join(GUIDE.read_text(encoding="utf-8").split())
    assert "DNV section numbers in Table 1 are assumed" in guide
    assert "Page 57 and equation (41) are assumed" in guide


def test_citation_malformed_frontmatter_stops_calculation(citation_wiki):
    path = citation_wiki / CITATION_RECORDS[0]["wiki_path"]
    text = path.read_text(encoding="utf-8")
    path.write_text(text.replace("---\n", "---\ntitle: [\n", 1),
                    encoding="utf-8", newline="\n")
    with pytest.raises(CitationResolutionError, match="invalid_frontmatter"):
        pressure_screen(**pressure_inputs())


@pytest.mark.parametrize("record_index", range(3))
@pytest.mark.parametrize("field", ["code_id", "publisher", "revision"])
@pytest.mark.parametrize("missing", [False, True], ids=["mismatched", "missing"])
def test_citation_nested_metadata_cannot_mask_top_level(citation_wiki, record_index,
                                                       field, missing):
    record = CITATION_RECORDS[record_index]
    path = citation_wiki / record["wiki_path"]
    text = path.read_text(encoding="utf-8")
    original = f"{field}: {record[field]}\n"
    replacement = "" if missing else f"{field}: unexpected\n"
    text = text.replace(original, replacement)
    text = text.replace("\n---\n", f"\naudit:\n  {original}---\n")
    path.write_text(text, encoding="utf-8", newline="\n")
    with pytest.raises(CitationResolutionError, match=f"frontmatter_.*:{field}"):
        if record_index < 2:
            pressure_screen(**pressure_inputs())
        else:
            displacement_controlled_check(**dcc_inputs())


def test_example_uses_validated_sidecars_with_synthetic_metadata():
    import json
    import runpy

    example = Path(__file__).resolve().parents[2] / "examples/workflows/pipelay-screening/example.py"
    payload = runpy.run_path(example.as_posix())["worked_example"]()
    json.dumps(payload, allow_nan=False)
    assert payload["s_lay"]["top_tension_n"] == pytest.approx(300000)
    assert payload["pressure"]["collapse_pa"] == pytest.approx(22.943424742e6)
    assert payload["conditional_displacement_interaction"]["utilisation"] == pytest.approx(0.49194913549)
    assert len(payload["pressure"]["citations"]) == 2
    assert len(payload["conditional_displacement_interaction"]["citations"]) == 1


def test_poisson_ratio_numpy_scalars_match_floats():
    """After-merge read of #6579: refusing booleans keeps NumPy real scalars."""
    np = pytest.importorskip("numpy")
    base = pressure_screen(**pressure_inputs())
    same = pressure_screen(**{**pressure_inputs(), "poisson_ratio": np.float64(0.3)})
    assert same.elastic_collapse_pa == pytest.approx(base.elastic_collapse_pa)
    # A NumPy integer 0 is a real nu = 0: Pel = 2*200e9*(0.02/0.5)^3 = 25.6 MPa.
    zero = pressure_screen(**{**pressure_inputs(), "poisson_ratio": np.int64(0)})
    assert zero.elastic_collapse_pa == pytest.approx(25.6e6)


def test_review_float32_collapse():
    import numpy as np

    args = dict(pressure_inputs(), wall_thickness_m=.03125, fabrication_factor=.85,
                yield_strength_pa=350e6, external_pressure_pa=28e6)
    # Exercise NumPy 1.26's opt-in single-precision scalar arithmetic.
    previous = np._get_promotion_state()
    try:
        np._set_promotion_state("weak")
        with np.errstate(over="ignore", invalid="ignore"):
            result = pressure_screen(**{k: np.float32(v) for k, v in args.items()})
    finally:
        np._set_promotion_state(previous)
    # Smaller positive root of the BSEE collapse cubic, Pel=107.31456, Pp=37.1875 MPa.
    assert result.collapse_pa == pytest.approx(35.04424e6, rel=1e-6)
    assert not result.collapse_passes


def test_review_unsigned_cable():
    import numpy as np

    result = ar_cable_tension(horizontal_end_force_n=30000, downward_end_force_n=40000,
                              suspended_cable_length_m=np.uint16(1000),
                              cable_submerged_weight_n_per_m=np.uint16(100),
                              submerged_head_weight_n=0, dynamic_factor=1.2)
    assert result.top_vertical_force_n == 140000
    assert result.design_top_tension_n == pytest.approx(1.2 * math.hypot(30000, 140000))


@pytest.mark.parametrize("diameter,wall", [(.45, .03), (.3555, .0079)])
def test_review_open_ratio(diameter, wall):
    with pytest.raises(ValueError, match="D/t"):
        pressure_screen(**dict(pressure_inputs(), outer_diameter_m=diameter, wall_thickness_m=wall))


def test_review_unsigned_pressure():
    import numpy as np

    with pytest.raises(ValueError, match="internal overpressure"):
        pressure_screen(**dict(pressure_inputs(), external_pressure_pa=np.uint32(2e6),
                               minimum_internal_pressure_pa=np.uint32(3e6)))
