"""Free-span input dataset, case generator and worked matrix (#7298, slice 1)."""
import json
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.subsea.pipeline.free_span import models
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    CASE_SCHEMA,
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
    factors_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"

PIPES = [
    {"name": "p1", "od_m": 0.3239, "wt_m": 0.0159},
    {"name": "p2", "od_m": 0.508, "wt_m": 0.0206},
]


def test_catalogue_loads_with_shared_citation_contract():
    rows = catalogues.load_free_span(DIRECTORY)
    assert len(rows) == 20
    assert {row["status"] for row in rows} == {"cited"}
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    reference = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    assert schema["$defs"]["sources"] == reference["$defs"]["sources"]
    sources = yaml.safe_load((DIRECTORY / "sources.yml").read_text(encoding="utf-8"))
    for citation in sources["citations"].values():
        assert citation["catalogue_number"] == "DNV-RP-F105"
        assert citation["source_class"] == "standard_values"


def test_catalogue_spot_values_match_f105_2006_tables():
    """DNV-RP-F105 (February 2006): Table 2-1 gamma_IL = gamma_CF = 1.4; Table 2-2
    gamma_on,IL = 1.1, gamma_on,CF = 1.2, gamma_k = 1.15 (normal), gamma_s = 1.3,
    eta = 0.5 (normal)."""
    factors = factors_from_catalogue("normal", DIRECTORY, include_eta=True)
    assert {k: v["value"] for k, v in factors.items()} == {
        "gamma_IL": 1.4, "gamma_CF": 1.4, "gamma_on_IL": 1.1,
        "gamma_on_CF": 1.2, "gamma_k": 1.15, "gamma_s": 1.3, "eta": 0.5,
    }
    assert factors["gamma_k"]["source"] == "DNV-RP-F105 (2006) Table 2-2, safety class normal"
    assert factors["gamma_IL"]["source"].startswith("DNV-RP-F105 (2006) Table 2-1")


def test_catalogue_agrees_with_engine_defaults():
    defaults = models.PipeSpanInput(od_m=0.3239, wt_m=0.0159, span_length_m=20.0)
    factors = factors_from_catalogue("normal", DIRECTORY)
    for name in ("gamma_IL", "gamma_CF", "gamma_on_IL", "gamma_on_CF", "gamma_k"):
        assert getattr(defaults, name) == factors[name]["value"]


@pytest.mark.parametrize(("safety_class", "gamma_k", "eta"),
                         [("low", 1.0, 1.0), ("high", 1.30, 0.25)])
def test_low_and_high_safety_classes_match_f105_2006_table_2_2(safety_class, gamma_k, eta):
    """DNV-RP-F105 (February 2006) Table 2-2, page 18: gamma_k = 1.0 (low), 1.15
    (normal), 1.30 (high); gamma_s = 1.3, gamma_on,IL = 1.1 and gamma_on,CF = 1.2
    span all three safety classes. Table 2-1 gamma_IL = gamma_CF = 1.4."""
    factors = factors_from_catalogue(safety_class, DIRECTORY, include_eta=True)
    assert {k: v["value"] for k, v in factors.items()} == {
        "gamma_IL": 1.4, "gamma_CF": 1.4, "gamma_on_IL": 1.1,
        "gamma_on_CF": 1.2, "gamma_k": gamma_k, "gamma_s": 1.3, "eta": eta,
    }
    assert factors["gamma_k"]["source"] == (
        f"DNV-RP-F105 (2006) Table 2-2, safety class {safety_class}")
    assert factors["gamma_on_CF"]["source"] == "DNV-RP-F105 (2006) Table 2-2"


def test_gamma_k_rises_with_safety_class():
    values = [factors_from_catalogue(c, DIRECTORY)["gamma_k"]["value"]
              for c in ("low", "normal", "high")]
    assert values == [1.0, 1.15, 1.30]


def test_table_2_2_citation_carries_page_locator():
    sources = yaml.safe_load((DIRECTORY / "sources.yml").read_text(encoding="utf-8"))
    citation = sources["citations"]["dnv-rp-f105-2006-table-2-2"]
    assert citation["page"] == "p. 18 (Sec. 2.6.2)"


def test_unknown_safety_class_is_not_established():
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        factors_from_catalogue("medium", DIRECTORY)


def test_catalogue_refuses_a_factor_below_one(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((DIRECTORY / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["value"] = 0.9
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(tmp_path)


def _matrix():
    return expand_cases(
        pipes=PIPES,
        span_lengths_m=[20.0, 30.0, 40.0],
        gaps_m=[0.1, 0.5, 1.0],
        current_velocities_ms=[0.3, 0.8],
        water_depth_m=100.0,
        catalogue=DIRECTORY,
    )


def test_worked_matrix_case_count_and_neutral_keys():
    cases = _matrix()
    assert len(cases) == 2 * 3 * 3 * 2 == 36
    assert len({case["case_id"] for case in cases}) == 36
    for case in cases:
        assert tuple(case) == CASE_SCHEMA
        assert case["soil"]["dynamic_stiffness"].startswith(NOT_ESTABLISHED)
        assert case["status"] == "incomplete"
        yaml.safe_load(yaml.safe_dump(case))  # every spec is plain YAML


def test_neutral_case_carries_cited_factors():
    case = _matrix()[0]
    assert case["criteria"]["gamma_on_IL"] == {
        "value": 1.1, "source": "DNV-RP-F105 (2006) Table 2-2"}
    assert case["environment"]["water_depth_m"] == 100.0
    assert case["geometry"]["seabed_gap_m"] == 0.1


def test_evaluate_matches_engine_for_one_case():
    case = _matrix()[0]
    result = evaluate_case(case)
    inp = models.PipeSpanInput(
        od_m=0.3239, wt_m=0.0159, span_length_m=20.0, seabed_gap_m=0.1,
        current_velocity_ms=0.3, wave_velocity_ms=0.0, gamma_s=1.3,
    )
    from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
        SpanNaturalFrequency,
    )
    expected = SpanNaturalFrequency(inp).compute()
    assert result["fn_IL_hz"] == pytest.approx(expected.fn_IL_hz)
    assert result["fn_CF_hz"] == pytest.approx(expected.fn_CF_hz)
    assert result["allowable_span_m"] > 0
    assert result["governing_criterion"]
    assert result["status"] == "incomplete"


def test_longer_span_lowers_frequency_and_gap_is_kept():
    cases = [c for c in _matrix() if c["geometry"]["pipe"] == "p1"
             and c["geometry"]["seabed_gap_m"] == 0.5
             and c["environment"]["current_velocity_ms"] == 0.3]
    freqs = [evaluate_case(c)["fn_IL_hz"] for c in cases]
    assert [c["geometry"]["span_length_m"] for c in cases] == [20.0, 30.0, 40.0]
    assert freqs[0] > freqs[1] > freqs[2]
    # Pinned-pinned, no axial force, no sag: fn scales with 1/L^2.
    assert freqs[0] / freqs[2] == pytest.approx(4.0, rel=1e-9)


@pytest.mark.parametrize("field,value", [
    ("span_lengths_m", []), ("gaps_m", [-0.1]), ("current_velocities_ms", [math.nan]),
])
def test_bad_ranges_are_refused(field, value):
    kwargs = dict(pipes=PIPES, span_lengths_m=[20.0], gaps_m=[0.5],
                  current_velocities_ms=[0.5], catalogue=DIRECTORY)
    kwargs[field] = value
    with pytest.raises(ValueError):
        expand_cases(**kwargs)


def test_pipe_wall_must_be_less_than_half_od():
    with pytest.raises(ValueError, match="wall"):
        expand_cases(pipes=[{"name": "bad", "od_m": 0.3, "wt_m": 0.15}],
                     span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.5],
                     catalogue=DIRECTORY)
