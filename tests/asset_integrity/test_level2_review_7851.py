"""Level 2 screening boundaries, synthetic inches (#7851, report revision C)."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.applicability import API579_FOLIAS_LAMBDA_FLAG
from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine


@pytest.mark.parametrize("field", [
    "nominal_od_in", "nominal_wt_in", "t_min_in", "rsf_a", "fca_in",
    "row_spacing_in", "flaw_length_in",
])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -1, True, "0.25"])
def test_invalid_scalars(field, bad):
    args = dict(nominal_od_in=12.0, nominal_wt_in=0.5, t_min_in=0.25)
    args[field] = bad
    with pytest.raises(ValueError, match=field):
        Level2Engine("LML", **args)


@pytest.mark.parametrize("field", [
    "assessment_type", "nominal_od_in", "nominal_wt_in", "t_min_in", "rsf_a", "fca_in",
])
def test_missing_required_input(field):
    args = dict(assessment_type="GML", nominal_od_in=12.0, nominal_wt_in=0.5, t_min_in=0.25)
    args[field] = None
    with pytest.raises(ValueError, match=field):
        Level2Engine(**args)


@pytest.mark.parametrize("method", ["evaluate", "local_loss_projection_domain"])
@pytest.mark.parametrize("grid", [
    None, "0.5", True, pd.DataFrame(), pd.DataFrame([[None]]), pd.DataFrame([[math.nan]]),
    pd.DataFrame([[True]]), pd.DataFrame([["0.5"]]), pd.DataFrame([[0.4j]]),
    pd.DataFrame([[-0.1]]), pd.DataFrame([[math.inf]]), pd.DataFrame([[6.0]]),
])
def test_unusable_readings(method, grid):
    engine = Level2Engine("LML", 12.0, 0.5, 0.25, row_spacing_in=1.0)
    with pytest.raises(ValueError, match="grid"):
        getattr(engine, method)(grid)


@pytest.mark.parametrize("labels", [["0", "1"], [False, True], [0, math.nan]])
def test_labels_must_be_real_coordinates(labels):
    frame = pd.DataFrame([[0.4], [0.5]], index=labels)
    with pytest.raises(ValueError, match="row_spacing_in"):
        Level2Engine("LML", 12.0, 0.5, 0.25).evaluate(frame)


@pytest.mark.parametrize("missing", [None, math.nan])
def test_partial_grid_is_never_qualified(missing):
    frame = pd.DataFrame([[0.5, missing], [0.5, 0.5]])
    engine = Level2Engine("LML", 12.0, 0.5, 0.25, row_spacing_in=1.0)
    result = engine.evaluate(frame)
    assert result["verdict"] == "NOT_EVALUATED"
    assert "ACCEPT" not in result.values()
    with pytest.raises(ValueError, match="grid"):
        engine.local_loss_projection_domain(frame)


@pytest.mark.parametrize("kind", ["GML", "LML"])
@pytest.mark.parametrize("missing", [None, math.nan, pd.NA])
def test_fully_missing_column_keeps_its_diagnostic(kind, missing):
    # pandas gives an all-None column object dtype; it is absent evidence, not text.
    frame = pd.DataFrame([[0.5, missing], [0.5, missing]])
    engine = Level2Engine(kind, 12.0, 0.5, 0.25, row_spacing_in=1.0)
    result = engine.evaluate(frame)
    assert (result["verdict"], result["rsf"], result["unmeasured_cells"]) == (
        "NOT_EVALUATED", 1.0, 2)
    with pytest.raises(ValueError, match="grid"):
        engine.local_loss_projection_domain(frame)


@pytest.mark.parametrize("cells", [
    [None, "0.4"], [None, True], [None, np.bool_(True)], [None, 0.4j],
    [pd.NaT, pd.NaT], [None, np.timedelta64(1, "D")], [None, np.datetime64("NaT")],
])
def test_object_column_with_any_reading_is_refused(cells):
    frame = pd.DataFrame({"a": [0.5, 0.5], "b": pd.Series(cells, dtype=object)})
    with pytest.raises(ValueError, match="real numbers"):
        Level2Engine("LML", 12.0, 0.5, 0.25, row_spacing_in=1.0).evaluate(frame)


def test_int32_grid_is_read_as_wall():
    frame = pd.DataFrame(np.full((2, 2), 1, dtype=np.int32))
    result = Level2Engine("GML", 12.0, 0.5, 0.25).evaluate(frame)
    assert (result["verdict"], result["rsf"]) == ("ACCEPT", 1.0)


@pytest.mark.parametrize("kind", ["GML", "LML"])
@pytest.mark.parametrize("allowance", [0.0, 0.02])
def test_zero_ligament_cannot_pass_on_the_average(kind, allowance):
    # H10: net minimum = 0 even though net mean >= 0.360 > required 0.250 in.
    frame = pd.DataFrame([[allowance, 0.5], [0.5, 0.5]])
    result = Level2Engine(kind, 12.0, 0.5, 0.25, fca_in=allowance).evaluate(frame)
    assert result["t_mm_in"] == 0.0
    assert result["t_am_in"] == pytest.approx((1.5 + allowance) / 4 - allowance)
    assert result["verdict"] == "FAIL_LEVEL_2"


def test_cap_withholds_only_favourable_verdicts():
    # H12: L = 25 in, lambda > 20, diagnostic M = sqrt(193).
    engine = Level2Engine("LML", 12.75, 0.55, 12750 / 74880, flaw_length_in=25)
    for wall, verdict in [(0.47, "NOT_EVALUATED"), (0.30, "FAIL_LEVEL_2")]:
        frame = pd.DataFrame([[0.50, wall]])
        result = engine.evaluate(frame)
        r = wall / 0.50
        assert result["rsf"] == pytest.approx(r * math.sqrt(193) / (math.sqrt(193) - 1 + r))
        assert result["applicability"].flags == [API579_FOLIAS_LAMBDA_FLAG]
        assert result["verdict"] == verdict
        assert "ACCEPT" not in result.values()
        assert engine.local_loss_projection_domain(frame) is None


def test_long_flaw_projection_requires_unity_on_both_bases():
    # For L=100 in lambda exceeds 20. With a 0.020 in allowance the
    # required-wall basis reaches Rt=1 at 0.270 in measured thickness.
    engine = Level2Engine("LML", 12, 0.5, 0.25, flaw_length_in=100, fca_in=0.02)
    assert engine.local_loss_projection_domain(pd.DataFrame([[0.4]])) == (0.27, 0.4)
    # Uniform remote wall follows the minimum until it leaves the mask.
    assert engine.local_loss_projection_domain(pd.DataFrame([[0.5, 0.5]])) == (0.27, 0.5)
    # A thicker remote cell prevents Rt=1 even at the current minimum.
    assert engine.local_loss_projection_domain(pd.DataFrame([[0.5, 0.48]])) is None


def test_no_projection_from_row_counts():
    engine = Level2Engine("LML", 12, 0.5, 0.25)
    with pytest.raises(ValueError, match="row_spacing_in"):
        engine.local_loss_projection_domain(pd.DataFrame([[0.4], [0.5]]))


@pytest.mark.parametrize("kind", ["GML", "LML"])
@pytest.mark.parametrize("wall", [0.090, 0.100])
def test_consumed_wall_fails_assessment_but_cannot_start_projection(kind, wall):
    # PR #8684: 0.090 - 0.100 = -0.010 in, or zero at equality.
    engine = Level2Engine(kind, 12, 0.5, 0.25, fca_in=0.100, row_spacing_in=1.0)
    grid = pd.DataFrame([[wall]])
    result = engine.evaluate(grid)
    assert result["verdict"] == "FAIL_LEVEL_2"
    assert result["t_mm_in"] == pytest.approx(wall - 0.100)
    assert result["rsf"] == 0.0
    # Even with a passing net mean of at least 0.2975 in, the minimum governs.
    mixed = engine.evaluate(pd.DataFrame([[wall, 0.5], [0.5, 0.5]]))
    assert mixed["t_am_in"] == pytest.approx((wall + 1.5) / 4 - 0.100)
    assert mixed["verdict"] == "FAIL_LEVEL_2"
    if kind == "LML":
        with pytest.raises(ValueError, match="after FCA"):
            engine.local_loss_projection_domain(grid)


@pytest.mark.parametrize("allowance", [0.0, 0.100])
def test_gml_average_cannot_clear_a_thin_spot(allowance):
    # PR #8684: net mean (0.010 + 3 x 0.450)/4 = 0.340 in, twice t_min.
    grid = pd.DataFrame([[0.010, 0.450], [0.450, 0.450]]) + allowance
    result = Level2Engine("GML", 12, 0.5, 0.170, fca_in=allowance).evaluate(grid)
    assert result["t_mm_in"] == pytest.approx(0.010)
    assert result["t_am_in"] == pytest.approx(0.340)
    assert result["rsf"] == 1.0
    assert result["verdict"] == "NOT_EVALUATED"
    assert "Part 4" in result["not_evaluated"]["minimum_thickness"]
    assert "ACCEPT" not in result.values()


def test_gml_minimum_and_mean_at_and_below_the_screening_threshold():
    engine = Level2Engine("GML", 12, 0.5, 0.250, rsf_a=0.9)
    # H9 threshold: 0.900 x 0.250 = 0.225 in. Preserve equality and definite failures.
    equal = engine.evaluate(pd.DataFrame([[0.225, 0.225]]))
    assert equal["verdict"] == "ACCEPT"
    assert "minimum_thickness" in equal["not_evaluated"]
    assert engine.evaluate(pd.DataFrame([[0.224, 0.226]]))["verdict"] == "NOT_EVALUATED"
    assert engine.evaluate(pd.DataFrame([[0.224, 0.224]]))["verdict"] == "FAIL_LEVEL_2"
    assert not engine.evaluate(pd.DataFrame([[0.250, 0.500]]))["not_evaluated"]


@pytest.mark.parametrize("bad", [0, 1.01])
def test_rsf_threshold_out_of_range(bad):
    with pytest.raises(ValueError, match="rsf_a"):
        Level2Engine("GML", 12, 0.5, 0.25, rsf_a=bad)


@pytest.mark.parametrize("scale", [1e-200, 1e200])
def test_shell_geometry_must_be_representable(scale):
    engine = Level2Engine("LML", 12 * scale, scale, scale, flaw_length_in=scale)
    with pytest.raises(ValueError, match="Folias"):
        engine.evaluate(pd.DataFrame([[0.5 * scale]]))


def test_short_flaw_rsf_tie_does_not_hide_unchecked_width():
    # Mt=1 gives unity on both bases, but 0.400/0.500 < 1 on the remote basis.
    engine = Level2Engine("LML", 12, 0.5, 0.25, flaw_length_in=0.1)
    result = engine.evaluate(pd.DataFrame([[0.4, 0.5]]))
    assert result["rsf"] == 1.0
    assert "circumferential_extent" in result["not_evaluated"]


def test_uniform_remote_wall_keeps_unity_at_the_long_flaw_boundary():
    engine = Level2Engine("LML", 12, 0.3, 0.25, flaw_length_in=100)
    frame = pd.DataFrame([[0.3] * 10])
    result = engine.evaluate(frame)
    assert result["rt"] == 1.0
    assert result["applicability"].ok
    assert engine.local_loss_projection_domain(frame) == (0.25, 0.3)
