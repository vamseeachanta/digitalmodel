"""Issue #7989: riser_study input refusals (F1, F2) and hand-checked batch values.

The exports are ASSUMED synthetic records from the module's own test pattern;
no solver result, project data or standard value is used.
"""

from pathlib import Path

import pytest

from digitalmodel.subsea.riser_study.results_exchange import portable_path, validate_result
from digitalmodel.subsea.riser_study.riser_strength_runs import build_strength


@pytest.mark.parametrize("window", [True, False, "50", None, [50]])
def test_touchdown_window_that_is_not_a_number_is_value_error(tmp_path, window):
    # F1: True passed the check as 1 m; text, None and a list raised TypeError.
    with pytest.raises(ValueError, match="touchdown window"):
        build_strength(tmp_path / "results", tmp_path / "out", reference_pair="R08-W1",
                       touchdown_window_m=window)
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("pair", [None, 8, b"R08-W1", ["R08-W1"]])
def test_reference_pair_that_is_not_text_is_value_error(tmp_path, pair):
    # F1: a reference pair that is not text raised TypeError from re.fullmatch.
    with pytest.raises(ValueError, match="reference pair"):
        build_strength(tmp_path / "results", tmp_path / "out", reference_pair=pair,
                       touchdown_window_m=50)


@pytest.mark.parametrize("kind", [["strength"], {"strength": 1}, None, 1])
def test_unknown_result_kind_is_value_error(kind):
    # F2: an unhashable kind raised TypeError ("unhashable type").
    with pytest.raises(ValueError, match="unknown result kind"):
        validate_result({}, kind)


@pytest.mark.parametrize("value", [None, 5, b"exports/a.json", Path("exports/a.json")])
def test_result_file_that_is_not_text_is_value_error(value):
    # F2: portable_path raised TypeError for a value that is not text.
    with pytest.raises(ValueError, match="portable relative path"):
        portable_path(value)


def test_valid_inputs_keep_their_behaviour():
    assert portable_path("exports/synthetic.json") == "exports/synthetic.json"
    with pytest.raises(ValueError, match="no strength.json"):
        build_strength(Path("/nonexistent-riser-results"), Path("/nonexistent-riser-out"),
                       reference_pair="R08-W1", touchdown_window_m=50.0)
