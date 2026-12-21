import importlib.util
import math
from pathlib import Path

import pytest


@pytest.fixture
def baltic():
    script = Path(__file__).resolve().parents[2] / "scripts/update_baltic_moorings_10m_catenary.py"
    spec = importlib.util.spec_from_file_location("baltic_catenary", script)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_shipped_line_rejected_before_anchor_generation(baltic, tmp_path, monkeypatch, capsys):
    monkeypatch.setattr(baltic, "baltic_dir", tmp_path)
    monkeypatch.setattr(baltic, "generate_mooring_line_yaml",
                        lambda *args: pytest.fail("anchor generation reached"))
    with pytest.raises(ValueError, match="pretension"):
        baltic.update_mooring_lines()
    assert list(tmp_path.iterdir()) == []
    assert "Vertical drop: 8.5m" in capsys.readouterr().out


def test_uniform_chain_closes_at_touchdown(baltic):
    # w = 1 kN/m, drop = 1 m, T = 5 kN. H = T - w*z = 4 kN,
    # so V = 3 kN, suspended arc = 3 m, and x = 4*asinh(3/4) = 4*ln(2).
    reach, touchdown, grounded = baltic.calculate_catenary_anchor_position(
        -1, 2, 1, 0, 5, 1, 0, pretension=5,
    )
    assert grounded == pytest.approx(3)
    assert touchdown == pytest.approx(4 * math.log(2))
    assert reach == pytest.approx(touchdown + grounded)


@pytest.mark.parametrize(("top", "bottom"), [(4, 5), (1, 1)])
def test_touchdown_must_lie_on_bottom_chain(baltic, top, bottom):
    # The 3 m suspended arc would touch down within the top chain or beyond the anchor.
    with pytest.raises(ValueError, match="bottom"):
        baltic.calculate_catenary_anchor_position(-1, 2, top, 0, bottom, 1, 0, 5)


def test_finite_loaded_clump_requires_load_model(baltic):
    # T exceeds the suspended weight for any bottom-chain lift-off length here.
    with pytest.raises(ValueError, match="clump.*model"):
        baltic.calculate_catenary_anchor_position(-1, 4, 1, 2, 8, 1, 4, 20)


def test_touchdown_at_anchor_survives_roundoff(baltic):
    # The 3 m suspended arc ends exactly at the anchor; 3 - 2.3 rounds above 0.7.
    assert 3 - 2.3 > 0.7
    reach, touchdown, grounded = baltic.calculate_catenary_anchor_position(
        -1, 2, 2.3, 0, 0.7, 1, 0, pretension=5,
    )
    assert grounded == 0
    assert reach == touchdown == pytest.approx(4 * math.log(2))


def test_vertical_chain_without_horizontal_tension_rejected(baltic):
    # T = w*z leaves H = 0.
    with pytest.raises(ValueError, match="insufficient"):
        baltic.calculate_catenary_anchor_position(-1, 2, 0, 0, 5, 1, 0, pretension=1)
