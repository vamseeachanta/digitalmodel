"""Invariant tests for the mooring-resilience screening model.

Pure-logic checks always run. The checks that need the pre-computed atlases
(read from parquet) are skipped where no parquet engine is importable under the
test runner, so they never turn a green CI domain red on an environment quirk.
"""

import math
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.mooring_resilience import (
    Metocean,
    MooringConfig,
    ResilienceFactors,
    assess,
)
from digitalmodel.mooring_resilience.screening import (
    _fatigue_life_years,
    _traffic_light,
    chain_corrosion_life_factor,
)

BASE = MooringConfig(n_lines=8, mbl_kN=15000, line_area_mm2=22600,
                     anchor_diameter_m=5.0, anchor_length_m=20.0,
                     soil_su_kpa=60.0, water_depth_m=1000.0)


def _atlas_available() -> bool:
    """True if the atlases can actually be read (parquet engine present)."""
    try:
        from pathlib import Path

        from digitalmodel.parametric.atlas import Atlas
        from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT

        Atlas.load(Path(DEFAULT_ATLAS_ROOT), "fpso_mooring_full")
        return True
    except Exception:  # ImportError (no parquet engine) or missing atlas
        return False


needs_atlas = pytest.mark.skipif(
    not _atlas_available(), reason="atlas parquet engine unavailable under runner"
)


# --- pure-logic tests (no atlas) -------------------------------------------

def test_traffic_light_thresholds():
    assert _traffic_light(0.5, 5.0, escalate=False) == "GREEN"
    assert _traffic_light(0.9, 5.0, escalate=False) == "AMBER"
    assert _traffic_light(0.5, 1.5, escalate=False) == "AMBER"
    assert _traffic_light(1.2, 5.0, escalate=False) == "RED"
    assert _traffic_light(0.5, 0.5, escalate=False) == "RED"
    assert _traffic_light(0.5, 5.0, escalate=True) == "ESCALATE"


def test_fatigue_life_decreases_with_sea_state():
    f = ResilienceFactors()
    calm = _fatigue_life_years(Metocean(2.0, 11.0), BASE, f)
    rough = _fatigue_life_years(Metocean(5.0, 11.0), BASE, f)
    assert rough < calm
    # T-N with m=3: doubling stress range -> ~1/8 the life
    assert _fatigue_life_years(Metocean(4.0, 11.0), BASE, f) == pytest.approx(
        _fatigue_life_years(Metocean(2.0, 11.0), BASE, f) / 8.0, rel=1e-6)


def test_larger_chain_area_extends_fatigue_life():
    f = ResilienceFactors()
    thin = _fatigue_life_years(Metocean(4.0, 11.0),
                               MooringConfig(8, 15000, 15000, 5, 20, 60, 1000), f)
    thick = _fatigue_life_years(Metocean(4.0, 11.0),
                                MooringConfig(8, 15000, 30000, 5, 20, 60, 1000), f)
    assert thick > thin


def test_corrosion_grade_one_leaves_the_code_curve():
    life = _fatigue_life_years(Metocean(3.0, 11.0), BASE, ResilienceFactors())
    stress = 45.0 * 3.0 * 1e3 / 22600
    assert life == pytest.approx(6.0e10 / stress**3 / 3.15e6)


@pytest.mark.parametrize("grade, factor", [(1, 1.0), (4, 0.5092), (7, 0.2593)])
def test_corrosion_grade_reduces_chain_life(grade, factor):
    # 10**(-0.0977 (c - 1)), Lone et al., engrXiv 2377, Table 4 base case.
    assert chain_corrosion_life_factor(grade) == pytest.approx(factor, abs=1e-4)
    met = Metocean(3.0, 11.0)
    new = _fatigue_life_years(met, BASE, ResilienceFactors())
    used = _fatigue_life_years(met, BASE, ResilienceFactors(chain_corrosion_grade=grade))
    assert used / new == pytest.approx(factor, abs=1e-4)


@pytest.mark.parametrize("grade", [0.0, 7.5, math.nan])
def test_corrosion_grade_outside_scale_is_rejected(grade):
    with pytest.raises(ValueError):
        chain_corrosion_life_factor(grade)


# --- atlas-dependent tests --------------------------------------------------

@needs_atlas
def test_in_range_baseline_produces_finite_result():
    r = assess(BASE, Metocean(3.0, 11.0))
    assert math.isfinite(r.util_intact)
    assert math.isfinite(r.util_foundation)
    assert r.light in {"GREEN", "AMBER", "RED"}


@needs_atlas
def test_notes_state_the_chain_condition():
    met = Metocean(3.0, 11.0)
    assert any("new chain" in n for n in assess(BASE, met).notes)
    used = assess(BASE, met, ResilienceFactors(chain_corrosion_grade=5))
    assert any("corrosion grade 5" in n for n in used.notes)
    assert used.fatigue_margin < assess(BASE, met).fatigue_margin


@needs_atlas
def test_damaged_peak_exceeds_intact_peak():
    r = assess(BASE, Metocean(3.0, 11.0))
    assert r.t_damaged_kN > r.t_intact_kN


@needs_atlas
def test_out_of_range_escalates_not_extrapolates():
    r = assess(BASE, Metocean(9.0, 11.0))  # Hs outside atlas [2,5]
    assert r.light == "ESCALATE"
    assert math.isnan(r.util_intact)
    assert any("out of range" in n for n in r.notes)


@needs_atlas
def test_deeper_water_raises_tension_utilization():
    shallow = assess(MooringConfig(8, 15000, 22600, 5, 20, 60, 500),
                     Metocean(3.0, 11.0)).util_intact
    deep = assess(MooringConfig(8, 15000, 22600, 5, 20, 60, 1500),
                  Metocean(3.0, 11.0)).util_intact
    assert deep > shallow


@needs_atlas
def test_stronger_soil_reduces_foundation_utilization():
    soft = assess(MooringConfig(8, 15000, 22600, 5, 20, 25, 1000),
                  Metocean(3.0, 11.0)).util_foundation
    stiff = assess(MooringConfig(8, 15000, 22600, 5, 20, 100, 1000),
                   Metocean(3.0, 11.0)).util_foundation
    assert stiff < soft


@needs_atlas
def test_higher_mbl_reduces_tension_utilization():
    weak = assess(MooringConfig(8, 12000, 22600, 5, 20, 60, 1000),
                  Metocean(3.0, 11.0)).util_intact
    strong = assess(MooringConfig(8, 18000, 22600, 5, 20, 60, 1000),
                    Metocean(3.0, 11.0)).util_intact
    assert strong < weak


# --- citations -------------------------------------------------------------

def _write_e301_fixture(tmp_path):
    page = (tmp_path / "wikis" / "engineering" / "wiki" / "standards"
            / "dnv-os-e301.md")
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: DNV-OS-E301\npublisher: DNV\nrevision: 2021-07\n---\n# E301\n")
    abs_page = (tmp_path / "wikis" / "engineering-standards" / "wiki" / "standards"
                / "abs-position-mooring.md")
    abs_page.parent.mkdir(parents=True)
    abs_page.write_text(
        "---\ncode_id: ABS-POSITION-MOORING\npublisher: ABS\nrevision: 2022-04\n---\n# ABS\n")
    return tmp_path


def test_safety_factor_citations_resolve_and_match_factors(tmp_path):
    from digitalmodel.mooring_resilience import safety_factor_citations
    cites = safety_factor_citations(repo_root=_write_e301_fixture(tmp_path))
    f = ResilienceFactors()
    assert cites["intact"].value == f.fos_intact == 2.00
    assert cites["damaged"].value == f.fos_damaged == 1.43
    assert cites["foundation"].value == f.fos_foundation == 1.5
    for condition in ("intact", "damaged"):
        assert cites[condition].citation.code_id == "ABS-POSITION-MOORING"
        assert cites[condition].citation.revision == "2022-04"
        assert "quasi-static" in cites[condition].citation.section
    assert cites["foundation"].citation.code_id == "DNV-OS-E301"


def test_anchor_factor_locator_is_sec4_and_value_marked_assumed(tmp_path):
    """#6067: anchors sit in Ch.2 Sec.4 (Sec.2 is line tension); 1.5 is unconfirmed."""
    from digitalmodel.citations.registry import get_anchor_safety_factor
    cv = get_anchor_safety_factor(repo_root=_write_e301_fixture(tmp_path))
    assert cv.value == 1.5 and type(cv.value) is float
    section = cv.citation.section
    assert "Section 2" not in section and "Sec.2" not in section
    assert "assumption" in section and "suction" in section
    assert "assumption" in cv.citation.note


def test_anchor_factor_edition_and_locator_agree(tmp_path):
    """The emitted edition carries no locator read from another edition.

    The citation is July 2021; that clause was not read, so the section says so
    first, and the October 2010 locator appears only labelled as 2010.
    """
    from digitalmodel.citations.registry import get_anchor_safety_factor
    cv = get_anchor_safety_factor(repo_root=_write_e301_fixture(tmp_path))
    revision, section = cv.citation.revision, cv.citation.section
    assert revision == "2021-07"
    assert section.startswith("July 2021 clause and factor unverified"), section
    assert section.count("Ch.2 Sec.4") == section.count("Oct 2010 edition: Ch.2 Sec.4") == 1
    assert "unverified" in cv.citation.note


def test_safety_factor_citations_degrade_gracefully(tmp_path):
    import digitalmodel.mooring_resilience.screening as mod
    from digitalmodel.mooring_resilience import safety_factor_citations
    mod._CITATION_WARNED = False
    empty = tmp_path / "empty_clone"
    (empty / "wikis").mkdir(parents=True)  # valid clone, no E301 page
    with pytest.warns(RuntimeWarning):
        assert safety_factor_citations(repo_root=empty) == {}


# --- fail-closed inputs (c124 audit) -----------------------------------------

@pytest.mark.parametrize("mbl", [-15000.0, 0.0, math.nan, math.inf, True, None])
def test_invalid_mbl_is_refused_not_green(mbl):
    cfg = MooringConfig(8, mbl, 22600, 5.0, 20.0, 60.0, 1000.0)
    with pytest.raises((ValueError, TypeError)):
        assess(cfg, Metocean(3.0, 11.0))


@pytest.mark.parametrize("field,value", [
    ("fos_intact", 0.0), ("fos_damaged", math.nan), ("fos_foundation", 0.5),
    ("redistribution", -1.3), ("redistribution", 0.9),
    ("dyn_tension_per_Hs_kN", -45.0), ("sn_a_D", -6.0e10), ("sn_a_D", math.nan),
    ("sn_m", 0.0), ("design_life_years", math.nan), ("fos_intact", True),
])
def test_invalid_factor_is_refused_not_green(field, value):
    with pytest.raises((ValueError, TypeError)):
        assess(BASE, Metocean(3.0, 11.0), ResilienceFactors(**{field: value}))


def _example_dir():
    return Path(__file__).resolve().parents[3] / "examples" / "marine_ops" / "mooring_resilience"


def test_example_foundation_factor_labelled_assumed():
    """The example README and its generator call 1.5 assumed, not DNV-sourced."""
    for name in ("README.md", "run_resilience_curves.py"):
        text = (_example_dir() / name).read_text(encoding="utf-8")
        row = next(line for line in text.splitlines() if line.startswith("| Foundation"))
        assert "assumed" in row and "DNV" not in row, (name, row)


def test_onepager_line_factors_match_screen_defaults():
    """The one-pager advertises the factors the linked example actually uses."""
    from scripts.capabilities.build_onepagers import SPECS
    spec = next(s for s in SPECS if s["id"] == "mooring-resilience")
    f = ResilienceFactors()
    text = " ".join([spec["std"], *spec["bullets"]])
    assert "2SK" not in text and "1.67" not in text and "1.25" not in text
    assert f"{f.fos_intact:.2f}" in text and f"{f.fos_damaged:.2f}" in text
    assert "ABS" in text and "quasi-static" in text
    assert "assumed" in spec["bullets"][1]


def test_published_screen_matches_fpso_grid(tmp_path, monkeypatch):
    """Reproduce the example from the Hs=3 m, Tp=11 s grid rows (#5973)."""
    from examples.marine_ops.mooring_resilience import run_resilience_curves as curves
    from digitalmodel.parametric.atlas import Atlas
    from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT

    grid = Atlas.load(DEFAULT_ATLAS_ROOT, "fpso_mooring_full").grid
    rows = grid[(grid.Hs == 3) & (grid.Tp == 11)].set_index("water_depth_m")
    tension_mn = rows["max_line_tension_N"] / 1e6
    # 15 MN line MBL, ABS April 2022 Sec. 3/7.7 Table 3 line factors
    # and the example's assumed one-line redistribution of 1.30.
    intact = 2.00 * tension_mn[1000] / 15
    damaged = 1.43 * 1.30 * tension_mn[1000] / 15
    assert intact > 1 > damaged

    published = (_example_dir() / "README.md").read_text(encoding="utf-8")
    assert curves.BASE.n_lines == 8
    assert "8-line spread" in published
    assert f"intact utilisation **{intact:.2f}**" in published
    assert f"damaged utilisation **{damaged:.2f}**" in published
    assert f"{tension_mn[1000]:.3f} MN" in published
    assert f"{15 / 2 - tension_mn[1000]:+.3f} MN" in published
    assert "**RED**" in published.split("## Baseline unit")[1].split("## Curves")[0]
    assert f"{tension_mn[500]:.2f} MN to {tension_mn[1500]:.2f} MN" in published

    monkeypatch.setattr(curves, "OUT", tmp_path)
    paths = [tmp_path / f"{name}.png" for name in (
        "resilience_vs_Hs", "util_intact_vs_damaged", "foundation_vs_soil",
        "resilience_map_Hs_depth",
    )]
    assert curves.write_report(paths).read_text(encoding="utf-8") == published


@pytest.mark.parametrize("plot", [
    "curve_intact_vs_damaged", "curve_foundation_vs_soil", "curve_vs_Hs",
])
def test_screen_curves_show_full_range(plot, monkeypatch, tmp_path):
    from examples.marine_ops.mooring_resilience import run_resilience_curves as curves

    figures = []
    monkeypatch.setattr(curves, "OUT", tmp_path)
    monkeypatch.setattr(curves.plt.Figure, "savefig", lambda fig, *a, **kw: figures.append(fig))
    getattr(curves, plot)()
    for ax in figures[0].axes:
        low, high = ax.get_ylim()
        for line in ax.lines:
            assert low <= min(line.get_ydata()) <= max(line.get_ydata()) <= high


@pytest.fixture
def reference_loads(monkeypatch):
    # Synthetic atlas predictions in N and kN, respectively.
    import digitalmodel.mooring_resilience.screening as screening
    from types import SimpleNamespace

    def atlas(root, name):
        value = 6e6 if name == "fpso_mooring_full" else 22855.087
        prediction = SimpleNamespace(value=value, in_range=True, reason="")
        return SimpleNamespace(predict=lambda point: prediction)

    monkeypatch.setattr(screening, "_atlas", atlas)
    return replace(BASE, mbl_kN=16000, water_depth_m=500)


@pytest.mark.parametrize("count", [0, 1, True, 2.5])
def test_broken_line_requires_survivors(reference_loads, count):
    with pytest.raises((ValueError, TypeError), match="n_lines"):
        assess(replace(reference_loads, n_lines=count), Metocean(3, 11))


def test_only_reference_line_count_has_tension(reference_loads):
    # parametric.generate._FPSO_REF_MOORING fixes the spread at eight lines.
    assert assess(reference_loads, Metocean(3, 11)).light == "GREEN"
    result = assess(replace(reference_loads, n_lines=12), Metocean(3, 11))
    assert result.light == "ESCALATE"
    assert math.isnan(result.t_damaged_kN)
    assert any("n_lines" in note for note in result.notes)


@pytest.mark.parametrize("hs,coefficient,exponent", [
    (5, 45, np.uint8(3)), (np.int8(5), 45, 3), (np.int8(5), np.int8(45), 3),
])
def test_integer_fatigue_inputs_preserve_stress_and_slope(reference_loads, hs, coefficient, exponent):
    factors = ResilienceFactors(sn_m=exponent, dyn_tension_per_Hs_kN=coefficient)
    met = Metocean(hs, 11)
    # Studless chain T-N curve, 225 kN range over 22600 mm².
    life = 6e10 / (225000 / 22600)**3 / 3.15e6
    assert _fatigue_life_years(met, reference_loads, factors) == pytest.approx(life)
    result = assess(reference_loads, met, factors)
    assert result.fatigue_margin == pytest.approx(life / 25)
    assert result.light == "RED"


@pytest.mark.parametrize("bad", [False, 0, "", {}])
def test_only_none_selects_default_factors(reference_loads, bad):
    with pytest.raises(TypeError, match="factors"):
        assess(reference_loads, Metocean(3, 11), bad)


def test_corrosion_grade_cannot_be_a_flag():
    with pytest.raises(TypeError, match="grade"):
        chain_corrosion_life_factor(True)


def test_decimal_strength_and_life(reference_loads):
    result = assess(replace(reference_loads, mbl_kN=Decimal("16000")), Metocean(3, 11),
                    ResilienceFactors(design_life_years=Decimal("25")))
    assert result.util_intact == pytest.approx(2 * 6000 / 16000)
    assert result.fatigue_margin == pytest.approx(6e10 / (135000 / 22600)**3 / 3.15e6 / 25)
