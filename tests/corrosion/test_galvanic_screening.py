# ABOUTME: Tests for galvanic compatibility screening (preliminary anodic-index
# ABOUTME: method): symmetry, known couples, monotonicity, matrix, env ordering.
"""Tests for :mod:`digitalmodel.corrosion.galvanic_screening`."""

import itertools
from pathlib import Path

import pytest

from digitalmodel.corrosion.galvanic_screening import (
    ANODIC_INDEX_V,
    ENVIRONMENTS,
    compatibility_matrix,
    screen_couple,
    verdict_for_delta,
    verdict_rank,
)

METALS = list(ANODIC_INDEX_V)
ENVS = list(ENVIRONMENTS)


def test_explorer_distinguishes_dexter_row_from_grade_assumption():
    path = Path(__file__).resolve().parents[2] / "docs/api/corrosion/galvanic-compatibility-explorer.html"
    page = " ".join(path.read_text(encoding="utf-8").split())
    assert "300 series stainless steels, −0.00 to −0.15 V vs SCE" in page
    assert "assume this row applies to passive 304 and 316" in page
    assert "crevices" in page and "−0.5 V" in page


class TestAnodicIndexTable:
    def test_published_anchor_values(self):
        # Anchor points of the published preliminary anodic-index table.
        assert ANODIC_INDEX_V["gold"] == 0.00
        assert ANODIC_INDEX_V["silver"] == 0.15
        assert ANODIC_INDEX_V["carbon_steel"] == 0.85
        assert ANODIC_INDEX_V["zinc"] == 1.25
        assert ANODIC_INDEX_V["magnesium"] == 1.75

    def test_thresholds_published_rule(self):
        assert ENVIRONMENTS["harsh_marine"] == 0.15
        assert ENVIRONMENTS["normal_industrial"] == 0.25
        assert ENVIRONMENTS["controlled_indoor"] == 0.50


class TestScreenCouple:
    @pytest.mark.parametrize("env", ENVS)
    def test_symmetry(self, env):
        for a, b in itertools.combinations(METALS, 2):
            r_ab = screen_couple(a, b, env)
            r_ba = screen_couple(b, a, env)
            assert r_ab.verdict == r_ba.verdict
            assert r_ab.delta_v == r_ba.delta_v
            assert r_ab.anodic == r_ba.anodic
            assert r_ab.cathodic == r_ba.cathodic

    @pytest.mark.parametrize("env", ENVS)
    @pytest.mark.parametrize("metal", METALS)
    def test_same_metal_zero_delta_ok(self, metal, env):
        r = screen_couple(metal, metal, env)
        assert r.delta_v == 0.0
        assert r.verdict == "OK"
        assert r.anodic is None and r.cathodic is None

    def test_zinc_carbon_steel_harsh_marine(self):
        # Known result: galvanized steel — zinc sacrificial to steel,
        # dV = 1.25 - 0.85 = 0.40 V > 0.15 V allowable in harsh marine.
        r = screen_couple("zinc", "carbon_steel", "harsh_marine")
        assert r.delta_v == pytest.approx(0.40)
        assert r.verdict in ("PROTECT", "MARGINAL")
        assert r.verdict == "PROTECT"  # 0.40 > 0.15 + 0.05
        assert r.anodic == "zinc"
        assert r.cathodic == "carbon_steel"

    @pytest.mark.parametrize("steel", ["stainless_316_passive", "stainless_304_passive"])
    def test_passive_stainless_is_cathodic_to_copper(self, steel):
        # Dexter, Table 1. The closest ends differ by 0.28 - 0.15 = 0.13 V.
        r = screen_couple(steel, "copper")
        assert r.anodic == "copper" and r.cathodic == steel
        assert r.delta_v == pytest.approx(.36)  # widest separation, 0 - (-0.36)
        assert "flowing-seawater" in " ".join(r.notes)
        assert "MIL-F-14072D" not in " ".join(r.notes)
        assert screen_couple(steel, "copper", "normal_industrial").verdict == "PROTECT"
        assert r.verdict == "PROTECT"
        assert compatibility_matrix().loc["copper", steel] == "PROTECT"

    @pytest.mark.parametrize("steel", ["stainless_316_passive", "stainless_304_passive"])
    @pytest.mark.parametrize("env", ["harsh_marine", "normal_industrial"])
    @pytest.mark.parametrize("metal, gap", [("gold", 0.50), ("silver", 0.35)])
    def test_noble_metals_use_stainless_group_index(self, steel, env, metal, gap):
        # MIL-F-14072D Table VI heuristic: 0.50 minus 0.00 or 0.15 V.
        r = screen_couple(steel, metal, env)
        assert r.delta_v == pytest.approx(gap)
        assert r.verdict == "PROTECT"
        assert (r.anodic, r.cathodic) == (steel, metal)

    @pytest.mark.parametrize("steel", ["stainless_316_passive", "stainless_304_passive"])
    @pytest.mark.parametrize("metal, gap", [
        ("carbon_steel", 0.35), ("cast_iron", 0.35),
        ("aluminum_alloy", 0.40), ("cadmium_plated", 0.45), ("copper", 0.15),
    ])
    def test_indoor_stainless_uses_group_index(self, steel, metal, gap):
        # Table VI group differences from 0.50 V, all within the indoor limit.
        r = screen_couple(steel, metal, "controlled_indoor")
        assert r.delta_v == pytest.approx(gap)
        assert r.verdict == "OK"
        assert "flowing-seawater" not in " ".join(r.notes)

    def test_marginal_band(self):
        # dV = 0.20 V: 0.05 V over the harsh-marine allowable -> MARGINAL,
        # but OK in normal_industrial (0.25 V allowable).
        r = screen_couple("silver", "copper", "harsh_marine")
        assert r.delta_v == pytest.approx(0.20)
        assert r.verdict == "MARGINAL"
        assert (
            screen_couple("silver", "copper",
                          "normal_industrial").verdict == "OK"
        )

    @pytest.mark.parametrize("env", ENVS)
    def test_monotone_larger_delta_never_improves(self, env):
        # Sort couples by delta_v; verdict rank must be non-decreasing.
        results = [screen_couple(a, b, env)
                   for a, b in itertools.combinations_with_replacement(METALS, 2)]
        results.sort(key=lambda r: r.delta_v)
        ranks = [verdict_rank(r.verdict) for r in results]
        assert ranks == sorted(ranks)

    @pytest.mark.parametrize("env", ENVS)
    def test_anodic_member_matches_screening_basis(self, env):
        for a, b in itertools.combinations(METALS, 2):
            r = screen_couple(a, b, env)
            if env != "controlled_indoor" and {a, b} in (
                {"copper", "stainless_304_passive"}, {"copper", "stainless_316_passive"}
            ):
                assert r.anodic == "copper"
                assert r.delta_v == pytest.approx(0.36)
            else:
                assert r.delta_v == pytest.approx(abs(ANODIC_INDEX_V[a] - ANODIC_INDEX_V[b]))
                if r.anodic is not None:
                    assert ANODIC_INDEX_V[r.anodic] > ANODIC_INDEX_V[r.cathodic]

    def test_area_ratio_note_present_for_dissimilar(self):
        r = screen_couple("aluminum_alloy", "stainless_316_passive",
                          "harsh_marine")
        assert any("area ratio" in n or "cathode/anode" in n for n in r.notes)

    def test_unknown_metal_raises(self):
        with pytest.raises(KeyError, match="Unknown metal"):
            screen_couple("unobtainium", "zinc", "harsh_marine")

    def test_unknown_environment_raises(self):
        with pytest.raises(KeyError, match="Unknown environment"):
            screen_couple("zinc", "copper", "outer_space")

    def test_custom_thresholds_parameterizable(self):
        strict = {"lab": 0.01}
        r = screen_couple("copper", "cupronickel", "lab", environments=strict)
        assert r.allowable_delta_v == 0.01
        assert r.verdict == "OK"  # same group, delta 0.0


class TestCompatibilityMatrix:
    @pytest.mark.parametrize("env", ENVS)
    def test_shape_and_diagonal(self, env):
        m = compatibility_matrix(env)
        n = len(METALS)
        assert m.shape == (n, n)
        assert list(m.index) == METALS
        assert list(m.columns) == METALS
        for metal in METALS:
            assert m.loc[metal, metal] == "OK"

    def test_symmetric(self):
        m = compatibility_matrix("harsh_marine")
        assert m.equals(m.T)

    def test_matches_screen_couple(self):
        m = compatibility_matrix("normal_industrial")
        for a, b in itertools.combinations(METALS, 2):
            assert m.loc[a, b] == screen_couple(a, b, "normal_industrial").verdict

    def test_metal_subset(self):
        subset = ["zinc", "carbon_steel", "copper"]
        m = compatibility_matrix("harsh_marine", metals=subset)
        assert m.shape == (3, 3)
        assert m.loc["zinc", "carbon_steel"] == "PROTECT"


class TestEnvironmentOrdering:
    def test_harsh_strictest_controlled_most_permissive(self):
        # For every couple, moving harsh -> normal -> controlled must never
        # worsen the verdict.
        order = ["harsh_marine", "normal_industrial", "controlled_indoor"]
        for a, b in itertools.combinations_with_replacement(METALS, 2):
            ranks = [verdict_rank(screen_couple(a, b, e).verdict)
                     for e in order]
            assert ranks == sorted(ranks, reverse=True)

    def test_thresholds_strictly_increasing(self):
        assert (ENVIRONMENTS["harsh_marine"]
                < ENVIRONMENTS["normal_industrial"]
                < ENVIRONMENTS["controlled_indoor"])


@pytest.mark.parametrize("options", [{"environments": {"site": True}},
                                     {"environments": {"site": .15}, "marginal_band_v": False}])
def test_boolean_thresholds(options):
    with pytest.raises(ValueError):
        screen_couple("zinc", "carbon_steel", "site", **options)
    with pytest.raises(ValueError):
        compatibility_matrix("site", **options)


@pytest.mark.parametrize("value", [True, -.4, float("inf"), float("nan")])
@pytest.mark.parametrize("index", range(3))
def test_direct_voltage_domain(index, value):
    args = [.4, .15, .05]
    args[index] = value
    with pytest.raises(ValueError):
        verdict_for_delta(*args)


def test_screening_basis():
    notes = " ".join(screen_couple("carbon_steel", "aluminum_alloy").notes)
    assert "MIL-F-14072D" in notes and "preliminary" in notes.lower()


def test_custom_band_reports_excess_and_width():
    notes = " ".join(screen_couple("zinc", "carbon_steel", marginal_band_v=.3).notes)
    assert "0.25 V over" in notes and "0.3 V band" in notes


def test_area_scaling_is_conditional():
    notes = " ".join(screen_couple("copper", "carbon_steel").notes)
    assert "cathodic control" in notes and "electrolyte" in notes
