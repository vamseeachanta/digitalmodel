"""Legacy compatibility integration tests.

Each test feeds a legacy input format to the real adapter that still accepts
it and checks a hand-worked engineering value. The previous version of this
module patched modules that do not exist (``digitalmodel.migration``,
``digitalmodel.import``) and asserted its own mock return values (#4982).
"""

import math

import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.data_loader import (
    parse_legacy_json,
)
from digitalmodel.marine_ops.marine_analysis.catenary.adapter import (
    catenaryEquation,
)
from digitalmodel.materials import (
    legacy_smts_psi_dict,
    legacy_smys_psi_dict,
    smts_mpa,
    smys_mpa,
)
from digitalmodel.materials.grades import PSI_PER_MPA

pytestmark = pytest.mark.integration


class TestLegacyCatenaryDictApi:
    """The legacy catenaryMethods dict API (force method)."""

    def test_force_method_matches_hand_worked_catenary(self):
        # F = 100 kN top tension, w = 500 N/m, d = 100 m.
        # TH = F - w d = 50 000 N; a = TH / w = 100 m
        # S = sqrt(d^2 + 2 d a) = sqrt(30 000) = 173.2051 m
        # X = a asinh(S / a) = 100 asinh(1.732051) = 131.6958 m
        # W = w S = 86 602.54 N
        result = catenaryEquation(
            {"F": 100000.0, "w": 500.0, "d": 100.0, "X": None, "q": None}
        )
        assert math.isclose(result["THorizontal"], 50000.0, rel_tol=1e-9)
        assert math.isclose(result["S"], math.sqrt(30000.0), rel_tol=1e-9)
        assert math.isclose(result["S"], 173.2051, rel_tol=1e-6)
        assert math.isclose(result["X"], 131.6958, rel_tol=1e-6)
        assert math.isclose(result["W"], 86602.54, rel_tol=1e-6)
        # The legacy keys survive in the returned dict.
        assert result["F"] == 100000.0 and result["d"] == 100.0

    def test_force_method_without_weight_is_refused(self):
        with pytest.raises(ValueError, match="w"):
            catenaryEquation({"F": 100000.0, "d": 100.0, "X": None, "q": None})


class TestLegacyApi5lPsiDicts:
    """The legacy asset_integrity SMYS/SMTS psi dicts, rebuilt from the matrix."""

    def test_smys_psi_uses_the_ksi_designation(self):
        # Legacy convention: X65 -> 65 ksi -> 65 000 psi, not 450 MPa in psi.
        smys = legacy_smys_psi_dict()
        assert smys["X65"] == 65000.0
        assert smys["X42"] == 42000.0 and smys["X80"] == 80000.0
        assert list(smys) == [
            "X42", "X46", "X52", "X56", "X60", "X65", "X70", "X80"
        ]
        # 450 MPa = 65 267 psi; the legacy value is 0.41 % lower.
        si_psi = smys_mpa("X65") * PSI_PER_MPA
        assert math.isclose(si_psi, 65267.0, rel_tol=1e-4)
        assert smys["X65"] < si_psi

    def test_smts_psi_is_psl2_mpa_rounded_to_100_psi(self):
        # X65 PSL2 SMTS 535 MPa x 145.0377 = 77 595 psi -> 77 600 psi.
        # X52 PSL2 SMTS 460 MPa x 145.0377 = 66 717 psi -> 66 700 psi.
        smts = legacy_smts_psi_dict()
        assert smts_mpa("X65") == 535.0
        assert smts["X65"] == 77600.0
        assert smts["X52"] == 66700.0


class TestLegacyDynacardJson:
    """The legacy well-management JSON format read by the dynacard loader."""

    @staticmethod
    def _legacy_card(rod, runtime):
        return {
            "CardDetails": {"Api14": "42000000000000"},
            "InputParameters": {"StrokesPerMinute": 8.5, "RunTime": runtime},
            "cardData": {"Position": [0, 50, 100, 50], "Load": [9, 12, 15, 11]},
            "equipmentData": {"Rods": [rod]},
        }

    def test_missing_rod_weight_comes_from_diameter(self):
        # 2.904 d^2 lb/ft for a 7/8 in rod: 2.904 x 0.765625 = 2.223375 lb/ft.
        ctx = parse_legacy_json(
            self._legacy_card({"Diameter": 0.875, "TotalLength": 4000.0}, None)
        )
        rod = ctx.rod_string[0]
        assert math.isclose(rod.weight_per_foot, 2.223375, rel_tol=1e-9)
        assert rod.length == 4000.0
        assert rod.modulus_of_elasticity == 30500000.0
        assert ctx.input_params.strokes_per_minute == 8.5
        assert ctx.surface_card.position == [0.0, 50.0, 100.0, 50.0]

    def test_given_rod_weight_is_kept(self):
        ctx = parse_legacy_json(
            self._legacy_card({"Diameter": 1.0, "Weight": 2.904}, 12.0)
        )
        assert ctx.rod_string[0].weight_per_foot == 2.904
        assert ctx.input_params.runtime == 12.0

    def test_runtime_none_defaults_to_24_h_but_zero_is_kept(self):
        none_ctx = parse_legacy_json(self._legacy_card({"Diameter": 0.75}, None))
        zero_ctx = parse_legacy_json(self._legacy_card({"Diameter": 0.75}, 0.0))
        assert none_ctx.input_params.runtime == 24.0
        assert zero_ctx.input_params.runtime == 0.0
