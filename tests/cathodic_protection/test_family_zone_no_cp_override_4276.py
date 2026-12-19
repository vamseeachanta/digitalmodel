"""#4396 Codex P1/P2: no-CP zones reject positive density overrides; boolean loads rejected.

B401 assigns zero CP demand to splash and atmospheric zones. A supplied
effective density of 0.020 A/m2 on 10 m2 there returned 0.2 A and PASS on
both routes while the result said the zone draws no CP current.
"""

import pytest

from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from tests.cathodic_protection.test_family_zone_demand_audit_4276 import _audit_case

ROUTES = {"single": (), "family": ("steel",)}


def _case(route, base_zone, density):
    cfg = _audit_case(*ROUTES[route])
    structure = cfg["inputs"]["structure"]
    structure["connected_current_allowances"] = []
    zone = structure["zones"][0]
    zone["zone"] = "steel"
    zone["base_zone"] = base_zone
    zone["effective_current_density_A_m2"] = dict.fromkeys(("initial", "mean", "final"), density)
    return cfg


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("base_zone", ["splash", "atmospheric"])
def test_positive_override_on_no_cp_zone_rejected(route, base_zone):
    with pytest.raises(ValueError, match="draws no CP current"):
        run_cathodic_protection(_case(route, base_zone, 0.020))


@pytest.mark.parametrize("route", ROUTES)
def test_explicit_zero_override_on_no_cp_zone_still_runs(route):
    cfg = _case(route, "splash", 0.0)
    structure = cfg["inputs"]["structure"]
    # A structure needs some demand; the anode serves the 18 A connected load.
    structure["connected_current_allowances"] = _audit_case()["inputs"]["structure"][
        "connected_current_allowances"
    ]
    if route == "family":
        # A zero-demand zone cannot name a family.
        structure["zones"][0].pop("anode_family")
    results = run_cathodic_protection(cfg)["results"]
    assert results["current_demand_A"]["steel"]["I_mean_A"] == 0.0


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("bad", [True, False])
def test_boolean_connected_current_rejected(route, bad):
    cfg = _audit_case(*ROUTES[route])
    cfg["inputs"]["structure"]["connected_current_allowances"][0]["current_A_each"] = bad
    # "not a boolean": False also failed the positive check before the fix.
    with pytest.raises(ValueError, match="not a boolean"):
        run_cathodic_protection(cfg)


@pytest.mark.parametrize("route", ROUTES)
def test_uncited_submerged_densities_still_allow_positive_overrides(route, monkeypatch):
    from digitalmodel.cathodic_protection import engine_adapter

    original = engine_adapter._b401_densities

    def uncited_densities(*args):
        densities, _ = original(*args)
        return densities, []

    monkeypatch.setattr(engine_adapter, "_b401_densities", uncited_densities)
    results = run_cathodic_protection(_case(route, "submerged", 0.020))["results"]
    assert results["current_demand_A"]["steel"]["I_mean_A"] == pytest.approx(0.2)
