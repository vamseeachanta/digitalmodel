"""Synthetic lowering and installation boundaries."""
import math
from types import SimpleNamespace

import pytest

from digitalmodel.installation.installation_pamphlet import calculations as calc
from digitalmodel.marine_ops.installation import vessel_suitability as vs


def box(weight):
    return dict(hydrodynamic_coefficients=dict(slamming_coefficient_Cs=5, drag_coefficient_Cd=2,
                                              added_mass_coefficient_Ca=1),
                projected_areas=dict(bottom_m2=100),
                mass_properties=dict(displaced_volume_m3=10, submerged_weight_kn=weight))


def test_supply_run():
    runs = [dict(input="hlv-a.yml", run_id="A"),
            dict(input="fpso.yml", run_id="B", rao_artifact="other.json")]
    assert calc.resolve_rao_artifact("vessel", runs) is None
    runs.append(dict(input="hlv-a.yml", run_id="C", rao_artifact="correct.json"))
    assert calc.resolve_rao_artifact("vessel", runs) == "correct.json"
    assert calc.build_provenance(runs, "vessel", rao_from_artifact=True)["basis_run_id"] == "C"


@pytest.mark.parametrize("mass,radius", [(True, 40), (10, True)])
def test_boolean_lift(monkeypatch, mass, radius):
    monkeypatch.setattr(vs, "assess_named", lambda *args: SimpleNamespace(swl_at_radius_te=100))
    with pytest.raises((TypeError, ValueError), match="mass_air_te|radius_m"):
        calc.assess_lifts({"name": "synthetic"}, [dict(item="box", kind="box", mass_air_te=mass)], radius, 1.3)


def test_snap_margin():
    with pytest.raises(ValueError, match="snap_daf"):
        calc.compute_splashzone_envelope(box(500), [8], snap_daf=.8)


def combined(weight, hs):
    row, = calc.compute_splashzone_set([dict(catalog_record=box(weight))], [8], {"hs_by_tp": hs})
    return row["combined_hs_by_tp"]["8.0"]


def test_missing_limit():
    with pytest.raises(ValueError):
        combined(500, {"8.0": math.nan})
    assert combined(500, {}) is None


def test_no_feasible_height():
    # Still-water force 358.75 * .5² = 89.6875 kN exceeds 80 kN.
    with pytest.raises(ValueError, match="still water"):
        combined(80, {"8.0": 2})


def test_governing_centimetre():
    hs = combined(148, {"8.0": 2})

    def force(h):
        return 358.75 * (math.pi * h / 8 + .5)**2 + 20.5 * math.pi**2 * h / 32

    assert force(hs) <= 148 / 1.3 < force(hs + .01)
    assert combined(500, {"8.0": .159}) == .15


def test_distinct_period_keys():
    with pytest.raises(ValueError, match="tp_grid_s"):
        calc.compute_envelopes("drillship", ["heavy_lift"], [6.04, 6.0])


def test_scatter_source():
    manifest = calc.build_provenance([], "barge")
    task = next(t for t in manifest["tasks"] if t["id"] == "T6")
    assert "hs_scatter_limits" in task["basis"]
    assert task["status"] != manifest["rao_provenance"]
