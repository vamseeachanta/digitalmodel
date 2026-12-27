"""Synthetic ratings, dimensions and response phases."""
import pytest

from digitalmodel.marine_ops.vessel_db import audit, loader, promote
from digitalmodel.marine_ops.vessel_db.confidence import ConfidenceTier, capability_score
from digitalmodel.marine_ops.vessel_db.hulls_adapter import parse_heading_block_rao
from digitalmodel.marine_ops.vessel_db.mass_properties import from_record


def record(**fields):
    return loader.Record("A", "install", "crane_deck", vessel_type="fpso", raw_fields=fields)


def test_tandem(monkeypatch):
    rec = record(main_crane_swl_t=5000, tandem_swl_t=10000)
    for module in (loader, promote):
        monkeypatch.setattr(module, "iter_records", lambda *args: [rec])
    assert loader.load_crane_curves()["A"].max_hook_load_te == 5000
    row, = promote.build_crane_summary(None)
    assert row["max_single_crane_swl_te"] == 5000 and row["tandem_swl_te"] == 10000


@pytest.mark.parametrize("key,swl", [("main_crane_swl_at_radius", 12.50), ("main_crane_swl", 500)])
def test_radius_pair(monkeypatch, key, swl):
    rec = record(main_crane_swl_t=1000, **{key: f"{swl:.2f} t at 40 m"})
    monkeypatch.setattr(loader, "iter_records", lambda *args: [rec])
    assert loader.load_crane_curves()["A"].capacity_at_radius(40) == swl


def test_swl_conflict(monkeypatch):
    monkeypatch.setattr(audit, "_curated_install_index", lambda base: {"a": record(main_crane_swl_t=500)})
    monkeypatch.setattr(audit, "_wed_index", lambda: {"a": record(main_crane_capacity_t=1000)})
    conflict, = audit.audit_cross_source_conflicts()
    assert (conflict.curated_value, conflict.wed_value) == (500, 1000)


def test_si_conversion():
    mp = from_record(record(displacement="5000000 kg", beam="2000 cm", loa=110))
    assert mp.mass_te == 5000
    assert mp.inertia_te_m2["Ixx"] == 5000 * (.35 * 20)**2


def test_signed_coordinates():
    mp = from_record(record(displacement=5000, LCG_M="-5.0", TCG_M="-1.25", VCG_M="6"))
    assert mp.cog_m == (-5, -1.25, 6)
    with pytest.raises(ValueError, match="lcg"):
        from_record(record(displacement=5000, LCG_M="bad"))


def test_wrap():
    rows = []
    for heading, periods in [(0, [8, 10, 12]), (90, [8, 12])]:
        rows.append([heading] + list(range(1, 7)) * 2)
        for period in periods:
            rows.append([period] + [1] * 6 + [179 if period == 8 else -179] * 6)
    rao = parse_heading_block_rao(rows, "synthetic")
    assert abs(rao.phases[1, 1, 2]) == pytest.approx(180)


@pytest.mark.parametrize("margin,weight", [(True, 1), (float("inf"), 1), (1, 0), (1, -1), (1, float("nan"))])
def test_invalid_score(margin, weight):
    with pytest.raises((TypeError, ValueError)):
        capability_score("lift", {"swl": margin}, {"swl": ConfidenceTier.MEASURED}, {"swl": weight})
