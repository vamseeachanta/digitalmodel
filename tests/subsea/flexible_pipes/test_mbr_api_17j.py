"""API Spec 17J storage and operating MBR on the flexible-pipe-MBR reference case.

Reference case of row 13 of code variation report CV-2026-001 r2: dynamic riser, PVDF
pressure sheath of outer radius 0.090 m, locking radius 1.6 m.

Hand calculation (strain = r / R):
    1996: storage = max(1.1 x 1.6, 0.090 / 0.035) = max(1.76, 2.571) = 2.571 m
          operating = 1.5 x 2.571                                  = 3.857 m
    2008: storage = max(1.76, 0.090 / 0.070) = max(1.76, 1.286)    = 1.760 m
          operating = max(1.5 x 1.76, 0.090 / 0.035) = max(2.64, 2.571) = 2.640 m
    ratio 3.857 / 2.640 = 1.46
The report row gives 2.57 / 3.86 m (1996), 1.76 / 2.64 m (2008) and 1.46.
"""

import math

import pytest

from digitalmodel.subsea.flexible_pipes.design_checks_17J import flexible_pipe_mbr_m

CASE = {"locking_radius_m": 1.6, "sheath_strain_lever_m": 0.090}


def _mbr(edition, application="dynamic", material="PVDF", **case):
    return flexible_pipe_mbr_m(edition=edition, application=application,
                               sheath_material=material, **{**CASE, **case})


def test_reference_case_pvdf_dynamic():
    old, new = _mbr("1996"), _mbr("2008")
    assert old["storage_mbr_m"] == pytest.approx(0.090 / 0.035)
    assert old["operating_mbr_m"] == pytest.approx(1.5 * 0.090 / 0.035)
    assert new["storage_mbr_m"] == pytest.approx(1.1 * 1.6)
    assert new["operating_mbr_m"] == pytest.approx(max(1.5 * 1.76, 0.090 / 0.035))
    assert (round(old["storage_mbr_m"], 2), round(old["operating_mbr_m"], 2)) == (2.57, 3.86)
    assert (round(new["storage_mbr_m"], 2), round(new["operating_mbr_m"], 2)) == (1.76, 2.64)
    assert old["operating_mbr_m"] / new["operating_mbr_m"] == pytest.approx(1.46, abs=0.005)
    assert (old["storage_governed_by"], new["storage_governed_by"]) == ("sheath strain", "locking")
    assert "5.2.2.7" in old["basis"] and "read as a limit at storage MBR" in old["basis"]
    assert "6.3.1.7" in new["basis"] and "operation sheath strain 3.5%" in new["basis"]


@pytest.mark.parametrize("edition", ["1996", "2008"])
@pytest.mark.parametrize("material", ["PE", "PA"])
@pytest.mark.parametrize("application, storage, operating", [
    ("dynamic", 1.76, 2.64), ("dynamic_abnormal_or_accidental", 1.76, 2.20),
    ("static", 1.76, 1.76),
])
def test_page_table_2_pe_pa(edition, material, application, storage, operating):
    result = _mbr(edition, application, material)
    assert round(result["storage_mbr_m"], 2) == storage
    assert round(result["operating_mbr_m"], 2) == operating


@pytest.mark.parametrize("locking, pe_op, pvdf96_op, pvdf08_op", [
    (1.0, 1.75, 3.86, 2.57), (1.4, 2.31, 3.86, 2.57), (1.6, 2.64, 3.86, 2.64),
    (2.0, 3.30, 3.86, 3.30), (2.4, 3.96, 3.96, 3.96), (2.8, 4.62, 4.62, 4.62),
])
def test_page_table_3_lookup(locking, pe_op, pvdf96_op, pvdf08_op):
    # PE storage at 1.0 m locking is the strain radius 0.090 / 0.077 = 1.169 m.
    assert round(_mbr("2008", material="PE", locking_radius_m=locking)["operating_mbr_m"], 2) == pe_op
    assert round(_mbr("1996", locking_radius_m=locking)["operating_mbr_m"], 2) == pvdf96_op
    assert round(_mbr("2008", locking_radius_m=locking)["operating_mbr_m"], 2) == pvdf08_op


@pytest.mark.parametrize("change, message", [
    ({"edition": "2014"}, "no edition is assumed"),
    ({"edition": None}, "no edition is assumed"),
    ({"application": "riser"}, "application"),
    ({"material": "PEX"}, "manufacturer"),
    ({"locking_radius_m": 0.0}, "locking_radius_m"),
    ({"sheath_strain_lever_m": math.nan}, "sheath_strain_lever_m"),
])
def test_inputs_are_explicit(change, message):
    args = {"edition": "2008", "application": "dynamic", "material": "PVDF", **change}
    with pytest.raises(ValueError, match=message):
        _mbr(**args)
