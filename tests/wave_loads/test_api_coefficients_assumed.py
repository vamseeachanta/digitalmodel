"""API RP 2A-WSD storm coefficients stay marked 'assumed' until the publisher copy is read.

The API RP 2A-WSD text (clause 2.3.1b(7)) is sold by the publisher and was not
opened in any review round, so the held values Cd 0.65 / 1.05 and Cm 1.6 / 1.2
(smooth / rough) are assumed. This test pins the values, the 'to verify'
status and the 'assumed' note in the register, and the 'to verify' status that
every API reference-spread row reports, so the values cannot be shown as
confirmed without the register entry being changed on evidence.
"""
from pathlib import Path

import pytest
import yaml

from digitalmodel.wave_loads.codes import API, reference_bases
from digitalmodel.wave_loads.coefficients import api_coefficients

REGISTER = Path(__file__).resolve().parents[2] / "src/digitalmodel/wave_loads/data/wave_basis_register.yml"
HELD = {"api2a.cd.smooth": 0.65, "api2a.cd.rough": 1.05, "api2a.cm.smooth": 1.6, "api2a.cm.rough": 1.2}


def entries():
    raw = yaml.safe_load(REGISTER.read_text(encoding="utf-8"))
    return raw.get("values", raw)


@pytest.mark.parametrize("key", [*HELD, "api2a.coeff.kc_adjustment"])
def test_api_coefficient_entries_are_assumed(key):
    entry = entries()[key]
    assert entry["document"] == "api-rp-2a-wsd"
    assert entry["clause_status"] == "to verify"
    assert entry["assumed"].startswith("not confirmed")
    assert entry["value"] == HELD.get(key)


@pytest.mark.parametrize("surface", ["smooth", "rough"])
def test_api_coefficients_return_the_assumed_values(surface):
    coeff = api_coefficients(surface)
    assert (coeff.cd, coeff.cm) == (HELD[f"api2a.cd.{surface}"], HELD[f"api2a.cm.{surface}"])


def test_api_rows_report_to_verify():
    rows = [b for b in reference_bases() if b.code == API]
    assert rows
    for basis in rows:
        assert "to verify" in basis.statuses(basis.coefficients(57.1))
