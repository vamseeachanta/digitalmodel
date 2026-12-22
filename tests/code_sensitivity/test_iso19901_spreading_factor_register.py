"""ISO 19901-1 directional spreading factor is a caller input.

ISO 19901-1 (2005) Annex A, A.8.7.2, Table A.2 (p. 56, checked on the page
image) gives the factor by storm type and latitude. Those values are licensed
text and are not held. The tropical 0.85-0.95 and extratropical 0.95-1.0
ranges are API RP 2A-WSD (21st ed.) 2.3.1b(3) values.
"""

import pytest

from digitalmodel.wave_loads.sources import MissingCodeValue, load_register


def test_iso_entry_holds_clause_not_values():
    entry = load_register()["iso19901.kinematics_factor"]
    assert "Table A.2" in entry.clause and "A.8.7.2" in entry.clause
    with pytest.raises(MissingCodeValue):
        entry.require()


def test_api_ranges_unchanged():
    entry = load_register()["api2a.kinematics_factor"]
    assert entry.require() == {"tropical": [0.85, 0.95], "extratropical": [0.95, 1.0]}
