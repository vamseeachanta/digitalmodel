"""Minimum-curvature survey input limits."""

import numpy as np
import pytest

from digitalmodel.well.wellpath.workflow import router


@pytest.mark.parametrize("inc,azi,scale", [(90, 180, 30), (True, 0, 30), (30, 0, True)])
def test_invalid_survey(tmp_path, inc, azi, scale):
    settings = {
        "output_dir": tmp_path, "dls_normalization": scale,
        "stations": [
            dict(measured_depth_m=0, inclination_deg=90, azimuth_deg=0),
            dict(measured_depth_m=30, inclination_deg=inc, azimuth_deg=azi),
        ],
    }
    with pytest.raises(ValueError):
        router({"wellpath": settings})


def test_survey_requires_numeric_columns_and_scale(tmp_path):
    stations = [
        dict(measured_depth_m=np.int32(0), inclination_deg=0, azimuth_deg=0),
        dict(measured_depth_m=np.int32(30), inclination_deg=30, azimuth_deg=0),
    ]
    settings = dict(output_dir=tmp_path, stations=stations)
    assert router({"wellpath": settings})["wellpath"]["total_depth"] == 30
    missing = [{k: v for k, v in row.items() if k != "azimuth_deg"} for row in stations]
    with pytest.raises(ValueError, match="azimuth_deg"):
        router({"wellpath": dict(settings, stations=missing)})
    for bad in (np.bool_(True), np.ma.masked, np.nan, np.timedelta64(1, "D"),
                np.datetime64("2026-01-01"), None, 1j, "bad"):
        invalid = [stations[0], dict(stations[1], inclination_deg=bad)]
        with pytest.raises((TypeError, ValueError), match="inclination_deg"):
            router({"wellpath": dict(settings, stations=invalid)})
        with pytest.raises((TypeError, ValueError), match="dls_normalization"):
            router({"wellpath": dict(settings, dls_normalization=bad)})
