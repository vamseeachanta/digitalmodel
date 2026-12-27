"""Minimum-curvature survey input limits."""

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
