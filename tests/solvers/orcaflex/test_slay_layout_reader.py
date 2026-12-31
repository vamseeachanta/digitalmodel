"""Declared S-lay layout reader: transform, End B datum, refusals and campaign readback (#2431)."""

import copy
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.slay_layout_reader import layout_from_model, read_layout

ROOT = Path(__file__).resolve().parents[3]
MODELS = ROOT / "docs/domains/pipeline-installation/slay-campaign/models"
END_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)


def model():
    return {
        "Environment": {"WaterSurfaceZ": 0, "SeabedOriginDepth": 50.0,
                        "SeabedType": "Flat", "SeabedSlope": 0.0},
        "Vessels": [{
            "Name": "hull", "Length": 100.0, "Connection": "Free", "InitialPosition": [10, 5, 0],
            "InitialHeading": 90, "SupportGeometrySpecification": "Explicit",
            "SupportCoordinateSystems": [{
                "SupportCoordinateSystemName": "S",
                "SupportCoordinateSystemPos": [0, 0, 0],
                "SupportCoordinateSystemOrientation": [0, 0, 0]}],
            "Supports": [{"SupportPosition": [-2, 0, -1], "SupportCoordinateSystem": "S"}],
        }],
        "Lines": [{END_KEY: [["Free", -3.0, 0.0, 0.0, 180, 90, 0, None],
                             ["Anchored", -500.0, 0.0, 0.5, 180, 90, 0, None]]}],
    }


def test_support_is_rotated_by_vessel_heading():
    # (10 + (-2 cos 90 - 0 sin 90), 5 + (-2 sin 90 + 0 cos 90), 0 - 1) = (10, 3, -1)
    assert layout_from_model(model()).supports[0] == pytest.approx((10.0, 3.0, -1.0), abs=1e-9)


def test_end_b_z_is_relative_to_local_seabed():
    layout = layout_from_model(model())
    assert layout.seabed_z == pytest.approx(-50.0, abs=1e-9)  # 0 - 50
    assert layout.end_b == pytest.approx((-500.0, 0.0, -49.5), abs=1e-9)  # -50 + 0.5
    assert layout.end_a == pytest.approx((-3.0, 0.0, 0.0), abs=1e-9)


def test_numpy_integer_inputs_are_accepted():
    data = model()
    data["Vessels"][0]["InitialPosition"] = [np.int32(10), np.int32(5), np.int32(0)]
    data["Environment"]["SeabedOriginDepth"] = np.int32(50)
    layout = layout_from_model(data)
    assert layout.supports[0] == pytest.approx((10.0, 3.0, -1.0), abs=1e-9)
    assert layout.seabed_z == -50.0


@pytest.mark.parametrize("connection", ["Free", "Fixed"])
def test_free_and_fixed_vessels_give_the_same_global_supports(connection):
    data = model()
    data["Vessels"][0]["Connection"] = connection
    # (10 + (-2 cos 90 - 0 sin 90), 5 + (-2 sin 90 + 0 cos 90), 0 - 1) = (10, 3, -1)
    assert layout_from_model(data).supports[0] == pytest.approx((10.0, 3.0, -1.0), abs=1e-9)


def _set(path, value):
    def edit(data):
        target = data
        for key in path[:-1]:
            target = target[key]
        target[path[-1]] = value
    return edit


V, CS, END = ("Vessels", 0), ("Vessels", 0, "SupportCoordinateSystems", 0), ("Lines", 0, END_KEY)
REFUSALS = {
    "cs orientation": (_set(CS + ("SupportCoordinateSystemOrientation",), [0, 5, 0]), "Orientation"),
    "z relative": (lambda d: d["Lines"][0][END_KEY][1].append("Sea surface"),
                   "ConnectionzRelativeTo"),
    "two lines": (lambda d: d["Lines"].append(copy.deepcopy(d["Lines"][0])), "one item in Lines"),
    "no line": (_set(("Lines",), []), "no Lines"),
    "no vessel": (_set(("Vessels",), []), "no Vessels"),
    "end a fixed": (_set(END + (0, 0), "Fixed"), "End A Connection"),
    "end b free": (_set(END + (1, 0), "Free"), "End B Connection"),
    "heel": (_set(V + ("InitialHeel",), 2.0), "InitialHeel"),
    "trim": (_set(V + ("InitialTrim",), -1.0), "InitialTrim"),
    "slope": (_set(("Environment", "SeabedSlope"), 1.0), "SeabedSlope"),
    "profile seabed": (_set(("Environment", "SeabedType"), "Profile"), "SeabedType"),
    "unknown cs": (_set(V + ("Supports", 0, "SupportCoordinateSystem"), "X"), "unknown"),
    "relative geometry": (_set(V + ("SupportGeometrySpecification",), "Relative"), "Explicit"),
    "nan depth": (_set(("Environment", "SeabedOriginDepth"), math.nan), "SeabedOriginDepth"),
    "zero depth": (_set(("Environment", "SeabedOriginDepth"), 0.0), "SeabedOriginDepth"),
    "short position": (_set(V + ("InitialPosition",), [1, 2]), "InitialPosition"),
    "short end row": (_set(END + (1,), ["Anchored", 1.0]), "End B"),
    # #6709 after-merge read: only Free and Fixed vessels have a global InitialPosition.
    "anchored vessel": (_set(V + ("Connection",), "Anchored"), "Connection"),
    "vessel on parent": (_set(V + ("Connection",), "SomeBuoy"), "Connection"),
    "vessel connection missing": (lambda d: d["Vessels"][0].pop("Connection"), "Connection"),
    "vessel connection none": (_set(V + ("Connection",), None), "Connection"),
    "vessel connection nan": (_set(V + ("Connection",), math.nan), "Connection"),
    "vessel connection numpy int": (_set(V + ("Connection",), np.int64(0)), "Connection"),
    "duplicate cs name": (lambda d: d["Vessels"][0]["SupportCoordinateSystems"].append(
        {"SupportCoordinateSystemName": "S", "SupportCoordinateSystemPos": [100, 0, 0],
         "SupportCoordinateSystemOrientation": [0, 0, 0]}), "duplicate"),
    "unnamed cs": (lambda d: (d["Vessels"][0]["SupportCoordinateSystems"][0].pop(
        "SupportCoordinateSystemName"), d["Vessels"][0]["Supports"][0].pop(
        "SupportCoordinateSystem")), "SupportCoordinateSystemName"),
    "none cs entry": (_set(V + ("SupportCoordinateSystems",), [None]), "mapping"),
    "none support entry": (_set(V + ("Supports",), [None]), "mapping"),
}
TYPE_REFUSALS = {
    "missing depth": (lambda d: d["Environment"].pop("SeabedOriginDepth"), "SeabedOriginDepth"),
    "bool heading": (_set(V + ("InitialHeading",), True), "InitialHeading"),
    "numpy bool length": (_set(V + ("Length",), np.bool_(True)), "Length"),
    "none surface": (_set(("Environment", "WaterSurfaceZ"), None), "WaterSurfaceZ"),
    "complex x": (_set(END + (1, 1), 1 + 2j), "End B"),
    "text x": (_set(END + (0, 1), "abc"), "End A"),
    "masked support": (_set(V + ("Supports", 0, "SupportPosition"),
                            [np.ma.masked, 0, 0]), "SupportPosition"),
}


@pytest.mark.parametrize("edit, match", REFUSALS.values(), ids=REFUSALS.keys())
def test_out_of_convention_model_is_refused(edit, match):
    data = model()
    edit(data)
    with pytest.raises(ValueError, match=match):
        layout_from_model(data)


@pytest.mark.parametrize("edit, match", TYPE_REFUSALS.values(), ids=TYPE_REFUSALS.keys())
def test_non_real_values_are_refused(edit, match):
    data = model()
    edit(data)
    with pytest.raises(TypeError, match=match):
        layout_from_model(data)


@pytest.mark.parametrize("case, seabed, end_b_x, supports", [
    ("d0-t0", -40.0, -2024.8, 25),  # 12 firing line + 13 stinger
    ("d1-t2", -80.0, -2015.3, 31),  # 12 firing line + 19 stinger
])
def test_campaign_model_readback(case, seabed, end_b_x, supports):
    layout = read_layout(MODELS / case / "master.yml")
    assert layout.seabed_z == pytest.approx(seabed, abs=1e-9)
    assert layout.end_a == pytest.approx((-31.1, 0.0, 0.0), abs=1e-9)
    # coated radius 0.762/2 + 0.004 + 0.100 = 0.485 m above the seabed
    assert layout.end_b == pytest.approx((end_b_x, 0.0, seabed + 0.485), abs=1e-9)
    assert len(layout.supports) == supports
    assert layout.vessel_length / 2 == pytest.approx(91.1, abs=1e-9)  # 182.2 / 2
    # roller centre 0.485 + 2.0 / 2 = 1.485 m below the pipe axis on the firing line
    assert layout.supports[0] == pytest.approx((-31.1, 0.0, -1.485), abs=1e-9)


def test_us_layout_cannot_be_labelled_metres():
    with pytest.raises(ValueError, match="UnitsSystem"):
        layout_from_model({**model(), "General": {"UnitsSystem": "US"}})
