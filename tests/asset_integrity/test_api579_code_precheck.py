"""API579 GML and LML refuse an unrouted design code before any output is written."""

import os
import re

import pytest

from digitalmodel.asset_integrity.common.API579_components import API579_components
from digitalmodel.asset_integrity.common.data import AttributeDict


UNROUTED_MESSAGE = (
    "Unrouted temperature de-rating code 'DNV-OS-F101-2013'. Routed families: "
    "ASME, API STD 2RD-2013, API RP 1111-2009, API RP 16Q, API TR 5C3, 30 CFR Part 250"
)
OTHER_MESSAGE = "temperature de-rating for Code 'Other' is not implemented"


def _cfg(tmp_path, code):
    result_folder = tmp_path / "results"
    # The LML contour path appends "\Plot\"; provide it so the write is reachable.
    (result_folder / "Plot").mkdir(parents=True)
    contour = {"xlim": None, "ylim": None, "zlim": None}
    plot_text = {"PltSupTitle": "", "PltTitle": "", "PltXLabel": "", "PltYLabel": ""}
    return AttributeDict({
        "default": {
            "config": {"generate_plots": True},
            "custom_folder": str(tmp_path / "custom"),
            "Analysis": {
                "GML": {
                    "data_source": "simulated",
                    "Circumference": True,
                    "FCARate": "Historical",
                    "FCA": [0.0],
                },
            },
            "settings": {"AssessmentLengthCeilingFactor_Circumference": None},
        },
        "Analysis": {"result_folder": str(result_folder) + os.sep, "file_name": "case"},
        "PlotSettings": {"Data": plot_text, "LML": plot_text},
        "Outer_Pipe": {"Geometry": {"Nominal_OD": 4.0, "Design_WT": 0.5, "tmin": 0.3}},
        "Inner_Pipe": None,
        "Geometry": {"NominalID": 3.0},
        "API579Parameters": {"RSFa": 0.9, "Age": 10, "FCARateFloor": 0.001},
        "Design": [{
            "InternalPressure": {"Outer_Pipe": 100},
            "Code": [{"Outer_Pipe": code}],
        }],
        "gml_simulated_grid": [{
            "Label": "sim",
            "Contour": contour,
            "grid_length": 4,
            "circumferencial_length": 2,
            "axial_length": 2,
            "wt_to_nominal_outside_loss_area": 1.0,
            "wt_to_nominal_loss_area": 1.0,
        }],
        "LML": {"LTA": [{
            "io": None, "sheet_name": None, "skiprows": 0, "skipfooter": 0,
            "index_col": 0, "DataCorrectionFactor": 1, "Label": "lta",
            "Contour": contour, "sIndex": [0, 3], "cIndex": [0, 2],
            "FCA": [0.0], "FCANonFlawRatio": 0, "Lmsd": 100,
            "grid": {"values": [[0.4, 0.4, 0.5]] * 4, "index": [0, 1, 2, 3]},
        }]},
    })


@pytest.mark.parametrize("entrypoint", ["gml", "lml"])
@pytest.mark.parametrize(("code", "error", "message"), [
    ("DNV-OS-F101-2013", ValueError, "^" + re.escape(UNROUTED_MESSAGE) + "$"),
    ("Other", NotImplementedError, "^" + re.escape(OTHER_MESSAGE)),
], ids=["unrouted", "other"])
def test_refused_code_writes_no_png_or_custom_folder(tmp_path, entrypoint, code, error, message):
    component = API579_components(_cfg(tmp_path, code))

    with pytest.raises(Exception) as excinfo:
        getattr(component, entrypoint)()

    # Output checks first so a late refusal reports the files it left behind.
    assert sorted(p.name for p in tmp_path.rglob("*.png")) == []
    assert not (tmp_path / "custom").exists()
    assert excinfo.type is error
    assert re.search(message, str(excinfo.value))


@pytest.mark.parametrize("entrypoint", ["gml", "lml"])
def test_routed_code_passes_precheck(tmp_path, monkeypatch, entrypoint):
    cfg = _cfg(tmp_path, "ASME B31.8-2016 Chapter VIII Pipeline")
    cfg.default["config"]["generate_plots"] = False
    del cfg.default["custom_folder"]
    del cfg["Inner_Pipe"]
    component = API579_components(cfg)
    # Pipe capacity is isolated; the check under test precedes it.
    monkeypatch.setattr(component, "getMAWP", lambda *args: 1)
    monkeypatch.setattr(
        component, "LMLMAWPrEvaluation",
        lambda data, cfg, Level: {"MAWPr": 1, "Mt": 1, "MAWPrEvaluation": False, "RSF": 1},
    )

    result = getattr(component, entrypoint)()["Result"]
    assert result["GML_MAWP" if entrypoint == "gml" else "LML"]
