from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DOF,
    FrequencyData,
    HeadingData,
    RAOComponent,
    RAOSet,
)
from digitalmodel.marine_ops.w2w_gangway import (
    GangwayEnvelope,
    LandingPoint,
    compute_relative_rao,
)
from digitalmodel.orcaflex.weather_window import ScatterDiagram


@pytest.fixture
def make_rao():
    def build(name="synthetic", **amplitudes):
        frequencies = FrequencyData(np.array([0.001, 0.5, 1.0, 15.0]), None, 0, 0, 0)
        headings = HeadingData(np.array([0.0, 90.0]), 0, 0, 0)
        components = {}
        for dof in DOF:
            key = dof.name.lower()
            values = np.broadcast_to(amplitudes.get(key, 0.0), (4, 2)).astype(float)
            components[key] = RAOComponent(
                dof, values, np.zeros_like(values), frequencies, headings, ""
            )
        return RAOSet(name, "synthetic", 200.0, **components, created_date="")

    return build


@pytest.fixture
def sov_spar(make_rao):
    file = Path(__file__).parent / "fixtures" / "sov_spar_scenario.yml"
    data = yaml.safe_load(file.read_text())
    relative = compute_relative_rao(
        make_rao("SOV", **data["sov"]),
        make_rao("spar FOWT", **data["spar"]),
        LandingPoint(**data["landing"]),
    )
    return (
        ScatterDiagram(**data["scatter"]),
        GangwayEnvelope(**data["gangway"]),
        relative,
    )
