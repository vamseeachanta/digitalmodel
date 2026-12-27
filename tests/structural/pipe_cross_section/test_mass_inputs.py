"""Synthetic pipe mass balances using annulus areas in square metres."""

import math

import pytest

from digitalmodel.structural.pipe_cross_section.calculator import PipeCrossSection
from digitalmodel.structural.pipe_cross_section.cli import main
from digitalmodel.structural.pipe_cross_section.models import PipeLayer


def test_flooded_mass():
    pipe = PipeCrossSection(500, 10, internal_contents="seawater", internal_fluid_density=1025)
    assert pipe.submerged_weight_kg_m == pytest.approx((7850 - 1025) * math.pi * (.25**2 - .24**2))
    assert not pipe.is_buoyant


def test_metric_steel_inch_concrete(tmp_path):
    pipe = main(["--steel-od", "500", "--steel-wt", "10", "--concrete-inch", "2",
                 "--output-dir", str(tmp_path), "--no-html", "--no-png", "--no-csv", "--quiet"])
    assert pipe.outer_diameter_mm == pytest.approx(601.6)
    assert pipe.submerged_weight_kg_m == pytest.approx(93.193, abs=.001)


@pytest.mark.parametrize("args", [(510, 500, 7850), (0, 500, 0), (0, math.nan, 1)])
def test_layer_domain(args):
    with pytest.raises(ValueError):
        PipeLayer("steel", *args)
