"""Integrity checks for the packaged reference tables, independent of the writer."""

import csv
import math
from importlib.resources import files

import pytest

DATA = files("digitalmodel").joinpath("data/marine_engineering/aqwa")


def rows(name):
    with DATA.joinpath(name + ".csv").open(encoding="ascii", newline="") as stream:
        return list(csv.DictReader(stream))


@pytest.mark.parametrize("kind,count", [("rope", 230), ("wire", 16), ("chain", 49)])
def test_line_properties(kind, count):
    records = rows(kind)
    assert (
        len({(r["series"], r["diameter_mm"]) for r in records}) == len(records) == count
    )
    for row in records:
        assert row["source"] and row["status"] in ("estimate", "review")
        assert float(row["mbl_kN"]) > 0
        area = float(row["mass_kg_km"]) / 1000 / float(row["density_kg_m3"])
        assert float(row["area_mm2"]) == pytest.approx(area * 1e6)
        assert float(row["ea_kN"]) == pytest.approx(
            area * float(row["modulus_GPa"]) * 1e6
        )


def test_anchor_holding_factors():
    anchors = rows("anchor")
    assert {row["class"] for row in anchors} == set("ABCDEFG")
    assert len({row["design"] for row in anchors}) == len(anchors) == 28
    for row in anchors:
        assert row["source"] and 0 < int(row["min_factor"]) <= int(row["max_factor"])


def test_raw_meg_curves():
    records = rows("meg_current") + rows("meg_wind")
    assert {r["figure"] for r in records} == {
        f"A{i}" for i in [*range(5, 15), 17, 18, 19]
    }
    assert len(records) == 10 * 37 + 32 * 19
    assert len({tuple(r.values())[:-1] for r in records}) == len(records)
    assert all(math.isfinite(float(r["coefficient"])) for r in records)


def test_raw_tanker_wind():
    samples = rows("tanker_wind")
    assert len(samples) == 144
    assert {r["component"] for r in samples} == {"Cxw", "Cyw", "Cxyw"}
    assert all(math.isfinite(float(r["coefficient"])) for r in samples)


def test_sources_and_flagged_outliers():
    sources = {r["source"] for r in rows("sources")}
    assert {"meg_current", "meg_wind", "ocimf_aqwa", "tanker_wind"} <= sources
    for kind in ("rope", "wire", "chain", "anchor"):
        assert {r["source"] for r in rows(kind)} <= sources
    for kind in ("rope", "wire", "chain"):
        previous = {}
        for row in rows(kind):
            if row["status"] == "review":
                continue
            prior = previous.get(row["series"])
            if prior:
                for key in ("diameter_mm", "mass_kg_km", "mbl_kN"):
                    assert float(row[key]) > float(prior[key])
            previous[row["series"]] = row


def test_generator_curves():
    curves = rows("ocimf_aqwa")
    assert len(curves) == 100
    for loading in ("full", "ballast"):
        for bow in ("conventional", "cylindrical"):
            points = [r for r in curves if r["loading"] == loading and r["bow"] == bow]
            assert [int(r["heading_deg"]) for r in points] == list(range(-180, 181, 15))
            for row in points:
                values = list(row.values())[3:]
                assert len(values) == 20 and all(
                    math.isfinite(float(v)) for v in values
                )
