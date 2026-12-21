"""Worked examples of docs/domains/diffraction/polars-export-testing.md, run on the current code (#5416)."""

# Doc: docs/domains/diffraction/polars-export-testing.md (Table 1 row counts)
# Polars is not installed in the locked environment, so the exporter's DataFrame
# path is not exercised; the counts are computed from the fixture objects that
# the shared conftest builds (frequency, heading and DOF dimensions).
import importlib.util
from digitalmodel.hydrodynamics.diffraction.output_schemas import DOF

DOCUMENT = "docs/domains/diffraction/polars-export-testing.md"


def _conftest():
    spec = importlib.util.spec_from_file_location(
        "diffraction_conftest", "tests/hydrodynamics/diffraction/conftest.py"
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _fixture(fn):
    return getattr(fn, "__wrapped__", None) or fn.__pytest_wrapped__.obj


def cases():
    c = _conftest()
    nd = len(DOF)
    out = []
    for ln, name, nf, nh, rao, mat in [
        (26, "mock_diffraction_results", 40, 5, 1200, 1440),
        (27, "dense_diffraction_results", 24, 13, 1872, 864),
    ]:
        r = _fixture(getattr(c, name))()
        f = r.raos.surge.frequencies.count
        h = r.raos.surge.headings.count
        out += [
            dict(label=f"L{ln} {name} frequencies", stated=nf, computed=f, tolerance=0),
            dict(label=f"L{ln} {name} headings", stated=nh, computed=h, tolerance=0),
            dict(label=f"L{ln} DOFs", stated=6, computed=nd, tolerance=0),
            dict(
                label=f"L{ln} {name} RAO rows",
                stated=rao,
                computed=f * h * nd,
                tolerance=0,
            ),
            dict(
                label=f"L{ln} {name} added-mass rows",
                stated=mat,
                computed=r.added_mass.frequencies.count * nd * nd,
                tolerance=0,
            ),
            dict(
                label=f"L{ln} {name} damping rows",
                stated=mat,
                computed=r.damping.frequencies.count * nd * nd,
                tolerance=0,
            ),
        ]
    return out
