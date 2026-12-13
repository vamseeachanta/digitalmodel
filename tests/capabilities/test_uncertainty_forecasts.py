# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Synthetic forecasts: independent arithmetic and saved-output contracts."""

import hashlib
import json
from pathlib import Path
import re

import numpy as np
import pytest

from scripts.capabilities import build_uncertainty_forecasts as builder

ROOT = Path(__file__).resolve().parents[2]


def test_line_fit_hand_calculation():
    """NIST e-Handbook §4.4.3.1 LS formula; independent five-point example.

    x=[0,1,2,3,4], y=[10,9,9,7,5]; xbar=2, ybar=8.
    Sxx=4+1+0+1+4=10; Sxy=-4-1+0-1-6=-12.
    Slope=-12/10=-1.2, intercept=8-(-1.2)*2=10.4.
    Numerical tolerance 1e-6 checks six decimal places, not engineering skill.
    """
    x, y = np.arange(5.0), np.array([10.0, 9.0, 9.0, 7.0, 5.0])
    intercept, slope = builder.line_fit(x, y)
    assert intercept == pytest.approx(10.4, rel=0, abs=1e-6)
    assert slope == pytest.approx(-1.2, rel=0, abs=1e-6)
    assert [slope, intercept] == pytest.approx(np.polyfit(x, y, 1), rel=0, abs=1e-6)


def test_gp_interpolates_and_reverts():
    """GPML (2006), ch.2 Alg.2.1: zero-noise K K^-1 y=y.

    For a one-point training set at x=0, k(0,0)=1, k(100,0)
    tends to zero at length=1. With prior=3 and observed=7, means
    approach 7 at x=0 and 3 at x=100. 1e-6 is arithmetic tolerance.
    """
    mean, cov = builder.gp_posterior(
        np.array([0.0]),
        np.array([7.0]),
        np.array([0.0, 100.0]),
        prior_mean=3.0,
        amplitude=1.0,
        length=1.0,
        noise=1e-8,
    )
    assert mean == pytest.approx([7.0, 3.0], rel=0, abs=1e-6)
    assert cov[1, 1] > cov[0, 0]


def test_bands_widen_away_from_data():
    """Known-noise OLS covariance and GPML Alg.2.1 posterior variances.

    On the symmetric training example x=-1,0,1, prediction at 20 is
    less constrained than prediction at 0. This is no coverage validation.
    """
    x, y, query = (
        np.array([-1.0, 0.0, 1.0]),
        np.array([4.0, 3.0, 2.0]),
        np.array([0.0, 20.0]),
    )
    _, cov = builder.line_posterior(x, y, query, noise=0.1)
    assert cov[1, 1] > cov[0, 0]
    _, cov = builder.gp_posterior(
        x, y, query, prior_mean=3.0, amplitude=1.0, length=2.0, noise=0.1
    )
    assert cov[1, 1] > cov[0, 0]


def test_first_crossing_hand_example():
    """Linear interpolation: 8 mm at 2030, 4 mm at 2032 crosses 6 in 2031.

    Constant 8 never crosses; starting at 6 crosses at the first grid point.
    Values are arbitrary arithmetic fixtures, not engineering limits.
    """
    got = builder.first_crossings(
        np.array([2030.0, 2032.0]), np.array([[8.0, 4.0], [8.0, 8.0], [6.0, 4.0]]), 6.0
    )
    assert got[0] == 2031.0
    assert np.isinf(got[1])
    assert got[2] == 2030.0


@pytest.fixture(scope="module")
def built(tmp_path_factory):
    path = tmp_path_factory.mktemp("forecasts")
    builder.build(output_dir=path)
    return path


def embedded(page):
    return json.loads(
        re.search(
            r'<script id="forecast-data" type="application/json">(.*?)</script>',
            page,
            re.S,
        )[1]
    )


def test_record_and_threshold_are_identical(built):
    manifests = [
        json.loads((built / f"{name}.manifest.json").read_text())
        for name in builder.PAGE_NAMES
    ]
    assert manifests[0]["record_sha256"] == manifests[1]["record_sha256"]
    assert manifests[0]["threshold_sha256"] == manifests[1]["threshold_sha256"]
    datasets = [
        embedded((built / f"{name}.html").read_text()) for name in builder.PAGE_NAMES
    ]
    assert datasets[0] == datasets[1]
    for manifest in manifests:
        assert manifest["parameters"]["status"] == "SYNTHETIC"
        assert manifest["provenance"]["responsibility"] == "maintainer"
        for relative, digest in manifest["sha256"].items():
            path = (
                built / Path(relative).name
                if relative.endswith(".html")
                else ROOT / relative
            )
            assert hashlib.sha256(path.read_bytes()).hexdigest() == digest


@pytest.mark.parametrize("name", ["uncertainty-fan", "uncertainty-ranges"])
def test_page_meaning_and_rebuild(built, tmp_path, name):
    builder.build(output_dir=tmp_path)
    for suffix in ("html", "manifest.json"):
        path = f"{name}.{suffix}"
        assert (tmp_path / path).read_bytes() == (built / path).read_bytes()
        assert (ROOT / builder.OUTPUT_REL / path).read_bytes() == (
            built / path
        ).read_bytes()
    page = (built / f"{name}.html").read_text()
    for phrase in (
        "SYNTHETIC",
        "mm",
        "90%",
        "latent trend",
        "future observations",
        "validation gap",
        "Remaining life is not probability of failure",
        "5th",
        "95th",
        "maintainer",
        "AI",
        "PCG64",
        "2026",
    ):
        assert phrase in page
    assert "fetch(" not in page and "XMLHttpRequest" not in page
    assert not re.search(r'(?:src|href)=["\']https?://', page)


def test_risk_cell_rule_and_assumptions(built):
    """workflow.json states <=5 years high, <=10 medium, else low; consequence=2.

    Independent arithmetic example: 2030-2026=4 -> row 3, 2034-2026=8
    -> row 2, 2040-2026=14 -> row 1. This is a synthetic teaching rule.
    """
    assert builder.risk_cell(2030.0, 2026.0, [5.0, 10.0], 2) == [3, 2]
    assert builder.risk_cell(2034.0, 2026.0, [5.0, 10.0], 2) == [2, 2]
    assert builder.risk_cell(2040.0, 2026.0, [5.0, 10.0], 2) == [1, 2]
    assert builder.risk_cell(None, 2026.0, [5.0, 10.0], 2) is None
    page = (built / "uncertainty-ranges.html").read_text()
    data = embedded(page)
    for name, result in data["methods"].items():
        cell = builder.risk_cell(
            result["crossing_mean"],
            data["boundary_year"],
            data["parameters"]["risk"]["cutoffs_years"],
            2,
        )
        assert result["cell"] == cell
        assert f'data-method="{name}" data-cell="{cell[0]}-{cell[1]}"' in page
    assert "Likelihood assumption" in page and "Consequence assumption" in page
    assert "no validated mapping" in page
    assert "ILLUSTRATIVE" in page


def test_censored_quantiles_are_not_finite_years():
    """A sorted sample [2030, inf] has a censored 95th quantile, not zero."""
    assert builder.crossing_quantile(np.array([2030.0, np.inf]), 0.95) is None


def test_generated_pages_reuse_public_wording_checker(built):
    from scripts.legal import check_identifiers as gate

    rules = gate.load_rules()
    # The repository's scanner accepts explicit paths, including untracked output.
    findings, scanned, _, uninspectable = gate.check(
        [str(built / f"{name}.html") for name in builder.PAGE_NAMES],
        rules,
    )
    assert scanned == len(builder.PAGE_NAMES)
    assert not findings and not uninspectable


def test_registered_freshness_rebuild(built, tmp_path):
    from scripts import check_generated_html as checker

    entry = next(
        e
        for e in checker.GENERATORS
        if e.script.endswith("build_uncertainty_forecasts.py")
    )
    assert len(entry.outputs) == 4  # Two pages and two digest manifests.
    # A minimal isolated copy is enough for this builder; no project environment.
    import shutil

    shutil.copytree(ROOT / "scripts/capabilities", tmp_path / "scripts/capabilities")
    assert checker.run_generator(tmp_path, entry) is None
    for relative in entry.outputs:
        assert (tmp_path / relative).read_bytes() == (ROOT / relative).read_bytes()


def test_all_saved_pages_have_no_external_urls(built):
    pages = [built / f"{name}.html" for name in builder.PAGE_NAMES]
    pages.append(ROOT / "docs/api/installation/installation-heading-explorer.html")
    for path in pages:
        assert not re.search(r"https?://", path.read_text(encoding="utf-8"))


def test_changed_synthetic_input_updates_visible_labels(tmp_path):
    """Arbitrary replacement input 6.5 mm must label the threshold as 6.5 mm.

    This checks retained input/display agreement, not a threshold calculation.
    """
    parameters = json.loads(builder.DATA.read_text(encoding="utf-8"))
    parameters["forecast"]["threshold_mm"] = 6.5
    source = tmp_path / "workflow.json"
    source.write_text(json.dumps(parameters), encoding="utf-8")
    builder.build(data_path=source, output_dir=tmp_path)
    for name in builder.PAGE_NAMES:
        page = (tmp_path / f"{name}.html").read_text(encoding="utf-8")
        assert "<strong>6.5 mm</strong>" in page
        assert embedded(page)["parameters"]["forecast"]["threshold_mm"] == 6.5
