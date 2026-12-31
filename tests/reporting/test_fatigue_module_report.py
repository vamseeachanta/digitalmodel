# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the structural/fatigue module report (#3321).

Expected values are the closed forms H1 to H5 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_fatigue_module_report.py"
REPORT = ROOT / "docs/reports/modules/fatigue"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("fatigue_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: N = A S^-m with A = 1e12 MPa^3, m = 3.
    assert data["allowable_cycles_100_MPa"] == pytest.approx(1e6, **EXACT)
    assert data["allowable_cycles_200_MPa"] == pytest.approx(1.25e5, **EXACT)
    assert data["stress_range_at_1e6_cycles_MPa"] == pytest.approx(100.0, **EXACT)
    # H2: ASTM E1049 three-point count of 0, 100, -100, 50, -50, 100, 0.
    assert data["rainflow"] == {"100": 2.0, "200": 1.0}
    # H3: 2/1e6 + 1/1.25e5.
    assert data["miner_damage"] == pytest.approx(1e-5, **EXACT)
    assert data["miner_cycles_processed"] == pytest.approx(3.0, **EXACT)
    # H4: 50 / (1 - 100/500).
    assert data["goodman_equivalent_amplitude_MPa"] == pytest.approx(62.5, **EXACT)
    # H5: flat 100 MPa^2/Hz over 0.1-0.2 Hz; Rayleigh ranges of scale 2 sqrt(m0).
    nb = data["narrow_band"]
    m0 = 100 * 0.1
    nu0 = math.sqrt((0.2**3 - 0.1**3) / (3 * 0.1))
    rate = nu0 * (2 * math.sqrt(2 * m0)) ** 3 * math.gamma(2.5) / 1e12
    assert nb["m0_MPa2"] == pytest.approx(m0, **EXACT)
    assert nb["zero_crossing_rate_Hz"] == pytest.approx(nu0, rel=1e-6, abs=0)
    assert nb["damage_rate_per_s"] == pytest.approx(rate, rel=1e-6, abs=0)
    assert nb["damage_rate_per_s"] == pytest.approx(1.452980e-10, rel=1e-6, abs=0)
    assert nb["life_s"] == pytest.approx(1 / rate, rel=1e-6, abs=0)
    # F1 (closed, #6738): the cap gives 1e7 forward; past the cap the inverse
    # is the fatigue limit, 0 MPa, not (A/1e9)^(1/3) = 10 MPa.
    assert data["cap_probe"]["forward_cycles"] == pytest.approx(1e7, **EXACT)
    assert data["cap_probe"]["inverse_stress_at_A_over_S_m_MPa"] == 0.0


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["miner_damage"] = 2e-5
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_nonfinite_result_and_scratch_in_checkout_are_refused():
    module = builder()
    with pytest.raises(ValueError, match="finite"):
        module.kit.canonical({"x": math.nan})
    with pytest.raises(ValueError, match="outside the checkout"):
        module.calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_rendered_miner_step_is_unambiguous():
    # 1/1.25 x 10^5 read left to right is 80 000, not 8 x 10^-6.
    section = (REPORT / "index.html").read_text(encoding="utf-8").split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert 2 / 10**6 + 1 / (1.25 * 10**5) == pytest.approx(1e-5, rel=1e-12)
    assert "D = 2/10⁶ + 1/(1.25 × 10⁵) = 2 × 10⁻⁶ + 8 × 10⁻⁶ = 10⁻⁵." in section
    assert "1/1.25 × 10⁵" not in section


def _manifest():
    return json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))


def test_reviewed_revision_holds_the_bound_source_bytes():
    # Main holds the reviewed baseline. The delivery check also verifies
    # every current digest against the checkout that builds the report.
    module = builder()
    manifest = _manifest()
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(module.SPEC.sources)
    changed = [p for p in reviewed if reviewed[p] != manifest["sources"][p]]
    assert changed == manifest["changed_since_review"] == [
        "src/digitalmodel/structural/fatigue/damage_accumulation.py",
        "src/digitalmodel/structural/fatigue/sn_curves.py",
    ]
    try:
        module.kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=reviewed))
    except LookupError as error:
        pytest.skip(str(error))


def test_reviewed_revision_is_in_the_history_of_head():
    # #7529: a squash merge leaves a branch-only commit out of main, and the
    # main-after-merge clone, which fetches main only, then cannot find it.
    module = builder()
    revision = module.SPEC.reviewed_revision
    if module.kit._git("cat-file", "-e", f"{revision}^{{commit}}").returncode:
        if module.kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
            pytest.skip(f"{revision} is not in this shallow checkout")
    ancestor = module.kit._git("merge-base", "--is-ancestor", revision, "HEAD")
    assert ancestor.returncode == 0, f"reviewed revision {revision} is not in the history of HEAD"


@pytest.mark.parametrize("revision", [
    "7b434eb4ded08a52c121bd37975f2119a723cb2c",  # pre-fix accumulator
    "7b434eb4ded0",  # abbreviated
    "7B434EB4DED08A52C121BD37975F2119A723CB2C",  # upper case
    "0" * 40,  # well formed, not a commit
    "nan",
    "",
])
def test_wrong_or_malformed_revision_is_refused(revision):
    module = builder()
    spec = copy.copy(module.SPEC)
    spec.reviewed_revision = revision
    manifest = dict(_manifest(), reviewed_source_revision=revision)
    try:
        with pytest.raises(AssertionError):
            module.kit.check_reviewed_revision(spec, manifest)
    except LookupError as error:
        pytest.skip(str(error))


def test_source_missing_from_manifest_or_revision_is_refused():
    module = builder()
    manifest = _manifest()
    sources = dict(manifest["reviewed_sources"])
    sources.pop("src/digitalmodel/structural/fatigue/damage_accumulation.py")
    with pytest.raises(AssertionError, match="not bound"):
        module.kit.check_reviewed_revision(module.SPEC, dict(manifest, sources=sources))
    spec = copy.copy(module.SPEC)
    spec.sources = [*spec.sources, "src/digitalmodel/structural/fatigue/no_such_module.py"]
    sources = dict(manifest["reviewed_sources"], **{spec.sources[-1]: "0" * 64})
    try:
        with pytest.raises(AssertionError, match="does not exist"):
            module.kit.check_reviewed_revision(spec, dict(manifest, sources=sources))
    except LookupError as error:
        pytest.skip(str(error))


def test_latest_revision_row_names_the_bound_commit():
    # audit 037 r3: revision I named the round-1 commit 1acc717 while the
    # manifest bound a7e4ee2; the history must name the commit it binds.
    module = builder()
    short = module.SPEC.reviewed_revision[:7]
    latest = module.SPEC.changes[-1]["change"]
    assert short in latest, f"latest revision row does not name {short}: {latest}"
    assert _manifest()["reviewed_source_revision"].startswith(short)
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert short in changes[-1]["change"]
    assert "1acc717" not in (REPORT / "index.html").read_text(encoding="utf-8")
