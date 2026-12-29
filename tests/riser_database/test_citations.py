"""Suite 5 (#1245): the 4 citation defenses for the riser getters, adapted from
tests/orcaflex/test_mooring_design_citations.py:

  (a) fail-closed on a missing wiki page (CitationResolutionError carries code_id)
  (b) user-override-wins (note records the override and the standard value)
  (c) standalone-graceful one-shot RuntimeWarning from the consumer helper
  (d) bounded-walk sentinel (degraded resolution terminates fast)

plus the explicit `pip install digitalmodel` no-wiki path: with every
resolution route disabled, direct getter calls FAIL CLOSED and only the
consumer helper degrades.
"""

from __future__ import annotations

import datetime
import math
import shutil
import time
import warnings
from pathlib import Path, PureWindowsPath

import numpy as np
import pytest

from digitalmodel.citations.resolver import find_wiki_content_root

from digitalmodel.citations import CitationResolutionError
from digitalmodel.riser_database import getters


def _fixture_repo_root() -> Path:
    """Vendored wiki fixture root (frontmatter-only pages, see
    tests/citations/fixtures/**/FIXTURE_PROVENANCE.md)."""
    return Path(__file__).resolve().parent.parent / "citations" / "fixtures"


def _amjig_repo_root() -> Path:
    root = find_wiki_content_root()
    if root is not None:
        page = root / "wikis/engineering-standards/wiki/standards/amjig-2000.md"
        if page.is_file():
            return root
    pytest.skip("amjig-2000 wiki criteria page not available")


@pytest.fixture(autouse=True)
def _reset_caches(monkeypatch):
    from digitalmodel.citations import resolver as _resolver

    _resolver._RESOLUTION_CACHE.clear()
    monkeypatch.setattr(getters, "_CITATION_WARNED", False)
    yield
    _resolver._RESOLUTION_CACHE.clear()


@pytest.fixture(autouse=True)
def _unset_env(monkeypatch):
    monkeypatch.delenv("DIGITALMODEL_REPO_ROOT", raising=False)
    monkeypatch.delenv("LLM_WIKI_PATH", raising=False)


@pytest.fixture(autouse=True)
def _disable_known_clones(monkeypatch):
    from digitalmodel.citations import resolver as _resolver

    monkeypatch.setattr(_resolver, "_KNOWN_LOCAL_CLONES", ())


@pytest.fixture()
def _no_wiki_anywhere(tmp_path, monkeypatch):
    """Simulate `pip install digitalmodel` with no wiki: env unset, known
    clones disabled (autouse), and the resolver's parent walk re-rooted into a
    deep tree that contains no clone."""
    from digitalmodel.citations import resolver as _resolver

    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "no-config"))
    deep = tmp_path
    for i in range(20):
        deep = deep / f"d{i}"
    deep.mkdir(parents=True)
    monkeypatch.setattr(_resolver, "__file__", str(deep / "resolver.py"))


# -- behavior against the vendored fixture --------------------------------------


def test_get_riser_dff_emits_f201_citation():
    cv = getters.get_riser_dff(repo_root=_fixture_repo_root())
    assert cv.value == 10.0
    assert cv.citation.code_id == "dnv-os-f201"
    assert cv.citation.publisher == "DNV"
    assert cv.citation.revision == "2010"
    assert cv.citation.source_sibling == "generic"
    assert cv.units == "dimensionless"


def test_get_riser_dff_without_class_states_high_class_basis():
    # #2742 item 3: 10.0 is the DNV-OS-F201 High-class value; the note must say so.
    cv = getters.get_riser_dff(repo_root=_fixture_repo_root())
    assert "High safety class (no safety_class given): DFF 10.0" in cv.citation.note
    assert "Low 3.0, Normal 6.0, High 10.0" in cv.citation.note


@pytest.mark.parametrize(("safety_class", "expected"),
                         [("low", 3.0), ("normal", 6.0), ("high", 10.0)])
def test_get_riser_dff_by_safety_class(safety_class, expected):
    cv = getters.get_riser_dff(safety_class=safety_class, repo_root=_fixture_repo_root())
    assert cv.value == expected
    assert f"{safety_class.capitalize()} safety class" in cv.citation.note
    assert cv.citation.code_id == "dnv-os-f201"


def test_get_riser_dff_override_cites_class_value():
    cv = getters.get_riser_dff(safety_class="normal", override=4.0,
                               repo_root=_fixture_repo_root())
    assert cv.value == 4.0
    assert cv.citation.note == "user override; standard value 6.0 (Normal safety class)"


def test_get_riser_scf_emits_c203_citation():
    cv = getters.get_riser_scf(repo_root=_fixture_repo_root())
    assert cv.value == 1.0
    assert cv.citation.code_id == "dnv-rp-c203"
    assert cv.citation.revision == "2021"
    assert cv.citation.source_sibling == "generic"
    # The standard sources the METHODOLOGY; 1.0 is the neutral default.
    assert "methodology" in cv.citation.note.lower()


def test_get_tension_weight_factor_emits_16q_citation():
    cv = getters.get_tension_weight_factor(repo_root=_fixture_repo_root())
    assert cv.value == 1.05
    assert cv.citation.code_id == "api-rp-16q"
    assert cv.citation.publisher == "API"
    assert cv.citation.revision == "1993"  # 1st Ed. 1993, not 2017
    assert cv.citation.source_sibling == "generic"
    assert "3.3" in cv.citation.section
    assert cv.units == "dimensionless"


def test_get_buoyancy_tension_factor_emits_16q_citation():
    cv = getters.get_buoyancy_tension_factor(repo_root=_fixture_repo_root())
    assert cv.value == 0.96
    assert cv.citation.code_id == "api-rp-16q"
    assert cv.citation.publisher == "API"
    assert cv.citation.revision == "1993"
    assert cv.citation.source_sibling == "generic"
    assert "3.3" in cv.citation.section


def test_16q_getters_are_in_parity_with_stackup_literals():
    """The getters must return exactly the drilling_riser.stackup literals —
    the calc still uses the module constants; the getters cite the same values.
    """
    from digitalmodel.drilling_riser import stackup

    f_wt = getters.get_tension_weight_factor(repo_root=_fixture_repo_root())
    f_bt = getters.get_buoyancy_tension_factor(repo_root=_fixture_repo_root())
    assert f_wt.value == stackup.F_WT_DEFAULT == 1.05
    assert f_bt.value == stackup.F_BT_DEFAULT == 0.96
    # And no getter exists for the 1.25 top-tension factor (no 16Q provision).
    assert not hasattr(getters, "get_tension_safety_factor")


# -- defense (a): fail-closed ----------------------------------------------------


def test_fail_closed_on_missing_wiki_page(tmp_path, monkeypatch):
    (tmp_path / "knowledge" / "wikis").mkdir(parents=True)
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    with pytest.raises(CitationResolutionError) as exc:
        getters.get_riser_dff()
    assert exc.value.code_id == "dnv-os-f201"
    assert exc.value.reason == "page_missing"


# -- defense (b): user override wins ---------------------------------------------


def test_user_override_wins_for_dff():
    cv = getters.get_riser_dff(override=3.0, repo_root=_fixture_repo_root())
    assert cv.value == 3.0
    assert "user override" in cv.citation.note
    assert "10.0" in cv.citation.note  # standard value still cited


def test_user_override_wins_for_scf():
    cv = getters.get_riser_scf(override=1.2, repo_root=_fixture_repo_root())
    assert cv.value == 1.2
    assert "user override" in cv.citation.note
    assert "1.0" in cv.citation.note


def test_user_override_wins_for_f_wt():
    cv = getters.get_tension_weight_factor(override=1.1, repo_root=_fixture_repo_root())
    assert cv.value == 1.1
    assert "user override" in cv.citation.note
    assert "1.05" in cv.citation.note  # standard value still cited


def test_user_override_wins_for_f_bt():
    cv = getters.get_buoyancy_tension_factor(
        override=0.9, repo_root=_fixture_repo_root()
    )
    assert cv.value == 0.9
    assert "user override" in cv.citation.note
    assert "0.96" in cv.citation.note


# -- #1281a envelope criteria getters --------------------------------------------


def test_get_von_mises_design_factor_emits_2rd_citation():
    cv = getters.get_von_mises_design_factor(repo_root=_fixture_repo_root())
    assert cv.value == 0.67
    assert cv.citation.code_id == "api-std-2rd"
    assert cv.citation.publisher == "API"
    assert cv.citation.revision == "2e-2013"
    assert cv.citation.source_sibling == "generic"
    assert cv.units == "dimensionless"


def test_get_flexjoint_angle_limit_mean_and_max():
    mean = getters.get_flexjoint_angle_limit("mean", repo_root=_fixture_repo_root())
    mx = getters.get_flexjoint_angle_limit("max", repo_root=_fixture_repo_root())
    assert mean.value == 2.0 and mx.value == 4.0
    assert mean.citation.code_id == mx.citation.code_id == "api-rp-16q"
    assert mean.citation.revision == "1993"
    assert mean.units == "degrees"


def test_get_flexjoint_angle_limit_rejects_unknown_kind():
    with pytest.raises(ValueError):
        getters.get_flexjoint_angle_limit("median", repo_root=_fixture_repo_root())


def test_get_amjig_envelope_criteria_emits_private_wiki_citation():
    """AMJIG values resolve only in-context; no licensed values live here."""
    amjig = getters.get_amjig_envelope_criteria(
        "connected", repo_root=_amjig_repo_root()
    )
    plain_vm = getters.get_von_mises_design_factor(repo_root=_fixture_repo_root())

    assert amjig.criteria_set == "16q-amjig"
    assert amjig.category
    assert amjig.von_mises_design_factor.value != plain_vm.value
    assert amjig.von_mises_design_factor.citation.code_id == "amjig-2000"
    assert amjig.flexjoint_angle_max_deg.citation.code_id == "amjig-2000"


def test_get_amjig_envelope_criteria_fails_closed_without_wiki(_no_wiki_anywhere):
    with pytest.raises(CitationResolutionError) as exc:
        getters.get_amjig_envelope_criteria("connected")
    assert exc.value.code_id in {"<resolver>", "amjig-2000"}


def test_von_mises_getter_matches_code_check_engine_default():
    """Parity: the getter value equals the public APIRP2RDInput.design_factor."""
    from digitalmodel.orcaflex.code_check_engine import APIRP2RDInput

    cv = getters.get_von_mises_design_factor(repo_root=_fixture_repo_root())
    assert cv.value == APIRP2RDInput().design_factor == 0.67


# -- defenses (c)+(d) + pip-no-wiki path ------------------------------------------


def test_pip_no_wiki_direct_getter_fails_closed(_no_wiki_anywhere):
    with pytest.raises(CitationResolutionError):
        getters.get_riser_dff()


def test_pip_no_wiki_helper_warns_once_and_degrades(_no_wiki_anywhere):
    t0 = time.perf_counter()
    with pytest.warns(RuntimeWarning, match="standalone mode"):
        assert getters.riser_citations() == {}
    elapsed = time.perf_counter() - t0
    # defense (d): degraded resolution is bounded (no unbounded parent walk)
    assert elapsed < 0.5
    # one-shot: the second call is silent
    with warnings.catch_warnings():
        warnings.simplefilter("error", RuntimeWarning)
        assert getters.riser_citations() == {}


def test_helper_tracks_resolver_standalone_reason_prefix(
    _no_wiki_anywhere, monkeypatch
):
    """Changing resolver wording shall preserve the standalone contract."""
    from digitalmodel.citations import resolver

    prefix = "synthetic_unconfigured:"
    monkeypatch.setattr(resolver, "RESOLVER_UNCONFIGURED_PREFIX", prefix, raising=False)
    with pytest.raises(CitationResolutionError) as exc:
        resolver.resolve_wiki_base()
    reason_matches = exc.value.reason.startswith(prefix)
    assert reason_matches
    with pytest.warns(RuntimeWarning, match="standalone mode"):
        assert getters.riser_citations() == {}


def test_resolver_diagnostic_paths_use_forward_slashes():
    """Relative Windows paths retain portable separators in diagnostics."""
    from digitalmodel.citations import resolver

    path = PureWindowsPath("wiki") / "standards"
    assert resolver._redact(path) == "wiki/standards"


def test_helper_returns_cited_values_in_context():
    cited = getters.riser_citations(repo_root=_fixture_repo_root())
    assert set(cited) == {"dff", "scf", "f_wt", "f_bt", "von_mises_df"}
    assert cited["dff"].value == 10.0
    assert cited["scf"].value == 1.0
    assert cited["f_wt"].value == 1.05
    assert cited["f_bt"].value == 0.96
    assert cited["von_mises_df"].value == 0.67


def test_helper_rejects_stale_configured_wiki(tmp_path, monkeypatch):
    """Issue 2166: stale metadata shall raise, rather than remove citations.

    The frontmatter-only fixture supplies identity metadata, not engineering
    values. Replacing its revision with a synthetic sentinel independently
    establishes the expected mismatch; no calculation is performed.
    """
    root = shutil.copytree(_fixture_repo_root(), tmp_path / "wiki")
    page = (
        root / "knowledge" / "wikis" / "engineering-standards" / "wiki"
        / "standards" / "dnv-rp-c203.md"
    )
    metadata = page.read_text(encoding="utf-8")
    metadata = metadata.replace('revision: "2021"', 'revision: "stale-test-revision"')
    page.write_text(metadata, encoding="utf-8", newline="\n")
    monkeypatch.setenv("LLM_WIKI_PATH", str(root))

    with pytest.raises(CitationResolutionError) as exc:
        getters.riser_citations()

    assert exc.value.code_id == "dnv-rp-c203"
    assert exc.value.reason.startswith("frontmatter_mismatch:revision:")


@pytest.mark.parametrize("route", ["explicit", "environment"])
@pytest.mark.parametrize(
    "code_id", ["dnv-os-f201", "dnv-rp-c203", "api-rp-16q", "api-std-2rd"]
)
@pytest.mark.parametrize(
    "failure", ["page_missing", "frontmatter_missing", "frontmatter_mismatch"]
)
def test_helper_preserves_configured_page_errors(
    tmp_path, monkeypatch, route, code_id, failure
):
    """The schema contract rejects missing pages and invalid identity metadata.

    Identity fields come from the frontmatter-only citation fixtures, whose
    provenance is recorded in FIXTURE_PROVENANCE.md. Missing pages and synthetic
    revisions independently establish the expected errors; no licensed value
    or engineering calculation is used.
    """
    filename = f"{code_id}.md"
    ignore = shutil.ignore_patterns(filename) if failure == "page_missing" else None
    root = shutil.copytree(_fixture_repo_root(), tmp_path / "wiki", ignore=ignore)
    page = (
        root / "knowledge" / "wikis" / "engineering-standards" / "wiki"
        / "standards" / filename
    )
    if failure == "frontmatter_missing":
        page.write_text(
            "Synthetic page without frontmatter.\n", encoding="utf-8", newline="\n"
        )
    elif failure == "frontmatter_mismatch":
        lines = page.read_text(encoding="utf-8").splitlines()
        page.write_text(
            "\n".join(
                "revision: stale-test-revision" if line.startswith("revision:") else line
                for line in lines
            ) + "\n",
            encoding="utf-8",
            newline="\n",
        )
    repo_root = root if route == "explicit" else None
    if route == "environment":
        monkeypatch.setenv("LLM_WIKI_PATH", str(root))

    with pytest.raises(CitationResolutionError) as exc:
        getters.riser_citations(repo_root=repo_root)

    assert exc.value.code_id == code_id
    assert exc.value.wiki_path.endswith(filename)
    assert exc.value.reason.startswith(failure)


@pytest.mark.parametrize("route", ["explicit", "LLM_WIKI_PATH", "DIGITALMODEL_REPO_ROOT"])
@pytest.mark.parametrize("root_kind", ["missing", "empty", "file"])
def test_helper_rejects_invalid_configured_root(tmp_path, monkeypatch, route, root_kind):
    """An explicit configuration is not standalone discovery, even if invalid.

    Synthetic absent, empty and non-directory roots contain no source data;
    rejection follows the resolver and schema configuration contracts.
    """
    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "no-config"))
    root = tmp_path / "invalid-wiki"
    if root_kind == "empty":
        root.mkdir()
    elif root_kind == "file":
        root.write_text(
            "Synthetic non-directory root.\n", encoding="utf-8", newline="\n"
        )
    repo_root = root if route == "explicit" else None
    if route != "explicit":
        monkeypatch.setenv(route, str(root))
    # A valid lower-priority clone must not hide an invalid configuration.
    from digitalmodel.citations import resolver

    monkeypatch.setattr(resolver, "_KNOWN_LOCAL_CLONES", (_fixture_repo_root(),))

    with pytest.raises(CitationResolutionError) as exc:
        getters.riser_citations(repo_root=repo_root)

    if route == "explicit":
        assert exc.value.reason == "page_missing"
        assert exc.value.code_id == "dnv-os-f201"
    else:
        if route == "DIGITALMODEL_REPO_ROOT":
            expected = "digitalmodel_repo_root_invalid:"
        elif root_kind == "missing":
            expected = "llm_wiki_path_invalid:"
        else:
            expected = "llm_wiki_path_stale_clone:"
        assert exc.value.reason.startswith(expected)
        assert exc.value.code_id == "<resolver>"
        assert root.as_posix() in exc.value.reason


def test_standalone_warning_does_not_mask_later_configuration(
    _no_wiki_anywhere, tmp_path, monkeypatch
):
    """A warned standalone caller shall recover and still reject stale metadata.

    The expected complete bundle comes from the documented public wrapper
    contract. A synthetic revision then invalidates that bundle independently
    of the warning state. No engineering value is asserted.
    """
    with pytest.warns(RuntimeWarning, match="standalone mode"):
        assert getters.riser_citations() == {}
    root = shutil.copytree(_fixture_repo_root(), tmp_path / "wiki")
    monkeypatch.setenv("LLM_WIKI_PATH", str(root))

    with warnings.catch_warnings():
        warnings.simplefilter("error", RuntimeWarning)
        cited = getters.riser_citations()
        assert set(cited) == {"dff", "scf", "f_wt", "f_bt", "von_mises_df"}
        # This fixture uses the overlay layout, matching the resolver contract.
        page = root / "knowledge" / cited["von_mises_df"].citation.wiki_path
        text = page.read_text(encoding="utf-8")
        text = text.replace('revision: "2e-2013"', 'revision: "stale-test-revision"')
        page.write_text(text, encoding="utf-8", newline="\n")
        with pytest.raises(CitationResolutionError) as exc:
            getters.riser_citations()

    assert exc.value.code_id == "api-std-2rd"
    assert exc.value.reason.startswith("frontmatter_mismatch:revision:")


# -- AMJIG criteria page: synthetic values, so the getter is tested without the licensed page ---


def _amjig_page(root: Path, body: str) -> Path:
    page = root / "wikis/engineering-standards/wiki/standards/amjig-2000.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: amjig-2000\npublisher: AMJIG\nrevision: Rev 2 (2000)\n---\n" + body,
        encoding="utf-8",
    )
    return root


_SYNTHETIC_AMJIG = """
```yaml
unrelated: 1
```

```yaml
amjig_envelope_criteria_v1:
  criteria_by_mode:
    drilling: {category: synthetic, von_mises_design_factor: 0.5,
               flexjoint_angle_mean_deg: 1.25, flexjoint_angle_max_deg: 3.5}
    connected: {von_mises_design_factor: 0.6, flexjoint_angle_mean_deg: 1.5}
    hang_off: not a mapping
```
"""


def test_amjig_getter_reads_the_mode_row_with_units(tmp_path):
    criteria = getters.get_amjig_envelope_criteria(
        "drilling", repo_root=_amjig_page(tmp_path, _SYNTHETIC_AMJIG)
    )
    assert (criteria.criteria_set, criteria.category) == ("16q-amjig", "synthetic")
    assert criteria.von_mises_design_factor.value == 0.5
    assert criteria.von_mises_design_factor.units == "dimensionless"
    assert criteria.flexjoint_angle_mean_deg.value == 1.25
    assert criteria.flexjoint_angle_max_deg.value == 3.5
    assert criteria.flexjoint_angle_max_deg.units == "degrees"
    assert criteria.flexjoint_angle_max_deg.citation.code_id == "amjig-2000"


@pytest.mark.parametrize("mode, reason", [
    ("drift_off", "mode_missing:drift_off"),
    ("hang_off", "mode_payload_invalid:hang_off"),
    ("connected", "field_missing:connected:flexjoint_angle_max_deg"),
])
def test_amjig_getter_never_fills_a_missing_value(tmp_path, mode, reason):
    root = _amjig_page(tmp_path, _SYNTHETIC_AMJIG)
    with pytest.raises(CitationResolutionError, match=reason):
        getters.get_amjig_envelope_criteria(mode, repo_root=root)


def test_amjig_getter_requires_the_criteria_block(tmp_path):
    root = _amjig_page(tmp_path, "No machine-readable block.\n")
    with pytest.raises(CitationResolutionError, match="criteria_block_missing"):
        getters.get_amjig_envelope_criteria("drilling", repo_root=root)


def test_envelope_criteria_take_the_amjig_limits(tmp_path):
    from digitalmodel.drilling_riser.envelope import OperatingMode, resolve_envelope_criteria

    root = _amjig_page(tmp_path, _SYNTHETIC_AMJIG)
    criteria = resolve_envelope_criteria(
        OperatingMode.DRILLING, criteria_set="16q-amjig", repo_root=root
    )
    assert criteria.flexjoint_angle_mean_deg == 1.25
    assert criteria.flexjoint_angle_max_deg == 3.5
    assert criteria.von_mises_design_factor == 0.5
    assert (criteria.criteria_set, criteria.category) == ("16q-amjig", "synthetic")
    with pytest.raises(ValueError, match="criteria_set must be one of"):
        resolve_envelope_criteria(criteria_set="unknown", repo_root=root)


def test_user_override_wins_for_von_mises_and_angle_limits():
    root = _fixture_repo_root()
    factor = getters.get_von_mises_design_factor(override=0.8, repo_root=root)
    assert factor.value == 0.8
    assert factor.citation.note == "user override; standard value 0.67"
    for kind, standard in (("mean", 2.0), ("max", 4.0)):
        limit = getters.get_flexjoint_angle_limit(kind, override=1.5, repo_root=root)
        assert limit.value == 1.5
        assert limit.citation.note == f"user override; standard value {standard}"


# -- #3272: SCF clause locator and override domain --------------------------------


def test_get_riser_scf_cites_the_scf_section_3272():
    """The official October 2011 contents list Sec.2 as fatigue analysis based
    on S-N data and Sec.3 as stress concentration factors. The 2021 numbering
    was not checked against the licensed copy, so the locator says so."""
    for override in (None, 1.2):
        cv = getters.get_riser_scf(override=override, repo_root=_fixture_repo_root())
        assert cv.citation.section == (
            "Sec.3 (stress concentration factors; 2021 numbering assumed)")


def test_get_riser_scf_override_domain_3272():
    """A positive finite real scalar, NumPy integers included; nothing else."""
    import datetime

    import numpy as np

    for value in (np.int32(2), np.int64(2), np.float32(1.5), 0.8):
        cv = getters.get_riser_scf(override=value, repo_root=_fixture_repo_root())
        assert cv.value == float(value) and type(cv.value) is float
    bad_values = (
        True, False, np.bool_(True), float("nan"), float("inf"), np.float64("nan"),
        0.0, -1.0, np.int32(0), object(), "1.2", "", 1 + 0j, np.complex128(1),
        datetime.timedelta(1), datetime.datetime(2021, 1, 1), np.ma.masked,
    )
    for bad in bad_values:
        with pytest.raises((TypeError, ValueError), match="scf override"):
            getters.get_riser_scf(override=bad, repo_root=_fixture_repo_root())


# -- #6723 S14-S17: f_wt, f_bt, design factor and angle override domains ----------
# f_wt: positive finite real scalar. f_bt: (0, 1], a buoyancy loss factor.
# Von Mises design factor: (0, 1], allowable = DF x SMYS. Angle: (0, 90] degrees.


def _angle_mean_6723(**kw):
    return getters.get_flexjoint_angle_limit("mean", **kw)


def _angle_max_6723(**kw):
    return getters.get_flexjoint_angle_limit("max", **kw)


CASES_6723 = [
    ("f_wt override", getters.get_tension_weight_factor, (1.1, np.int32(2), 5.0), ()),
    ("f_bt override", getters.get_buoyancy_tension_factor, (0.9, 1.0, np.float32(0.5)), (1.01, 2.0)),
    ("design factor override", getters.get_von_mises_design_factor, (0.8, 1.0, np.int64(1)), (1.01,)),
    ("angle override", _angle_mean_6723, (1.5, np.int32(3), 90.0), (90.5, 360.0)),
    ("angle override", _angle_max_6723, (1.5, np.int16(10), 0.5), (91.0,)),
]

COMMON_BAD_6723 = (
    True, False, np.bool_(True), math.nan, math.inf, -math.inf, np.float64("nan"),
    0.0, -1.0, np.int32(0), np.int32(-2), object(), "1.0", "nan", "",
    1 + 0j, np.complex128(1), datetime.timedelta(1), datetime.datetime(2021, 1, 1),
    np.ma.masked, [1.0], np.array([1.0]),
)


@pytest.mark.parametrize("name, getter, good, _bad", CASES_6723)
def test_override_accepts_domain_6723(name, getter, good, _bad):
    for value in good:
        cv = getter(override=value, repo_root=_fixture_repo_root())
        assert cv.value == float(value) and type(cv.value) is float
        assert "user override" in cv.citation.note


@pytest.mark.parametrize("name, getter, _good, extra_bad", CASES_6723)
def test_override_refuses_outside_domain_6723(name, getter, _good, extra_bad):
    for bad in COMMON_BAD_6723 + tuple(extra_bad):
        with pytest.raises((TypeError, ValueError), match=name):
            getter(override=bad, repo_root=_fixture_repo_root())


@pytest.mark.parametrize("name, getter, _good, _bad", CASES_6723)
def test_no_override_keeps_standard_value_6723(name, getter, _good, _bad):
    expected = {
        getters.get_tension_weight_factor: 1.05,
        getters.get_buoyancy_tension_factor: 0.96,
        getters.get_von_mises_design_factor: 0.67,
        _angle_mean_6723: 2.0,
        _angle_max_6723: 4.0,
    }[getter]
    assert getter(repo_root=_fixture_repo_root()).value == expected


# -- #6723 S18-S20: the AMJIG criteria block is read fail-closed (synthetic values) ---


_GOOD_ROW_6723 = (
    "{category: synthetic, von_mises_design_factor: 0.5, "
    "flexjoint_angle_mean_deg: 1.25, flexjoint_angle_max_deg: 3.5}"
)


def _block_6723(row: str = _GOOD_ROW_6723) -> str:
    return (
        "```yaml\namjig_envelope_criteria_v1:\n  criteria_by_mode:\n"
        f"    drilling: {row}\n```\n"
    )


def _get_6723(tmp_path: Path, body: str):
    return getters.get_amjig_envelope_criteria("drilling", repo_root=_amjig_page(tmp_path, body))


def test_empty_list_and_text_fences_are_skipped(tmp_path):
    body = (
        "```yaml\n\n```\n\n```yaml\n# comment only\n```\n\n```yaml\n- a list\n```\n\n"
        "```yaml\namjig_envelope_criteria_v1 is named in this text\n```\n\n" + _block_6723()
    )
    assert _get_6723(tmp_path, body).von_mises_design_factor.value == 0.5


@pytest.mark.parametrize("payload", ["[1, 2]", "null", "text"])
def test_non_mapping_block_is_refused_not_skipped(tmp_path, payload):
    bad = f"```yaml\namjig_envelope_criteria_v1: {payload}\n```\n"
    with pytest.raises(CitationResolutionError, match="criteria_block_invalid"):
        _get_6723(tmp_path / "alone", bad)
    # A later good block must not be used in place of the bad one.
    with pytest.raises(CitationResolutionError, match="criteria_block_duplicate"):
        _get_6723(tmp_path / "then_good", bad + "\n" + _block_6723())


def test_repeated_block_is_refused(tmp_path):
    with pytest.raises(CitationResolutionError, match="criteria_block_duplicate"):
        _get_6723(tmp_path, _block_6723() + "\n" + _block_6723())


def test_malformed_fence_is_a_resolution_error(tmp_path):
    with pytest.raises(CitationResolutionError, match="criteria_yaml_malformed"):
        _get_6723(tmp_path, "```yaml\nkey: [unclosed\n```\n" + _block_6723())


def test_repeated_key_in_a_fence_is_refused(tmp_path):
    row = _GOOD_ROW_6723.replace("}", ", von_mises_design_factor: 0.9}")
    with pytest.raises(CitationResolutionError, match="criteria_yaml_malformed"):
        _get_6723(tmp_path, _block_6723(row))


@pytest.mark.parametrize("field, text", [
    ("von_mises_design_factor", ".nan"),
    ("von_mises_design_factor", ".inf"),
    ("von_mises_design_factor", "'0.5'"),
    ("von_mises_design_factor", "'0,5'"),
    ("von_mises_design_factor", "true"),
    ("von_mises_design_factor", "null"),
    ("von_mises_design_factor", "[0.5]"),
    ("von_mises_design_factor", "0"),
    ("von_mises_design_factor", "1.5"),
    ("flexjoint_angle_mean_deg", "-1.0"),
    ("flexjoint_angle_max_deg", "91"),
    ("flexjoint_angle_max_deg", "1_000"),
    ("flexjoint_angle_max_deg", "2001-01-01"),
])
def test_criteria_value_outside_its_domain_is_refused(tmp_path, field, text):
    row = _GOOD_ROW_6723.replace(f"{field}: ", f"{field}: {text}, _old_{field}: ")
    with pytest.raises(CitationResolutionError, match=f"value_invalid:drilling:{field}"):
        _get_6723(tmp_path, _block_6723(row))


@pytest.mark.parametrize("field", sorted(getters._AMJIG_FIELD_RANGES))
@pytest.mark.parametrize("text", [
    "1:30", "1:00", "010", "0x1", "0b1", "4_5", "!!int 0x1", "00.5", "+.inf",
])
def test_yaml_1_1_number_forms_are_refused(tmp_path, field, text):
    """#6931 second read, point 3: ``1:30`` was read as 90, ``010`` as 8."""
    row = _GOOD_ROW_6723.replace(f"{field}: ", f"{field}: {text}, _old_{field}: ")
    with pytest.raises(CitationResolutionError, match=f"value_invalid:drilling:{field}"):
        _get_6723(tmp_path, _block_6723(row))
    block = (
        "```yaml\namjig_envelope_criteria_v1:\n  criteria_by_mode:\n    drilling:\n"
        "      category: synthetic\n      von_mises_design_factor: 0.5\n"
        "      flexjoint_angle_mean_deg: 1.25\n      flexjoint_angle_max_deg: 3.5\n```\n"
    ).replace(f"{field}: ", f"{field}: {text}\n      _old_{field}: ")
    with pytest.raises(CitationResolutionError, match=f"value_invalid:drilling:{field}"):
        _get_6723(tmp_path / "block_style", block)


@pytest.mark.parametrize("text, value", [
    ("0.5", 0.5), ("+0.5", 0.5), (".5", 0.5), ("1.", 1.0), ("5.0e-1", 0.5),
    ("1", 1.0), ("!!float '0.5'", 0.5),
])
def test_plain_decimal_design_factor_forms_are_read(tmp_path, text, value):
    row = _GOOD_ROW_6723.replace("von_mises_design_factor: 0.5", f"von_mises_design_factor: {text}")
    got = _get_6723(tmp_path, _block_6723(row)).von_mises_design_factor.value
    assert got == value and type(got) is float


def test_whole_number_and_bound_values_are_accepted(tmp_path):
    row = _GOOD_ROW_6723.replace("0.5", "1").replace("3.5", "90")
    criteria = _get_6723(tmp_path, _block_6723(row))
    assert criteria.von_mises_design_factor.value == 1.0
    assert type(criteria.von_mises_design_factor.value) is float
    assert criteria.flexjoint_angle_max_deg.value == 90.0


@pytest.mark.parametrize("category", [None, "''", "'  '", "1", "true", "[a]"])
def test_missing_or_non_text_category_is_refused(tmp_path, category):
    if category is None:
        row = _GOOD_ROW_6723.replace("category: synthetic, ", "")
    else:
        row = _GOOD_ROW_6723.replace("synthetic", category)
    with pytest.raises(CitationResolutionError, match="category_invalid:drilling"):
        _get_6723(tmp_path, _block_6723(row))


def test_scf_override_identifies_method_and_default():
    cv = getters.get_riser_scf(override=1.5, repo_root=_fixture_repo_root())
    assert cv.value == 1.5
    assert "module default 1.0" in cv.citation.note
    assert "Methodology source" in cv.citation.note
    assert "standard value" not in cv.citation.note
