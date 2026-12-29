"""#1283: drilling-riser operability EXACT node-cache atlas + screening consumer.

Offline — the committed atlas is built from the open analytical operating envelope
(compute_operating_envelope, dynamic=False) with public standard-factor criteria;
NO wiki. Verifies node-exactness, deterministic rebuild, out-of-range + boundary
escalation, the all-NaN-node guard, and the screening consumer.
"""
from __future__ import annotations

import hashlib
import json
import platform
from functools import cache
from unittest import mock

import numpy as np
import pandas as pd
import pytest

from digitalmodel.drilling_riser import operability_atlas as oa
from digitalmodel.drilling_riser import operability_screening as screening
from digitalmodel.drilling_riser.operability_screening import (
    ESCALATE,
    INOPERABLE,
    OPERABLE,
    screen_operability,
)
from digitalmodel.parametric.atlas import Atlas

_ATLAS_ROOT = oa.REPO_ROOT / "atlases"


def _atlas() -> Atlas:
    return Atlas.load(_ATLAS_ROOT, oa.BASENAME)


# -- node exactness ------------------------------------------------------------


def test_committed_atlas_nodes_are_exact():
    """Every stored grid node equals the exact governing utilisation (the cache is
    exact, not a fitted approximation of the nodes)."""
    cfg = oa.load_config()
    atlas = _atlas()
    # sample a spread of nodes across configs/axes
    sample = atlas.grid.iloc[:: max(1, len(atlas.grid) // 25)]
    for _, row in sample.iterrows():
        point = {"config": row["config"], "offset_pct": row["offset_pct"],
                 "current_speed_mps": row["current_speed_mps"]}
        exact = oa.governing_utilisation(point, cfg=cfg)
        assert row[oa.RESPONSE] == pytest.approx(exact, abs=1e-9)


def test_reviewed_parquet_payloads():
    """Both published versions carry the same grid under distinct source IDs."""
    from pyarrow.parquet import ParquetFile

    baseline = (oa.REPO_ROOT / ".legal-uninspectable-baseline.txt").read_text().splitlines()
    expected = oa.build_atlas().grid
    digest = "233b6aa01905e686f291559e2d2d0bbd7cad5f2c8dc680c2a64daca68bfe59a1"
    for version in ("4618396bf6d1", "facfc61a100b"):
        path = _ATLAS_ROOT / oa.BASENAME / version / "grid.parquet"
        assert hashlib.sha256(path.read_bytes()).hexdigest() == digest
        assert f"{digest}  {path.relative_to(oa.REPO_ROOT).as_posix()}" in baseline
        with ParquetFile(path) as parquet:
            meta = parquet.metadata
            assert (meta.num_row_groups, meta.num_rows, meta.num_columns) == (1, 594, 4)
            assert set(meta.metadata) == {b"ARROW:schema", b"pandas"}
            assert meta.created_by == "parquet-cpp-arrow version 14.0.1"
            pandas = json.loads(meta.metadata[b"pandas"])
            assert pandas["creator"] == {"library": "pyarrow", "version": "14.0.1"}
            assert pandas["pandas_version"] == "2.3.3"
            assert pandas["index_columns"] == []
            assert [c["field_name"] for c in pandas["columns"]] == list(expected.columns)
            assert [c["numpy_type"] for c in pandas["columns"]] == ["object"] + ["float64"] * 3
            grid = parquet.read(use_threads=False).to_pandas(use_threads=False)
        pd.testing.assert_frame_equal(grid, expected, check_exact=False, rtol=1e-12, atol=0)


def test_predict_returns_stored_value_at_a_node():
    atlas = _atlas()
    row = atlas.grid.iloc[len(atlas.grid) // 3]
    p = atlas.predict({"config": row["config"], "offset_pct": row["offset_pct"],
                       "current_speed_mps": row["current_speed_mps"]})
    assert p.in_range
    assert p.value == pytest.approx(row[oa.RESPONSE], abs=1e-9)


def test_governing_utilisation_matches_direct_envelope_call():
    """The response == nanmax over the mode's active-limit utilisation from a
    direct compute_operating_envelope call (capped at the ceiling)."""
    from digitalmodel.drilling_riser.envelope import (
        EnvelopeCriteria, OperatingMode, RigEnvelopeLimits, RiserSection, SeaState,
        compute_operating_envelope,
    )
    cfg = oa.load_config()
    st = cfg["stackups"]["rsu_a"]
    crit = cfg["criteria"]
    res = compute_operating_envelope(
        section=RiserSection(st["outer_diameter_m"], st["wall_thickness_m"]),
        water_depth_m=st["water_depth_m"], length_m=st["length_m"], tension_n=st["tension_n"],
        criteria=EnvelopeCriteria(crit["flexjoint_angle_mean_deg"],
                                  crit["flexjoint_angle_max_deg"], crit["von_mises_design_factor"]),
        offsets_pct=[4.0], current_speeds_mps=[0.5], seastates=[SeaState(0.0, 1.0)],
        rig_limits=RigEnvelopeLimits(tj_stroke_m=st["tj_stroke_m"]),
        mode=OperatingMode("drilling"),
        # #4860: lower flex-joint tension = top tension less the stack-up weight
        bottom_tension_n=st["tension_n"] - st["apparent_weight_n_per_m"] * st["length_m"],
    )
    cell = [res.per_limit_utilisation[k][0, 0, 0] for k in res.per_limit_utilisation]
    expected = min(float(np.nanmax(cell)), oa.UTILISATION_CEILING)
    got = oa.governing_utilisation(
        {"config": "rsu_a__drilling", "offset_pct": 4.0, "current_speed_mps": 0.5}, cfg=cfg)
    assert got == pytest.approx(expected, abs=1e-9)


def test_all_nan_node_is_guarded():
    """A node whose active-limit set yields all-NaN raises (never silently 0/NaN)."""
    cfg = oa.load_config()
    fake = mock.Mock()
    fake.per_limit_utilisation = {"von_mises": np.full((1, 1, 1), np.nan),
                                  "stroke": np.full((1, 1, 1), np.nan)}
    with mock.patch.object(oa, "compute_operating_envelope", return_value=fake):
        with pytest.raises(ValueError, match="all-NaN"):
            oa.governing_utilisation(
                {"config": "rsu_a__hang_off", "offset_pct": 2.0, "current_speed_mps": 0.5}, cfg=cfg)


# -- deterministic rebuild -----------------------------------------------------


def test_rebuild_is_byte_identical(tmp_path):
    atlas = oa.build_atlas()
    out = atlas.save(tmp_path)
    committed_id = (_ATLAS_ROOT / oa.BASENAME / "default.txt").read_text().strip()
    assert atlas.atlas_id == committed_id  # same content fingerprint
    committed = _ATLAS_ROOT / oa.BASENAME / committed_id
    # surrogate.json holds the axes and knots only, so it is byte-identical everywhere.
    assert (out / "surrogate.json").read_bytes() == (committed / "surrogate.json").read_bytes()
    # Every platform: the rebuilt grid reproduces every committed node value.
    pd.testing.assert_frame_equal(
        pd.read_parquet(out / "grid.parquet"), pd.read_parquet(committed / "grid.parquet"),
        check_exact=False, rtol=1e-12, atol=0.0,
    )
    # Byte identity holds on the x86-64 platform that built the committed atlas. Other
    # architectures (ARM64 CI runners, #4588) can differ in the last bit of the libm
    # results, which changes the parquet bytes but not the node values checked above.
    if platform.machine().lower() in {"x86_64", "amd64"}:
        assert (out / "grid.parquet").read_bytes() == (committed / "grid.parquet").read_bytes()
    # the recomputed fingerprint matches the committed provenance
    assert atlas.provenance["content_fingerprint"] == _atlas().provenance["content_fingerprint"]
    assert oa.content_fingerprint() == _atlas().provenance["content_fingerprint"]


# -- escalation contract -------------------------------------------------------


def test_out_of_range_escalates_never_clamps():
    # off-grid offset (beyond the max knot) -> escalate, no value
    s = screen_operability("rsu_a__drilling", 99.0, 0.5, atlas_root=_ATLAS_ROOT)
    assert s.light == ESCALATE and not s.in_range and s.governing_utilisation is None
    # unknown config -> escalate
    s2 = screen_operability("client_rig__drilling", 2.0, 0.5, atlas_root=_ATLAS_ROOT)
    assert s2.light == ESCALATE and not s2.in_range


def test_boundary_point_escalates_within_local_error_band():
    """A point whose interpolated UC band straddles 1.0 escalates (never a smooth
    interpolated operable/inoperable call)."""
    cfg = oa.load_config()
    # find an off-node point (an offset midpoint) whose true UC is nearest to 1.0
    best = None
    for off in [x + 0.5 for x in range(0, 10)]:
        for cur in [0.0, 0.125, 0.375, 0.625, 0.875, 1.125, 1.375]:  # off-node in offset, and in current where > 0
            uc = oa.governing_utilisation(
                {"config": "rsu_a__drilling", "offset_pct": off, "current_speed_mps": cur}, cfg=cfg)
            d = abs(uc - 1.0)
            if uc < oa.UTILISATION_CEILING and (best is None or d < best[0]):
                best = (d, off, cur)
    _, off, cur = best
    s = screen_operability("rsu_a__drilling", off, cur, atlas_root=_ATLAS_ROOT)
    assert s.light == ESCALATE, f"near-boundary point off={off} cur={cur} should escalate, got {s}"


def test_consumer_grades_operable_to_inoperable():
    lo = screen_operability("rsu_a__drilling", 0.0, 0.0, atlas_root=_ATLAS_ROOT)
    hi = screen_operability("rsu_a__drilling", 10.0, 2.0, atlas_root=_ATLAS_ROOT)
    assert lo.light == OPERABLE and lo.governing_utilisation < 1.0
    assert hi.light == INOPERABLE and hi.governing_utilisation > 1.0
    # provenance surfaced (standards + tier + disclaimer), never the limit values
    assert lo.provenance["atlas_id"] and lo.provenance["standards"]
    assert "solver" not in lo.provenance


def test_interpolated_verdict_is_never_operable_where_the_exact_run_fails(monkeypatch):
    """#4860: with tension varying along the riser the drilling surface is steep
    near the 1.0 verdict. On a grid four times finer than the knots, no point
    that the exact envelope fails is screened OPERABLE."""
    # The files stay fixed throughout this sweep. Load the real atlas once
    # and the configuration once per token, then evaluate every grid point.
    monkeypatch.setattr(screening, "_atlas", cache(screening._atlas))
    monkeypatch.setattr(screening, "atlas_configuration", cache(screening.atlas_configuration))
    cfg = oa.load_config()
    unsafe = []
    for token in ("rsu_a__drilling", "rsu_b__drilling"):
        for off in np.arange(0.0, 10.01, 0.25):
            for cur in np.arange(0.0, 2.001, 0.0625):
                point = {"config": token, "offset_pct": float(off), "current_speed_mps": float(cur)}
                screen = screen_operability(token, float(off), float(cur), atlas_root=_ATLAS_ROOT)
                if screen.light == OPERABLE and oa.governing_utilisation(point, cfg=cfg) > 1.0:
                    unsafe.append(point)
    assert unsafe == []


# -- fingerprint line-ending portability (#2761) -------------------------------


def _fingerprint_fixture(tmp_path: Path, newline: str) -> tuple[Path, Path]:
    """Disposable copy of every text input the fingerprint hashes, with ``newline``."""
    root = tmp_path / newline.encode().hex()
    for rel in oa.SOURCE_FILES:
        text = (oa.REPO_ROOT / rel).read_text(encoding="utf-8")
        dest = root / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_text(text, encoding="utf-8", newline=newline)
    cfg = root / "operability_configs.yml"
    cfg.write_text(oa.CONFIG_PATH.read_text(encoding="utf-8"), encoding="utf-8", newline=newline)
    return cfg, root


def test_fingerprint_is_identical_for_lf_and_crlf_copies(tmp_path):
    lf_cfg, lf_root = _fingerprint_fixture(tmp_path, "\n")
    crlf_cfg, crlf_root = _fingerprint_fixture(tmp_path, "\r\n")
    # the fixture really differs on disk for every hashed input
    assert b"\r\n" not in lf_cfg.read_bytes()
    assert b"\r\n" in crlf_cfg.read_bytes()
    for rel in oa.SOURCE_FILES:
        assert (lf_root / rel).read_bytes() != (crlf_root / rel).read_bytes()
    fp_lf = oa.content_fingerprint(lf_cfg, lf_root)
    assert fp_lf == oa.content_fingerprint(crlf_cfg, crlf_root)
    # an LF checkout reproduces the committed provenance exactly
    assert fp_lf == _atlas().provenance["content_fingerprint"]


@pytest.mark.parametrize("target", ["config", *oa.SOURCE_FILES])
def test_fingerprint_changes_when_a_hashed_input_changes(tmp_path, target):
    cfg, root = _fingerprint_fixture(tmp_path, "\r\n")
    before = oa.content_fingerprint(cfg, root)
    path = cfg if target == "config" else root / target
    path.write_bytes(path.read_bytes() + b"# changed\r\n")
    assert oa.content_fingerprint(cfg, root) != before
