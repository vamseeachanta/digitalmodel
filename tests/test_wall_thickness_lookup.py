# ABOUTME: TDD tests for the 50x50 M-T allowable lookup table generator
# ABOUTME: Validates grid shape, columns, value ranges, CSV output

import os
import tempfile

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
)
from digitalmodel.structural.analysis.wall_thickness_codes import CODE_REGISTRY
from digitalmodel.structural.analysis.wall_thickness_lookup import (
    LookupConfig,
    MTLookupGenerator,
)


def make_config(**overrides):
    defaults = dict(
        geometry=PipeGeometry(outer_diameter=0.27305, wall_thickness=0.0214, corrosion_allowance=0.001),
        material=PipeMaterial(grade="X65", smys=448e6, smts=531e6),
        internal_pressure=20e6,
        external_pressure=5e6,
        safety_class=SafetyClass.MEDIUM,
        codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111],
        n_moment_steps=10,
        n_tension_steps=10,
    )
    defaults.update(overrides)
    return LookupConfig(**defaults)


class TestLookupConfig:
    def test_config_default_codes_includes_all_registered(self):
        cfg = LookupConfig(
            geometry=PipeGeometry(outer_diameter=0.27305, wall_thickness=0.0214),
            material=PipeMaterial(grade="X65", smys=448e6, smts=531e6),
        )
        assert len(cfg.codes) >= 5  # DNV, API, PD, ASME, ISO

    def test_config_default_grid_size_50(self):
        cfg = LookupConfig(
            geometry=PipeGeometry(outer_diameter=0.27305, wall_thickness=0.0214),
            material=PipeMaterial(grade="X65", smys=448e6, smts=531e6),
        )
        assert cfg.n_moment_steps == 50
        assert cfg.n_tension_steps == 50


class TestMTLookupGenerator:
    def test_generate_returns_dataframe(self):
        config = make_config()
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert isinstance(df, pd.DataFrame)
        assert not df.empty

    def test_generate_correct_row_count(self):
        """Grid 10x10 = 100 rows."""
        config = make_config(n_moment_steps=10, n_tension_steps=10)
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert len(df) == 100

    def test_generate_correct_row_count_50x50(self):
        """Grid 50x50 = 2500 rows. Using small grid for speed."""
        config = make_config(n_moment_steps=5, n_tension_steps=5)
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert len(df) == 25

    def test_generate_has_moment_and_tension_columns(self):
        config = make_config()
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert "moment_kNm" in df.columns
        assert "tension_kN" in df.columns

    def test_generate_has_util_columns_per_code(self):
        config = make_config(codes=[DesignCode.DNV_ST_F101, DesignCode.API_RP_1111])
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert "util_DNV_ST_F101" in df.columns
        assert "util_API_RP_1111" in df.columns
        assert "allowable_DNV_ST_F101" in df.columns
        assert "allowable_API_RP_1111" in df.columns

    def test_generate_has_util_columns_for_new_codes(self):
        config = make_config(codes=[DesignCode.PD_8010_2, DesignCode.ASME_B31_8, DesignCode.ISO_13623])
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert "util_PD_8010_2" in df.columns
        assert "util_ASME_B31_8" in df.columns
        assert "util_ISO_13623" in df.columns

    def test_generate_utilisations_non_negative(self):
        config = make_config()
        gen = MTLookupGenerator(config)
        df = gen.generate()
        util_cols = [c for c in df.columns if c.startswith("util_")]
        loaded = (df["moment_kNm"] != 0) | (df["tension_kN"] != 0)
        for col in util_cols:
            evaluated = df[col].notna()
            assert (df.loc[evaluated, col] >= 0).all(), f"Negative utilisation in {col}"
            # NaN marks an unevaluated (M, T) point only, never a pressure-only one.
            assert loaded[~evaluated].all(), f"Unevaluated origin in {col}"

    def test_generate_zero_moment_zero_tension_row_exists(self):
        config = make_config(n_moment_steps=10, n_tension_steps=10)
        gen = MTLookupGenerator(config)
        df = gen.generate()
        # First row should be (0, 0)
        assert df.iloc[0]["moment_kNm"] == pytest.approx(0.0)
        assert df.iloc[0]["tension_kN"] == pytest.approx(0.0)

    def test_generate_moment_range_starts_at_zero(self):
        config = make_config()
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert df["moment_kNm"].min() == pytest.approx(0.0)

    def test_generate_tension_range_starts_at_zero(self):
        config = make_config()
        gen = MTLookupGenerator(config)
        df = gen.generate()
        assert df["tension_kN"].min() == pytest.approx(0.0)

    def test_generate_at_capacity_utilisation_above_one(self):
        """At max moment AND max tension, utilisation should be > 1."""
        config = make_config(n_moment_steps=10, n_tension_steps=10)
        gen = MTLookupGenerator(config)
        df = gen.generate()
        # Last row = max moment + max tension
        last_row = df.iloc[-1]
        util_cols = [c for c in df.columns if c.startswith("util_")]
        assert util_cols
        # F101: M equals the largest code M_p, at least F101's own M_p, so the
        # moment term alone is >= (gamma_SC x gamma_m)^2 = (1.138 x 1.15)^2
        # and utilisation exceeds 1.3087 (#4277 item 15).
        assert last_row["util_DNV_ST_F101"] > 1.138 * 1.15
        assert not last_row["allowable_DNV_ST_F101"]
        # API RP 1111 evaluates pressure only: the point is unevaluated.
        assert pd.isna(last_row["util_API_RP_1111"])
        assert not last_row["allowable_API_RP_1111"]

    def test_grid_ends_at_the_largest_plastic_capacity(self):
        """The columns were only checked for existence and a zero minimum.

        X65, SMYS 448 MPa, D = 273.05 mm, t = 21.4 mm (nominal), D_i = 230.25 mm.
        Plastic moment of a tube: M_p = SMYS (D^3 - D_i^3) / 6 = 608.599 kN m.
        Plastic tension: S_p = SMYS pi (D^2 - D_i^2) / 4 = 7579.47 kN. These are
        the API RP 1111 values. The DNV-ST-F101 strategy uses the corroded wall
        t2 = 21.4 - 1 = 20.4 mm, alpha_fab = 1 (seamless) and the thin-wall forms
        M_p = SMYS (D - t2)^2 t2 = 448 x 252.65^2 x 20.4 / 1e6 = 583.374 kN m and
        S_p = SMYS pi (D - t2) t2 = 7254.00 kN, both smaller, so the grid ends at
        the API values. (The exact tube formula on t2 would give 584.641 kN m.)
        """
        cfg = make_config(n_moment_steps=10, n_tension_steps=10)
        dnv = CODE_REGISTRY[DesignCode.DNV_ST_F101]()
        assert dnv.compute_plastic_moment(cfg.geometry, cfg.material) / 1e3 == pytest.approx(
            448 * (273.05 - 20.4) ** 2 * 20.4 / 1e6, rel=1e-12
        )
        assert dnv.compute_plastic_moment(cfg.geometry, cfg.material) / 1e3 == pytest.approx(583.374, rel=1e-6)
        assert dnv.compute_plastic_tension(cfg.geometry, cfg.material) / 1e3 == pytest.approx(7254.00, rel=1e-6)
        df = MTLookupGenerator(cfg).generate()
        D, t, smys = 0.27305, 0.0214, 448e6
        Di = D - 2 * t
        m_p = smys * (D**3 - Di**3) / 6 / 1e3
        s_p = smys * 3.141592653589793 / 4 * (D**2 - Di**2) / 1e3
        assert m_p == pytest.approx(608.599, rel=1e-6)
        assert s_p == pytest.approx(7579.47, rel=1e-6)
        # Ten points span nine equal intervals. A maximum alone skips NaNs.
        points = df.sort_values(["moment_kNm", "tension_kN"])
        assert points["moment_kNm"].tolist() == pytest.approx(
            [i * m_p / 9 for i in range(10) for _ in range(10)], rel=1e-9
        )
        assert points["tension_kN"].tolist() == pytest.approx(
            [j * s_p / 9 for j in range(10)] * 10, rel=1e-9
        )

    def test_generate_allowable_is_boolean(self):
        config = make_config()
        gen = MTLookupGenerator(config)
        df = gen.generate()
        allow_cols = [c for c in df.columns if c.startswith("allowable_")]
        for col in allow_cols:
            assert df[col].dtype == bool or set(df[col].unique()).issubset({True, False})


class TestMTLookupCSV:
    def test_to_csv_creates_file(self):
        config = make_config(n_moment_steps=5, n_tension_steps=5)
        gen = MTLookupGenerator(config)
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "lookup.csv")
            result_path = gen.to_csv(path)
            assert os.path.isfile(result_path)

    def test_to_csv_parseable(self):
        config = make_config(n_moment_steps=5, n_tension_steps=5)
        gen = MTLookupGenerator(config)
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "lookup.csv")
            gen.to_csv(path)
            df = pd.read_csv(path)
            assert len(df) == 25
            assert "moment_kNm" in df.columns

    def test_to_csv_correct_headers(self):
        config = make_config(
            n_moment_steps=5, n_tension_steps=5,
            codes=[DesignCode.DNV_ST_F101],
        )
        gen = MTLookupGenerator(config)
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "lookup.csv")
            gen.to_csv(path)
            df = pd.read_csv(path)
            expected_cols = {"moment_kNm", "tension_kN", "util_DNV_ST_F101", "allowable_DNV_ST_F101"}
            assert expected_cols.issubset(set(df.columns))

    def test_to_csv_creates_parent_dirs(self):
        config = make_config(n_moment_steps=3, n_tension_steps=3)
        gen = MTLookupGenerator(config)
        with tempfile.TemporaryDirectory() as tmpdir:
            path = os.path.join(tmpdir, "sub", "dir", "lookup.csv")
            gen.to_csv(path)
            assert os.path.isfile(path)


def test_unsigned_external_overpressure_at_origin():
    config = make_config(
        geometry=PipeGeometry(0.4, 0.02), material=PipeMaterial("synthetic", 400e6, 500e6),
        codes=[DesignCode.ASME_B31_8], internal_pressure=np.uint32(0),
        external_pressure=np.uint32(1_000_000), n_moment_steps=2, n_tension_steps=2,
    )
    origin = MTLookupGenerator(config).generate().iloc[0]
    # Hand check in MPa. Propagation governs under external pressure.
    assert origin.util_ASME_B31_8 == pytest.approx(1 / (0.8 * 24 * 400 * 0.05**2.4))
    assert origin.allowable_ASME_B31_8


def test_mixed_code_list_cannot_omit_failing_burst():
    config = make_config(
        geometry=PipeGeometry(0.4, 0.02), material=PipeMaterial("synthetic", 400e6, 500e6),
        codes=[DesignCode.DNV_ST_F101, DesignCode.ASME_B31_8],
        internal_pressure=30e6, external_pressure=0, n_moment_steps=2, n_tension_steps=2,
    )
    origin = MTLookupGenerator(config).generate().iloc[0]
    assert origin.allowable_DNV_ST_F101
    assert origin.util_ASME_B31_8 == pytest.approx(30 / (2 * 400 * 0.02 * 0.72 / 0.4))
    assert not origin.allowable_ASME_B31_8
    config.codes[1] = "ASME-B31.8"
    with pytest.raises(ValueError, match="codes"):
        MTLookupGenerator(config).generate()


@pytest.mark.parametrize("name, value", [
    ("codes", []), ("codes", None), ("safety_class", "high"),
    ("geometry", None), ("material", None),
    ("n_moment_steps", True), ("n_tension_steps", np.bool_(True)),
    ("n_moment_steps", 0), ("n_tension_steps", "2"), ("n_tension_steps", float("nan")),
])
def test_lookup_refuses_invalid_inputs(name, value):
    with pytest.raises(ValueError, match=name):
        MTLookupGenerator(make_config(**{name: value})).generate()


def test_lookup_rechecks_changed_allowance():
    config = make_config(geometry=PipeGeometry(0.4, 0.02), material=PipeMaterial("synthetic", 400e6, 500e6),
                         internal_pressure=30e6, external_pressure=0, codes=[DesignCode.ASME_B31_8],
                         n_moment_steps=2, n_tension_steps=2)
    lookup = MTLookupGenerator(config)
    # 30 / (2 * 400 * 20 * 0.72 / 400) > 1. Negative loss would add 1 mm and pass.
    assert lookup.generate().iloc[0].util_ASME_B31_8 == pytest.approx(30 / 28.8)
    config.geometry.corrosion_allowance = -0.001
    with pytest.raises(ValueError, match="Corrosion allowance"):
        lookup.generate()


@pytest.mark.parametrize("pressure", [12, 28_800_010])
def test_csv_preserves_burst_ratio_at_zero_and_unity(tmp_path, pressure):
    config = make_config(geometry=PipeGeometry(0.4, 0.02), material=PipeMaterial("synthetic", 400e6, 500e6),
                         internal_pressure=pressure, external_pressure=0, codes=[DesignCode.ASME_B31_8],
                         n_moment_steps=2, n_tension_steps=2)
    path = MTLookupGenerator(config).to_csv(str(tmp_path / "grid.csv"))
    origin = pd.read_csv(path).iloc[0]
    # Barlow pressure in Pa, 2 S t F / D.
    assert origin.util_ASME_B31_8 == pytest.approx(pressure / 28.8e6, rel=1e-12, abs=0)
    assert origin.allowable_ASME_B31_8 == (pressure <= 28.8e6)
