"""Analytic spectra, registry selection and physical input domains."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library import analysis_setup as setup
from digitalmodel.hydrodynamics.hull_library.catalog import (
    HullCatalog,
    SeaStateDefinition,
)
from digitalmodel.hydrodynamics.hull_library.lookup import (
    HullLookup,
    HullLookupTarget,
    _displacement_ratio,
)
from digitalmodel.hydrodynamics.hull_library.panel_catalog import (
    PanelCatalogEntry,
    RaoReference,
)
from digitalmodel.hydrodynamics.hull_library.rao_database import RAODatabaseEntry
from digitalmodel.hydrodynamics.hull_library.rao_registry import RaoRegistry
from digitalmodel.hydrodynamics.models import RAOData

from .test_catalog_additional import _profile


def register(path, draft):
    amps = np.ones((2, 1, 6))
    RaoRegistry(path).register_rao(
        "BOX-50", "test", draft, [0], np.array([1.0, 2.0]), amps, np.zeros_like(amps)
    )


@pytest.mark.parametrize("limit", [0, 0.05])
def test_selected_draft_controls_applicability(tmp_path, limit):
    register(tmp_path, 2.5)
    result = setup.setup_hull_analysis(
        setup.HullAnalysisInput(50, 12, 2),
        raos_dir=tmp_path,
        max_rao_scale_deviation=limit,
    )
    assert result.rao_status == "NOT_APPLICABLE"  # abs(2/2.5 - 1) = 0.2
    assert not result.rao_available and result.rao_data is None


def test_exact_draft_first(tmp_path):
    register(tmp_path, 2)
    register(tmp_path, 2.5)
    result = setup.setup_hull_analysis(
        setup.HullAnalysisInput(50, 12, 2), raos_dir=tmp_path
    )
    assert result.rao_data["draft_m"] == 2


@pytest.mark.parametrize("draft", [True, np.bool_(True), "2"])
def test_setup_dimensions(draft):
    with pytest.raises(ValueError):
        setup.setup_hull_analysis(setup.HullAnalysisInput(50, 12, draft))


@pytest.mark.parametrize("flag", ["false", np.nan])
def test_explicit_rao_switch(flag, tmp_path):
    register(tmp_path, 2)
    with pytest.raises(ValueError):
        setup.setup_hull_analysis(
            setup.HullAnalysisInput(50, 12, 2, include_rao=flag), raos_dir=tmp_path
        )


def test_registry_string(tmp_path):
    register(tmp_path, 2)
    target = setup.HullAnalysisInput(50, 12, 2)
    assert setup.setup_hull_analysis(target, raos_dir=str(tmp_path)).rao_available
    with pytest.raises(ValueError):
        setup.setup_hull_analysis(target, raos_dir="")


def response(freq, heave=1.0, pitch=0.0, unit=None, limit=0.05):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(
        significant_height=2, peak_period=16, heading=0, spectrum_type="bretschneider"
    )
    amps = np.zeros((len(freq), 1, 6))
    amps[:, 0, 2] = heave
    amps[:, 0, 4] = pitch
    data = RAOData(np.array(freq), np.array([0.0]), amps, np.zeros_like(amps))
    if unit is not None:
        data = RAODatabaseEntry("case", {}, data, {"rotation_unit": unit}).rao_data
        return cat.compute_accelerations(
            "synthetic_box", sea, data, point=(10, 0, 0), cog=(0, 0, 0)
        )["vertical"]
    return cat.compute_motions(
        "synthetic_box", sea, data, max_uncovered_m0_fraction=limit
    ).significant_values["heave_sig"]


def test_rotational_acceleration():
    # Band-limited Bretschneider fourth moment, Hs=2 m, times 1 - dx*pitch.
    assert response([0.02, 8], pitch=0.1, unit="degrees/m") == pytest.approx(
        0.578460 * (1 - np.pi / 180), abs=2e-6
    )
    with pytest.raises(ValueError):
        response([0.02, 8], pitch=0.1, unit="turns")


@pytest.mark.parametrize("width", [0.01, 0.001])
def test_narrow_resonance(width):
    # Independent integral of piecewise-linear gain squared times dF/dw.
    from scipy.integrate import quad

    knots = [0.02, 0.39 - width, 0.39, 0.39 + width, 8]
    gains = [1, 1, 5, 1, 1]
    c = 1.25 * (2 * np.pi / 16) ** 4

    def integrand(w):
        return np.interp(w, knots, gains) ** 2 * np.exp(-c / w**4) * 4 * c / w**5

    m0 = quad(integrand, 0.02, 8, points=knots)[0] / np.exp(-c / 8**4)
    assert response(knots, gains) == pytest.approx(np.sqrt(m0), rel=1e-4)


def test_coverage_at_endpoints():
    # 1 - (F(3)-F(.32))/F(8) = 0.05908 for F(w)=exp(-1.25*(2*pi/(16*w))**4).
    with pytest.raises(ValueError, match="uncovered"):
        response([0.32, 3])
    assert response([0.32, 3], limit=0.06) == pytest.approx(
        np.sqrt(1 - 0.05908), abs=1e-5
    )


def test_invalid_coverage_limit():
    with pytest.raises(ValueError):
        response([0.7, 1], limit=5)


def test_box_displacement_limit():
    dims = tuple(map(np.int16, (300, 50, 13)))
    lookup = HullLookup()
    assert lookup.find_closest(HullLookupTarget(*dims, 150000))
    with pytest.raises(ValueError, match="199875"):
        lookup.find_closest(HullLookupTarget(*dims, 199876))


@pytest.mark.parametrize("known", [-1000, np.nan, np.inf, 0])
def test_bad_displacement_denominator(known):
    with pytest.raises(ValueError):
        _displacement_ratio(
            HullLookupTarget(50, 12, 2, 1000), {"displacement_t": known}
        )


@pytest.mark.parametrize(
    "values",
    [
        dict(length_m=np.nan),
        dict(beam_m=-5),
        dict(draft_m=True),
        dict(panel_count=-1),
        dict(vertex_count=np.bool_(True)),
    ],
)
def test_catalog_numbers(values):
    with pytest.raises(ValueError):
        PanelCatalogEntry(
            hull_id="box",
            hull_type="barge",
            name="box",
            source="test",
            panel_format="gdf",
            file_path="box.gdf",
            **values,
        )


@pytest.mark.parametrize("draft, count", [(True, 1), (2, -2), (2, True)])
def test_reference_numbers(draft, count):
    with pytest.raises(ValueError):
        RaoReference(solver="test", draft_m=draft, n_frequencies=count)


@pytest.mark.parametrize("bad", [np.nan, np.inf, -np.inf])
@pytest.mark.parametrize("unit", [None, "degrees/m"])
def test_nonfinite_rao_frequency_refused(bad, unit):
    # A NaN band edge once emptied the covered grid and returned 0 m.
    with pytest.raises(ValueError):
        response([0.02, bad, 8], unit=unit)


def test_int32_rao_frequencies_accepted():
    # Integer band [1, 8] rad/s with unit heave gives a positive response.
    assert response(np.array([1, 8], dtype=np.int32), limit=1) > 0


@pytest.mark.parametrize("unit", [None, "rad/m"])
@pytest.mark.parametrize("freq", [[0.21, 0.21, 8], [0.21, 8, 8], [0.21, 3, 3, 8]])
def test_repeated_identical_frequency_consolidated(freq, unit):
    # A repeated sample with the same transfer is the same table as [0.21, 8].
    assert response(freq, unit=unit) == pytest.approx(response([0.21, 8], unit=unit))


@pytest.mark.parametrize("unit", [None, "rad/m"])
def test_repeated_conflicting_frequency_refused(unit):
    with pytest.raises(ValueError, match="repeat"):
        response([0.21, 0.21, 8], heave=np.array([1.0, 2.0, 1.0]), unit=unit)


@pytest.mark.parametrize("via_registry", [False, True], ids=["direct", "registry"])
@pytest.mark.parametrize(
    "phase, wrapped",
    [(180, -180), (0, 360), (30, -330), (-45, 675), (30.1, -329.9), (1 / 3, 1 / 3 - 360)],
)
def test_repeated_frequency_accepts_whole_phase_turns(
    tmp_path, via_registry, phase, wrapped
):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(
        significant_height=2, peak_period=16, spectrum_type="bretschneider"
    )
    amps = np.zeros((4, 1, 6), dtype=np.int32)
    amps[:, 0, 2] = 1
    phases = np.zeros_like(amps, dtype=float)
    phases[:, 0, 2] = [phase, phase, wrapped, phase]
    frequencies = np.array([0.02, 1, 1, 8])
    directions = np.array([0])
    if via_registry:
        registry = RaoRegistry(tmp_path)
        ref = registry.register_rao(
            "synthetic_box", "test", 2, [0], frequencies, amps, phases
        )
        stored = registry.load_rao_data(ref)
        frequencies = np.array(stored["frequencies_rad_s"])
        directions = np.array(stored["headings_deg"])
        amps = np.array(stored["amplitudes"])
        phases = np.array(stored["phases_deg"])
    data = RAOData(frequencies, directions, amps, phases)
    args = ("synthetic_box", sea, data, (0, 0, 0), (0, 0, 0))

    # Unit heave, Hs/2 = 1 m. Integrating w^4 dF / integral(dF) over
    # [0.02, 8] for F = exp(-1.25*(2*pi/(16*w))**4) gives a_sig squared.
    vertical = cat.compute_accelerations(*args)["vertical"]
    assert vertical == pytest.approx(0.578460126, abs=1e-9)
    assert data.phases[2, 0, 2] == wrapped
    phases[1:3, 0, 2] = [wrapped, phase]
    assert cat.compute_accelerations(*args)["vertical"] == vertical
    phases[1, 0, 2] = phase
    assert cat.compute_accelerations(*args)["vertical"] == vertical
    phases[2, 0, 2] = wrapped + 1e-9
    with pytest.raises(ValueError, match="repeat"):
        cat.compute_accelerations(*args)

    # A varying column still needs the repeated pair checked at its own
    # frequency. Even a small transfer must not hide a real phase difference.
    phases[0, 0, 2] = 90
    phases[2, 0, 2] = phase
    data.amplitudes = amps * 1e-12
    reference = cat.compute_accelerations(*args)["vertical"]
    phases[2, 0, 2] = wrapped
    assert cat.compute_accelerations(*args)["vertical"] == reference
    phases[2, 0, 2] = wrapped + 1e-9
    with pytest.raises(ValueError, match="repeat"):
        cat.compute_accelerations(*args)


def test_repeated_frequency_rejects_distinct_phases_at_large_turn_counts():
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=2, peak_period=16)
    amps = np.ones((3, 1, 6))
    phases = np.zeros_like(amps)
    # Subtracting one degree from this exact multiple of 360 loses the degree.
    phases[:, 0, 2] = [360 * 2.0**60, 1, 0]
    data = RAOData(np.array([0.02, 0.02, 8]), np.array([0]), amps, phases)
    with pytest.raises(ValueError, match="repeat"):
        cat.compute_accelerations("synthetic_box", sea, data, (0, 0, 0), (0, 0, 0))


@pytest.mark.parametrize("field", ["amplitudes", "phases"])
def test_acceleration_refuses_missing_heading_column(field):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=2, peak_period=16)
    amps = np.ones((2, 2, 6))
    data = RAOData(np.array([0.02, 8]), np.array([0, 90]), amps, np.zeros_like(amps))
    getattr(data, field)[:, 1, 2] = np.nan
    with pytest.raises(ValueError, match=field):
        cat.compute_accelerations("synthetic_box", sea, data, (0, 0, 0), (0, 0, 0))


@pytest.mark.parametrize("field", ["significant_height", "peak_period", "heading", "gamma"])
def test_sea_state_checks_numeric_fields_before_coercion(field):
    inputs = dict(significant_height=2, peak_period=16)
    for bad in (
        True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"), 1j, "bad", "1",
    ):
        inputs[field] = bad
        with pytest.raises((ValueError, TypeError), match=field):
            SeaStateDefinition(**inputs)
    inputs[field] = np.int32(2)
    assert getattr(SeaStateDefinition(**inputs), field) == 2


@pytest.mark.parametrize("unit, expected", [(None, 0.945186), ("rad/m", 0.427690)])
def test_response_preserves_frequency_transfer_pairs(unit, expected):
    # Integrate (1 - 0.9*(w-.02)/7.98)^2 against the normalized Bretschneider
    # density as in test_narrow_resonance, with w^4 for acceleration.
    ascending = response([0.02, 8], heave=[1, 0.1], unit=unit)
    assert ascending == pytest.approx(expected, abs=5e-7)
    assert response([8, 0.02], heave=[0.1, 1], unit=unit) == ascending


@pytest.mark.parametrize("unit", [None, "rad/m"])
def test_response_preserves_shuffled_resonance(unit):
    freq = np.array([0.02, 0.38, 0.39, 0.4, 8])
    gain = np.array([1, 1, 5, 1, 1], dtype=np.int32)
    order = [3, 0, 4, 2, 1]
    assert response(freq[order], gain[order], unit=unit) == response(freq, gain, unit=unit)


@pytest.mark.parametrize("index", range(3))
def test_interpolation_refuses_invalid_column(index):
    for bad in (
        np.ma.masked_all(2), [np.nan, np.nan], [None, None], [True, 1],
        [np.bool_(False), 1], [np.timedelta64(1, "s"), 1],
        [np.datetime64("2026-01-01"), 1], [1j, 1], ["bad", 1], ["1", 1],
    ):
        columns = [[8, 1], [2, 3], [1, 8]]
        columns[index] = bad
        with pytest.raises(ValueError):
            HullCatalog._interpolate_rao(*columns)


@pytest.mark.parametrize(
    "field", ["amplitudes", "phases", "directions", "point", "cog", "heading_tolerance_deg"]
)
def test_acceleration_refuses_boolean_inputs(field):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=2, peak_period=16)
    amps = np.ones((2, 1, 6))
    data = RAOData(np.array([8, 0.02]), np.array([0]), amps, np.zeros_like(amps))
    kwargs = dict(point=(0, 0, 0), cog=(0, 0, 0))
    if field in kwargs:
        kwargs[field] = (False, 0, 0)
    elif field == "heading_tolerance_deg":
        kwargs[field] = True
    else:
        setattr(data, field, np.zeros_like(getattr(data, field), dtype=bool))
    with pytest.raises((ValueError, TypeError), match=field):
        cat.compute_accelerations("synthetic_box", sea, data, **kwargs)
