# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Spectral integration and independent panel-solver convergence."""
import math
import warnings

import numpy as np
import pytest

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def test_response_uses_the_boundary_element_phasor_convention():
    pytest.importorskip("capytaine")  # fowt extra; its domain gate installs it
    import xarray as xr
    from capytaine.post_pro.impedance import rao_transfer_function
    from digitalmodel.marine_ops.fowt_quasi_static.hydrodynamics import DOFS
    from digitalmodel.marine_ops.fowt_quasi_static.response import response_operators
    omega = np.array([0.8])
    mass = np.eye(6)
    stiffness = np.diag(np.arange(2., 8.))
    stiffness[0, 2] = stiffness[2, 0] = 0.2
    damping = np.eye(6)[None]*0.4
    excitation = np.tile(np.arange(1., 7.)+1j*np.arange(6.), (1, 3, 1))
    modes = {"influenced_dof": DOFS, "radiating_dof": DOFS}
    dimensions = ("influenced_dof", "radiating_dof")
    dataset = xr.Dataset({
        "inertia_matrix": (dimensions, mass),
        "hydrostatic_stiffness": (dimensions, stiffness),
        "added_mass": (("omega", *dimensions), np.zeros((1, 6, 6))),
        "radiation_damping": (("omega", *dimensions), damping),
    }, coords={"omega": omega, **modes})
    transfer = rao_transfer_function(dataset).transpose("omega", *dimensions).values
    expected = np.linalg.solve(transfer[0], excitation[0].T).T
    actual = response_operators(omega, np.zeros((1, 6, 6)), damping,
                                excitation, mass, stiffness, 0.)
    np.testing.assert_allclose(actual[0], expected, rtol=1e-12, atol=1e-12)


def test_gamma_one_spectral_moments_match_closed_form():
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum, wave_statistics
    omega = np.geomspace(0.0001, 1000, 100000)
    hs, tp = 2.0, 8.0
    density = spectrum(omega, hs, tp, 1.0)
    m0 = _trapezoid(density, omega)
    m2 = _trapezoid(omega**2*density, omega)
    wp = 2*math.pi/tp
    assert m0 == pytest.approx(hs**2/16, rel=0.001)
    assert m2 == pytest.approx(hs**2/16*math.sqrt(1.25*math.pi)*wp**2, rel=0.001)
    result = wave_statistics(omega, np.ones(len(omega)), density, 10800)
    assert result["significant"] == pytest.approx(hs/2, rel=0.001)
    expected = math.sqrt(2*m0*math.log(10800/(2*math.pi*math.sqrt(m0/m2))))
    assert result["maximum"] == pytest.approx(expected, rel=0.001)


NAN = float("nan")


@pytest.mark.parametrize("hs, tp, gamma", [
    (NAN, 8.0, 3.3), (2.0, NAN, 3.3), (2.0, 8.0, NAN),
    (math.inf, 8.0, 3.3), (2.0, math.inf, 3.3), (2.0, 8.0, math.inf),
    (-1.0, 8.0, 3.3), (2.0, 0.0, 3.3), (2.0, 8.0, 0.5),
])
def test_spectrum_refuses_non_finite_or_invalid_sea_state(hs, tp, gamma):
    """Issue 3318 code review: NaN failed every comparison and gave a NaN spectrum."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum
    with pytest.raises(ValueError, match="gamma >= 1"):
        spectrum(np.array([0.5, 1.0]), hs, tp, gamma)


@pytest.mark.parametrize("omega", [[NAN, 1.0], [0.5, math.inf], [0.0, 1.0]])
def test_spectrum_refuses_non_finite_or_non_positive_frequency(omega):
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum
    with pytest.raises(ValueError, match="Positive frequencies"):
        spectrum(np.array(omega), 2.0, 8.0, 3.3)


def _statistics_inputs():
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum
    omega = np.linspace(0.1, 2.0, 50)
    return omega, np.ones(len(omega)), spectrum(omega, 2.0, 8.0, 3.3)


@pytest.mark.parametrize("duration", [NAN, math.inf, 0.0, -10800.0])
def test_wave_statistics_refuses_invalid_duration(duration):
    """A NaN duration previously returned a NaN most probable maximum."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega, rao, density = _statistics_inputs()
    with pytest.raises(ValueError, match="Duration"):
        wave_statistics(omega, rao, density, duration)


@pytest.mark.parametrize("field", ["omega", "rao", "density", "negative_density"])
def test_wave_statistics_refuses_non_finite_or_negative_inputs(field):
    """NaN RAO or density previously returned NaN statistics without error."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega, rao, density = _statistics_inputs()
    if field == "omega":
        omega = omega.copy()
        omega[3] = NAN
    elif field == "rao":
        rao = rao.astype(complex)
        rao[3] = complex(NAN, 0.0)
    elif field == "density":
        density = density.copy()
        density[3] = NAN
    else:
        density = -density
    with pytest.raises(ValueError, match="must be finite"):
        wave_statistics(omega, rao, density, 10800.0)


def test_wave_statistics_zero_response_is_still_zero():
    """A zero RAO is a genuine zero response, not an invalid input."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega, rao, density = _statistics_inputs()
    result = wave_statistics(omega, 0*rao, density, 10800.0)
    assert result["maximum"] == 0.0 and result["m0"] == 0.0


def test_single_cylinder_heave_added_mass_mesh_convergence():
    pytest.importorskip("capytaine")  # fowt extra; its domain gate installs it
    from digitalmodel.marine_ops.fowt_quasi_static.hydrodynamics import cylinder_added_mass
    coarse = cylinder_added_mass(32)
    fine = cylinder_added_mass(48)
    assert coarse == pytest.approx(fine, rel=0.02)


def test_low_frequency_finite_depth_radiation_is_computed():
    pytest.importorskip("capytaine")  # fowt extra; its domain gate installs it
    import capytaine as cpt
    from digitalmodel.marine_ops.fowt_quasi_static.hydrodynamics import low_frequency_solver
    mesh = cpt.mesh_vertical_cylinder(radius=5, length=21, center=(0, 0, -9.5),
                                      resolution=(2, 16, 6)).immersed_part()
    body = cpt.FloatingBody(mesh=mesh, dofs=cpt.rigid_body_dofs(rotation_center=(0, 0, 0)))
    problem = cpt.RadiationProblem(body=body, radiating_dof="Surge", omega=0.02,
                                   water_depth=200, rho=1025, g=9.81)
    result = low_frequency_solver().solve(problem)
    assert np.isfinite(result.added_mass["Surge"])
    assert result.added_mass["Surge"] > 0


def test_natural_periods_retain_rigid_body_coupling():
    from digitalmodel.marine_ops.fowt_quasi_static.response import natural_periods
    omega = np.geomspace(0.1, 10, 100)
    mass = np.eye(6)
    stiffness = np.diag([4., 16., 9., 25., 36., 49.])
    stiffness[0, 2] = stiffness[2, 0] = 1.0
    added = np.zeros((len(omega), 6, 6))
    expected = 2*np.pi/np.sqrt([(13-math.sqrt(29))/2, 16,
                                (13+math.sqrt(29))/2, 25, 36, 49])
    np.testing.assert_allclose(natural_periods(omega, added, mass, stiffness), expected, rtol=1e-8)


@pytest.mark.parametrize("omega, density", [
    ([0.0, 1.0], [1.0, 0.0]),   # m0 = (1+0)/2 = 0.5 but m2 = 0: read as a zero response
    ([-1.0, 1.0], [1.0, 1.0]),  # m0 = m2 = 2 from a negative frequency
    ([1.0, 2.0, 1.0], [1.0, 1.0, 1.0]),  # +1 then -1 cancels to m0 = 0
    ([1.0, 1.0], [1.0, 1.0]),   # zero-width grid integrates to zero
    ([1.0], [1.0]),             # one frequency integrates to zero
])
def test_wave_statistics_refuses_invalid_frequency_grid(omega, density):
    """Second read, point 1: a nonpositive or backtracking grid gave false results."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    with pytest.raises(ValueError, match="increasing positive frequencies"):
        wave_statistics(np.array(omega), np.ones(len(omega)), np.array(density), 10800.0)


@pytest.mark.parametrize("field", ["omega", "density"])
def test_wave_statistics_refuses_complex_frequency_or_density(field):
    """Second read, point 2: the float cast dropped an imaginary NaN silently."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega, density = np.array([0.5, 1.0]), np.ones(2)
    if field == "omega":
        omega = np.array([0.5, complex(1.0, NAN)])
    else:
        density = np.array([1.0, complex(1.0, NAN)])
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # a ComplexWarning means the cast ran first
        with pytest.raises(ValueError, match="real"):
            wave_statistics(omega, np.ones(2), density, 10800.0)


def test_spectrum_refuses_complex_frequency():
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(ValueError, match="real"):
            spectrum(np.array([0.5, complex(1.0, NAN)]), 2.0, 8.0, 3.3)


def test_wave_statistics_accepts_finite_complex_rao():
    """Complex RAOs are the normal input; only their magnitude enters the moments."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega = np.array([0.5, 1.0])
    rao = np.array([complex(0.6, 0.8), complex(0.0, 1.0)])  # |rao| = 1 at both
    result = wave_statistics(omega, rao, np.ones(2), 10800.0)
    # One trapezoid of width 0.5: m0 = 0.5*(1+1)/2 = 0.5
    # m2 = 0.5*(0.25+1)/2 = 0.3125
    assert result["m0"] == pytest.approx(0.5)
    assert result["m2"] == pytest.approx(0.3125)


_COMPLEX_NAN = complex(1.0, NAN)


@pytest.mark.parametrize("hidden", [np.complex128(_COMPLEX_NAN), np.array(_COMPLEX_NAN)],
                         ids=["complex_scalar", "zero_dim_array"])
@pytest.mark.parametrize("case", ["density", "omega", "spectrum"])
def test_object_array_holding_complex_value_is_refused(case, hidden):
    """Second read r2 point 1 and r3 point 1: an object array hides a complex
    scalar, or a zero-dimensional complex array, from iscomplexobj, so the float
    cast dropped the imaginary NaN. Before the fix the statistics returned
    m0 = 0.5, m2 = 0.3125, maximum = 2.685968 and the spectrum about
    [0.00494478, 0.19616337], with only a ComplexWarning."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum, wave_statistics
    w, u = np.array([0.5, 1.0]), np.ones(2)
    f = np.array([0.5, hidden], dtype=object)
    d = np.array([1.0, hidden], dtype=object)
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # a ComplexWarning means the cast ran first
        with pytest.raises(ValueError, match="real"):
            if case == "density":
                wave_statistics(w, u, d, 10800.0)
            elif case == "omega":
                wave_statistics(f, u, u, 10800.0)
            else:
                spectrum(f, 2.0, 8.0, 3.3)


def test_object_array_is_refused_even_when_real():
    """r3 point 1: object arrays are refused outright rather than inspected."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    omega = np.array([0.5, 1.0], dtype=object)
    with pytest.raises(ValueError, match="real numbers"):
        wave_statistics(omega, np.ones(2), np.ones(2), 10800.0)


@pytest.mark.parametrize("field", ["omega", "rao", "density", "spectrum"])
def test_masked_samples_are_refused(field):
    """Second read r3 point 2: asarray dropped the mask, so a hidden RAO of 10
    gave energy [1, 100, 1], m0 = 0.25*(1+200+1) = 50.5,
    m2 = 0.25*(0.25+200+2.25) = 50.625 and maximum = 27.432038."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum, wave_statistics
    mask = [False, True, False]
    omega, rao, density = np.array([0.5, 1.0, 1.5]), np.ones(3), np.ones(3)
    with pytest.raises(ValueError, match="masked"):
        if field == "omega":
            wave_statistics(np.ma.array([0.5, 9.0, 1.5], mask=mask), rao, density, 10800.0)
        elif field == "rao":
            wave_statistics(omega, np.ma.array([1.0, 10.0, 1.0], mask=mask), density, 10800.0)
        elif field == "density":
            wave_statistics(omega, rao, np.ma.array([1.0, 9.0, 1.0], mask=mask), 10800.0)
        else:
            spectrum(np.ma.array([0.5, 9.0, 1.5], mask=mask), 2.0, 8.0, 3.3)


def test_unmasked_complex_rao_in_masked_array_is_accepted():
    """A masked array with no active mask is ordinary data."""
    from digitalmodel.marine_ops.fowt_quasi_static.response import wave_statistics
    rao = np.ma.array([complex(0.6, 0.8), complex(0.0, 1.0)], mask=[False, False])
    result = wave_statistics(np.array([0.5, 1.0]), rao, np.ones(2), 10800.0)
    assert result["m0"] == pytest.approx(0.5)  # 0.5*(1+1)/2
    assert result["m2"] == pytest.approx(0.3125)  # 0.5*(0.25+1)/2
    assert result["maximum"] == pytest.approx(2.685967709)
