"""Synthetic hydrodynamic checks for FIX 083."""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.orcawave import hydro_coefficients as hydro
from digitalmodel.orcawave import motion_statistics as stats
from digitalmodel.orcawave import panel_mesh as mesh
from digitalmodel.orcawave import rao_processing as rao
from digitalmodel.orcawave.drift_forces import MeanDriftCoefficients, compute_mean_drift_force
from digitalmodel.orcawave.qa_gates import check_balance, check_normals, compute_buoyancy_centroid
from digitalmodel.orcawave.vessel_database import get_representative_raos
from digitalmodel.orcawave.wave_spectrum import compute_spectral_moments
from tests.orcawave.test_audit_p1 import box


def test_imperial_gdf_rejected():
    # WAMIT 7.5 §6.1, gravity in ft/s². A 2 ft cube displaces 8*0.3048³ m³.
    hull = box()
    hull.gravity = 32.174
    with pytest.raises(ValueError):
        mesh.read_gdf(mesh.write_gdf(hull))


@pytest.mark.parametrize("case, volume", [
    ("2.9/Wamit v7.3 files/no damping lid/test02.gdf", 0.58736787),
    ("2.6/Wamit v7.3 files/test05s.gdf", 0.25762146),
])
def test_rounded_wamit_symmetry(case, volume):
    # WAMIT validation panels, main's signed volumes. The smooth references
    # are pi*(0.5² - 0.25²)*1 and half an ellipsoid of radii 2, 0.25, 0.25.
    root = Path(__file__).resolve().parents[2] / "docs/domains/orcawave/L00_validation_wamit"
    hull = mesh.read_gdf((root / case).read_text(encoding="utf-8"))
    assert mesh.compute_displaced_volume(hull) == pytest.approx(volume, abs=1e-7)
    hull.panels.pop(0)
    with pytest.raises(ValueError, match="edge"):
        mesh.compute_displaced_volume(hull)


@pytest.mark.parametrize("offset", [-4e-7, 1e-9, 4e-7])
def test_rounded_half_box_symmetry(offset):
    hull = box(half=True, lid=False)
    hull.panels.pop(3)  # Open at the declared symmetry plane.
    for panel in hull.panels:
        for v in panel.vertices:
            if v[1] == 0:
                v[1] = offset
    assert mesh.compute_displaced_volume(hull) == pytest.approx(8 * (1 - offset), abs=1e-12)


def test_symmetry_cannot_double_full_box():
    hull = box()
    hull.isx = 1
    with pytest.raises(ValueError):
        mesh.compute_mesh_summary(hull)


@pytest.mark.parametrize("reverse", [False, True])
def test_bottom_gap_or_reversal(reverse):
    hull = box(lid=False)
    if reverse:
        hull.panels[0].vertices.reverse()
    else:
        hull.panels.pop(0)
    with pytest.raises(ValueError, match="edge"):
        mesh.compute_mesh_summary(hull)


def test_each_shell_needs_positive_volume():
    hull = box()
    small = box()
    for panel in small.panels:
        panel.vertices = [[3 + x/2, y/2, z/2] for x, y, z in panel.vertices]
    hull.panels.extend(small.panels)
    assert check_normals(hull)["signed_volume_m3"] == pytest.approx(8 + 1)
    for panel in small.panels:
        panel.vertices.reverse()
    with pytest.raises(ValueError, match="signed volume"):
        check_normals(hull)


@pytest.mark.parametrize("bad", ["coefficients", "grid", "empty", "negative", "nan", "short"])
def test_drift_requires_ordered_matching_samples(bad):
    w = np.array([.5, 1, 1.5])
    s = np.array([0., 2., 0.])
    c = MeanDriftCoefficients(
        heading_deg=0, frame="x_forward_y_port_z_up", heading_convention="from_clockwise_bow",
        frequencies_rad_s=w, surge_kn_m2=[2, 10, 4], sway_kn_m2=[0]*3, yaw_knm_m2=[0]*3)
    # Triangular spectrum area = 1, weighted surge = 2 * 10 kN.
    assert compute_mean_drift_force(c, s, w)[0] == pytest.approx(20)
    if bad == "coefficients":
        c.frequencies_rad_s.reverse()
        c.surge_kn_m2.reverse()
    elif bad == "grid":
        w = w[::-1]
    elif bad == "empty":
        w, s = w[:0], s[:0]
    elif bad == "short":
        s = s[:1]
    else:
        s[1] = -1 if bad == "negative" else np.nan
    with pytest.raises(ValueError):
        compute_mean_drift_force(c, s, w)


def test_excitation_uses_one_heading():
    forces = [hydro.ExcitationForceVector(
        frequency_rad_s=w, heading_deg=h, amplitudes=[0, a, 0, 0, 0, 0], phases_deg=[0]*6)
        for w in (.5, 1) for h, a in [(0, 0), (.25, 10)]]
    for w in (.5, .75):
        assert hydro.interpolate_excitation_at_frequency(forces, .25, w)[0][1] == 10


@pytest.mark.parametrize("export", [hydro.to_native_added_mass, hydro.to_native_damping])
def test_native_zero_frequency_row(export):
    matrices = [hydro.HydroMatrix6x6(frequency_rad_s=w, values=a*np.eye(6))
                for w, a in [(.5, 0), (1, 1000)]]
    text = export(hydro.HydroCoefficients(added_mass=matrices, radiation_damping=matrices))
    data = hydro.from_native_added_mass(text)  # same dimensional row layout
    assert hydro.interpolate_matrix_at_frequency(data, .75)[0, 0] == 500


def test_ten_rayleigh_cycles():
    response = stats.ResponseSpectrum(frequencies=[], spectral_density=[], m0=1, m2=1, m4=1)
    result = stats.short_term_statistics(response, duration_s=20*np.pi)
    # Root of d log(pdf)/dx = 1/x - x + 9x/(exp(x²/2)-1).
    assert result.most_probable_maximum == pytest.approx(2.238331, abs=1e-6)
    # Integral of 1 - (1-exp(-x²/2))^10 by binomial expansion.
    from math import comb
    mean = sum((-1)**(k+1)*comb(10, k)*np.sqrt(np.pi/(2*k)) for k in range(1, 11))
    assert result.expected_maximum == pytest.approx(mean)


def test_weighting_flag_requires_boolean():
    assert stats.motion_sickness_incidence(.5, 2, .1).msi_percent == pytest.approx(9.8301, abs=.0001)
    with pytest.raises(ValueError):
        stats.motion_sickness_incidence(.5, 2, .1, already_weighted="false")


def table(unit="m/m", periods=(5,), headings=(0,), values=((1,),)):
    return rao.RAOTable(dof="Heave" if unit == "m/m" else "Roll", unit=unit, periods=periods,
                        headings_deg=headings, amplitudes=values, phases_deg=np.zeros_like(values, dtype=float))


@pytest.mark.parametrize("op", [rao.combine_raos_multi_body, rao.compare_raos])
def test_incompatible_units(op):
    with pytest.raises(ValueError):
        op(table("rad/m"), table("deg/m"))


@pytest.mark.parametrize("axis", ["periods", "headings"])
def test_combine_requires_ordered_axes(axis):
    values = [[.1, 1]] if axis == "periods" else [[.1], [1]]
    with pytest.raises(ValueError):
        rao.combine_raos_multi_body(table(**{axis: [5, 10]}, values=values),
                                   table(**{axis: [10, 5]}, values=np.flip(values)))


def test_periodic_heading():
    data = table(headings=[0, 90, 180, 270], values=[[.1], [.6], [.2], [.6]])
    assert rao.interpolate_rao(data, 5, -90)[0] == pytest.approx(.6)
    assert rao.interpolate_rao(data, 5, 315)[0] == pytest.approx(.35)


def test_half_circle_fpso_roll():
    data = get_representative_raos("FPSO")
    roll = table("deg/m", data.periods, data.headings_deg, data.roll_rao)
    # R4 screening oscillator, Tn=14 s, damping 0.05, beam scale 1.
    # Reflection in the xz plane reverses roll (forecast report §5.5).
    for heading in (270, -90):
        with pytest.warns(UserWarning, match="symmetry"):
            amplitude, phase = rao.interpolate_rao(roll, 12, heading)
        assert amplitude == pytest.approx(3.09996955)
        assert abs(phase) == pytest.approx(180)


def test_half_circle_even_response_between_headings():
    heave = table(headings=[0, 90, 180], values=[[1], [3], [2]])
    with pytest.warns(UserWarning, match="symmetry"):
        assert rao.interpolate_rao(heave, 5, 315) == pytest.approx((2, 0))


def test_no_masked_spectral_bins():
    density = np.ma.array([0, 1, 2, 1, 0], mask=[0, 0, 1, 0, 0])
    with pytest.raises(ValueError):
        compute_spectral_moments(np.linspace(.5, 1.5, 5), density)


def test_boolean_is_not_heave_evidence():
    with pytest.raises(ValueError):
        table(values=[[True]])


@pytest.mark.parametrize("lid, depth", [(True, 0), (False, 0), (True, 1)])
@pytest.mark.parametrize("producer", [
    mesh.compute_mesh_summary, mesh.compute_displaced_volume, mesh.compute_waterplane_area,
    compute_buoyancy_centroid, check_balance,
])
def test_mixed_shells_cannot_supply_hydrostatics(lid, depth, producer):
    hull, small = box(lid=lid), box(lid=lid)
    for panel in small.panels:
        panel.vertices = [[3 + x/2, y/2, z/2] for x, y, z in panel.vertices]
    hull.panels.extend(small.panels)
    for panel in hull.panels:
        for v in panel.vertices:
            v[2] -= depth
    # Cube sides 2 and 1 m. A submerged pair has no waterplane.
    assert mesh.compute_displaced_volume(hull) == pytest.approx(2**3 + 1)
    assert mesh.compute_waterplane_area(hull) == pytest.approx(0 if depth else 2**2 + 1)
    assert check_balance(hull, np.int32(9 * 1025), np.int32(1025)) == pytest.approx(0)
    for panel in small.panels:
        panel.vertices.reverse()
    with pytest.raises(ValueError, match="signed volume"):
        if producer is check_balance:
            check_balance(hull, (8 - 1) * 1025)
        else:
            producer(hull)


_BAD_NUMBERS = (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2000-01-01"), 1+0j, "wrong")


def test_hydrostatic_input_domains():
    for bad in _BAD_NUMBERS:
        with pytest.raises((TypeError, ValueError)):
            check_balance(box(), bad, 0.125)
        with pytest.raises((TypeError, ValueError)):
            check_balance(box(), 8, bad)
        with pytest.raises(ValueError):
            mesh.PanelQuad(vertices=[[bad, 0, -1]] * 4)
        hull = box()
        hull.panels[0].vertices[0][0] = bad
        with pytest.raises(ValueError):
            mesh.compute_displaced_volume(hull)
    with pytest.raises(ValueError):
        mesh.PanelQuad(vertices=[[0, 0]] * 4)
    with pytest.raises(ValueError, match="signed volume"):
        mesh.compute_waterplane_area(box(inward=True))


@pytest.mark.parametrize("first, last", [("0", "360"), ("-90", "270"), ("360", "720"), ("0.1", "360.1")])
def test_conflicting_periodic_ordinates(first, last):
    mid = 225 if last == "270" else 270
    header = f"DOF,Heave\nUnit,m/m\nPeriod\\Heading,{first},90,180,{mid},{last}\n"
    for end5, end10 in [(".1/0", ".1/0"), ("1/0", "1/180"), ("1/180", "1/0")]:
        text = header + f"5,1/0,.6/0,.2/0,.6/0,{end5}\n10,1/0,.6/0,.2/0,.6/0,{end10}\n"
        data = rao.read_rao_csv(text)
        with pytest.raises(ValueError, match="equivalent headings"):
            rao.interpolate_rao(data, 5, 0)


def test_consistent_periodic_ordinates_and_csv_shape():
    header = "DOF,Heave\nUnit,m/m\nPeriod\\Heading,0,90,180,270,360\n"
    data = rao.read_rao_csv(header + "5,1/0,.6/0,.2/0,.6/0,1/360\n10,0/90,.6/0,.2/0,.6/0,0/0\n")
    assert rao.interpolate_rao(data, np.int32(5), np.int32(360)) == pytest.approx((1, 0))
    for heading in (1, 359):
        assert rao.interpolate_rao(data, 5, heading)[0] == pytest.approx(1 - .4/90)
    for row in ("5,1,.6,.2,.6", "5,1,.6,.2,.6,1/0/3", "5,1,.6,.2,.6,nan"):
        with pytest.raises(ValueError):
            rao.read_rao_csv(header + row + "\n")


def test_interpolation_input_domains():
    for bad in _BAD_NUMBERS:
        with pytest.raises((ValueError, TypeError)):
            rao.interpolate_rao(table(), bad, 0)
        with pytest.raises((ValueError, TypeError)):
            rao.interpolate_rao(table(), 5, bad)
        for name in ("periods", "headings_deg", "amplitudes", "phases_deg"):
            values = [[bad]] if name in ("amplitudes", "phases_deg") else [bad]
            with pytest.raises(ValueError):
                rao.RAOTable(**{**table().model_dump(), name: values})
            with pytest.raises(ValueError):
                rao.interpolate_rao(table().model_copy(update={name: values}), 5, 0)
    with pytest.raises(ValueError):
        rao.interpolate_rao(table(periods=[5, 10]), 5, 0)
    with pytest.raises(ValueError):
        rao.interpolate_rao(table(), 0, 0)


def test_combined_fpso_roll_reflects_the_sum():
    data = get_representative_raos("FPSO")
    roll = table("deg/m", data.periods, data.headings_deg, data.roll_rao)
    # R4 at 12 s < Tn: the excitation slope is capped at the 14 s slope.
    ratio = 14 / 12
    beam = np.degrees((2 * np.pi / 14)**2 / 9.81) / np.hypot(1 - ratio**2, .1 * ratio)
    pair = rao.combine_raos_multi_body(roll, roll)
    for response, scale in [(pair, 2), (rao.combine_raos_multi_body(pair, roll, .5), 2.5)]:
        with pytest.warns(UserWarning, match="symmetry"):
            amplitude, phase = rao.interpolate_rao(response, np.int32(12), np.int32(270))
        assert amplitude == pytest.approx(scale * beam)
        assert abs(phase) == pytest.approx(180)


def test_combined_reflection_requires_a_common_sign():
    heave = table(headings=[0, 90, 180], values=[[1], [3], [2]])
    sway = heave.model_copy(update={"dof": "Sway"})
    even = rao.combine_raos_multi_body(heave, heave)
    with pytest.warns(UserWarning, match="symmetry"):
        assert rao.interpolate_rao(even, 5, 270) == pytest.approx((6, 0))
    sway_only = rao.combine_raos_multi_body(sway, heave, np.int32(1))
    with pytest.warns(UserWarning, match="symmetry"):
        assert abs(rao.interpolate_rao(sway_only, 5, 270)[1]) == pytest.approx(180)
    mixed = rao.combine_raos_multi_body(heave, sway)
    assert rao.interpolate_rao(mixed, 5, 90) == pytest.approx((6, 0))
    # The components cannot be separated after adding their complex ordinates.
    with pytest.raises(ValueError, match="reflection"):
        rao.interpolate_rao(mixed, 5, 270)


def test_combination_rechecks_both_grids_and_coupling():
    data = table(periods=[5, 10], values=[[1, 2]])
    assert rao.combine_raos_multi_body(data, data, np.int32(1)).amplitudes == [[1, 2]]
    for bad in (*_BAD_NUMBERS, -.1, 1.1):
        with pytest.raises((TypeError, ValueError)):
            rao.combine_raos_multi_body(data, data, bad)
    for periods in ([0, 10], [5, 5]):
        bad_grid = data.model_copy(update={"periods": periods})
        with pytest.raises(ValueError, match="periods"):
            rao.combine_raos_multi_body(bad_grid, bad_grid)
    for field in ("amplitudes", "phases_deg"):
        for row in ([1], *([1, value] for value in _BAD_NUMBERS)):
            broken = data.model_copy(update={field: [row]})
            for a, b in ((data, broken), (broken, data)):
                with pytest.raises((TypeError, ValueError)):
                    rao.combine_raos_multi_body(a, b)


def test_closing_heading_preserves_fpso_reflection():
    data = get_representative_raos("FPSO")
    roll = table("deg/m", data.periods, data.headings_deg, data.roll_rao)
    beam, _ = rao.interpolate_rao(roll, 12, 90)
    roll.headings_deg.append(360)
    roll.amplitudes.append(roll.amplitudes[0].copy())
    roll.phases_deg.append([360] * len(roll.periods))
    with pytest.warns(UserWarning, match="symmetry"):
        amplitude, phase = rao.interpolate_rao(roll, 12, 270)
    assert amplitude == pytest.approx(beam)
    assert abs(phase) == pytest.approx(180)


def test_gdf_metric_gravity_on_construction_and_revalidation():
    # WAMIT 7.5 §6.1 identifies feet by GRAV=32.174. At 1025 kg/m³
    # a 2 ft cube displaces 1025 * (2 * 0.3048)**3 kg, not 1025 * 8 kg.
    hull = box()
    for gravity in (9.7, 9.9):
        hull.gravity = gravity
        assert mesh.compute_displaced_volume(hull) == pytest.approx(8)
        assert mesh.read_gdf(mesh.write_gdf(hull)).gravity == gravity
    for bad in _BAD_NUMBERS:
        with pytest.raises((TypeError, ValueError)):
            mesh.read_gdf(bad)
    for gravity in (32.174, 9.6999, 9.9001, *_BAD_NUMBERS):
        hull.gravity = gravity
        with pytest.raises((TypeError, ValueError)):
            mesh.compute_displaced_volume(hull)
        with pytest.raises((TypeError, ValueError)):
            check_balance(hull, np.int32(8 * 1025))
        with pytest.raises((TypeError, ValueError)):
            mesh.GDFMesh(gravity=gravity, panels=hull.panels)
