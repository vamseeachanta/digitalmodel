"""Single span on seabed natural frequency with Leff, DNV-RP-F105 (2006) (#7298).

F105 (February 2006) Sec. 6.7.2 (p. 32) with Table 6-1 (p. 33), column "single span
on seabed" (https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2006-02/RP-F105.pdf):
    f1 = C1 sqrt(1 + CSF) sqrt(EI / (me Leff^4)) sqrt(1 + Seff / Pcr + C3 (delta/D)^2)
    Pcr = (1 + CSF) C2 pi^2 EI / Leff^2,  C1 = 3.56, C2 = 4.0
with Leff from Sec. 6.7.9 (test_free_span_effective_span_7298.py).

Hand case: bare pipe OD 0.3239 m, WT 0.0159 m, steel 7850 kg/m3, empty, gap 0.5 m
(e/D 1.544 >= 0.8, so Ca = 1, Sec. 6.9.1), sea water 1025 kg/m3:
    m_steel = 7850 pi/4 (0.3239^2 - 0.2921^2) = 120.772309 kg/m
    m_added = 1025 pi/4 0.3239^2              =  84.456998 kg/m
    me = 205.229308 kg/m;  EI = 3.786477e7 N m^2
Cross-flow, KV 4393.591 kN/m/m: Leff = 1.250847 x 20 m = 25.01694 m
    f_CF = 3.56 sqrt(3.786477e7 / (205.229308 x 25.01694^4)) = 2.443316 Hz
    Pcr  = 4 pi^2 3.786477e7 / 25.01694^2 = 2.388508e6 N
In-line, KL 2855.834 kN/m/m: Leff = 1.280553 x 20 m = 25.61106 m
    f_IL = 2.331272 Hz, Pcr = 2.278977e6 N
With Seff = -0.5 Pcr (compression), each frequency is times sqrt(0.5).
"""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    evaluate_case,
    expand_cases,
    seabed_span_frequency_for_case,
    soil_stiffness_for_case,
    with_soil_stiffness,
)

OD, WT, L = 0.3239, 0.0159, 20.0


def _case(pipe=None, **overrides):
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT, **(pipe or {})}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    for section, values in overrides.items():
        case = {**case, section: {**case[section], **values}}
    return case


def test_hand_frequencies_with_leff():
    out = seabed_span_frequency_for_case(_case())
    assert out["boundary_condition"] == "single span on seabed"
    assert out["c1"] == 3.56 and out["c2"] == 4.0
    assert out["m_effective_kgm"] == pytest.approx(205.229308, rel=1e-8)
    assert out["cross_flow"]["leff_m"] == pytest.approx(25.01694, rel=1e-6)
    assert out["cross_flow"]["fn_hz"] == pytest.approx(2.443316, rel=1e-6)
    assert out["cross_flow"]["critical_buckling_load_n"] == pytest.approx(2.388508e6, rel=1e-6)
    assert out["in_line"]["leff_m"] == pytest.approx(25.61106, rel=1e-6)
    assert out["in_line"]["fn_hz"] == pytest.approx(2.331272, rel=1e-6)
    assert out["in_line"]["critical_buckling_load_n"] == pytest.approx(2.278977e6, rel=1e-6)
    assert out["fn_CF_hz"] == out["cross_flow"]["fn_hz"]
    assert out["fn_IL_hz"] == out["in_line"]["fn_hz"]
    assert out["status"] == "incomplete"
    assert "Table 6-1" in out["source"] and "Sec. 6.7.9" in out["source"]
    assert "Table 6-1 (p. 33), February 2006 edition" in out["source"]


def test_coefficients_are_the_printed_table_6_1_seabed_column():
    # Table 6-1, p. 33, single span on seabed: C1 3.56, C2 4.0 (C3 0.4 unused, no sag).
    from digitalmodel.subsea.pipeline.free_span import span_cases
    assert (span_cases.SEABED_SPAN_C1, span_cases.SEABED_SPAN_C2) == (3.56, 4.0)
    assert "Pcr = (1 + CSF) C2 pi^2 EI / Leff^2" in span_cases.SEABED_SPAN_SOURCE


@pytest.mark.parametrize("force", [math.nan, math.inf, -math.inf, None])
def test_original_axial_force_must_be_finite(force):
    case = _case(load_case={"effective_axial_force_n": force})
    with pytest.raises(ValueError, match="effective_axial_force_n"):
        seabed_span_frequency_for_case(case)


def test_compression_lowers_frequency_by_axial_factor():
    base = seabed_span_frequency_for_case(_case())
    s_eff = -0.5 * base["cross_flow"]["critical_buckling_load_n"]
    out = seabed_span_frequency_for_case(_case(load_case={"effective_axial_force_n": s_eff}))
    assert out["cross_flow"]["fn_hz"] == pytest.approx(
        base["cross_flow"]["fn_hz"] * math.sqrt(0.5), rel=1e-12)
    # In-line Pcr is lower (longer Leff), so the in-line reduction is larger.
    ratio = 1.0 + s_eff / base["in_line"]["critical_buckling_load_n"]
    assert out["in_line"]["fn_hz"] == pytest.approx(
        base["in_line"]["fn_hz"] * math.sqrt(ratio), rel=1e-12)


def test_concrete_stiffness_factor_enters_frequency_and_pcr():
    case = _case(
        pipe={"coatings": [{"name": "concrete", "thickness_m": 0.025, "density_kgm3": 2400.0}]},
        geometry={"concrete_stiffness_factor": 0.25})
    # The normal-class catalogue drives the pinned-pinned allowable span.
    assert case["criteria"]["gamma_k"]["value"] == 1.15
    assert evaluate_case(case)["allowable_span_m"] == pytest.approx(19.593879, abs=1e-6)

    out = seabed_span_frequency_for_case(case)
    # Empty pipe, added mass coefficient 1 at this gap. Water sees the coated diameter.
    coated = OD + 2 * 0.025
    pipe = math.pi / 4 * (7850 * (OD**2 - (OD - 2 * WT)**2) + 2400 * (coated**2 - OD**2))
    water = math.pi / 4 * 1025 * coated**2
    me = pipe + water
    assert out["m_effective_kgm"] == pytest.approx(me, rel=1e-12)
    ei = 207e9 * math.pi / 64 * (OD**4 - (OD - 2 * WT) ** 4)
    # Firm undrained clay (Table 7-6, nu = 0.5). Compute Leff independently
    # so an error in the returned length cannot cancel on both sides.
    scale = (2 * pipe / water + 1) / 3 * math.sqrt(coated)
    for direction, stiffness in (("cross_flow", 3000e3 / 0.5), ("in_line", 2600e3 * 1.5)):
        beta = math.log10(stiffness * scale * L**4 / (1.25 * ei))
        le = L * 4.73 / (-0.066 * beta**2 + 1.02 * beta + 0.63)
        assert out[direction]["leff_m"] == pytest.approx(le, rel=1e-12)
        assert out[direction]["fn_hz"] == pytest.approx(
            3.56 * math.sqrt(1.25 * ei / (me * le**4)), rel=1e-12)
        assert out[direction]["critical_buckling_load_n"] == pytest.approx(
            1.25 * 4.0 * math.pi**2 * ei / le**2, rel=1e-12)


def test_buckled_span_is_refused():
    base = seabed_span_frequency_for_case(_case())
    s_eff = -1.0 * base["in_line"]["critical_buckling_load_n"]
    with pytest.raises(ValueError, match="Pcr"):
        seabed_span_frequency_for_case(_case(load_case={"effective_axial_force_n": s_eff}))


def test_sag_is_refused_while_c3_is_not_held():
    with pytest.raises(ValueError, match="C3"):
        seabed_span_frequency_for_case(_case(geometry={"sag_m": 0.05}))


def test_case_without_recorded_stiffness_is_refused():
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    with pytest.raises(ValueError, match="with_soil_stiffness"):
        seabed_span_frequency_for_case(case)
