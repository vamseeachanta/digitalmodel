"""DNV-RP-F103 — Cathodic Protection of Submarine Pipelines by Galvanic Anodes.

Bracelet-anode CP design for a coated submarine pipeline (editions ``"2010"``
and ``"2019"`` via :func:`~digitalmodel.cathodic_protection._edition.normalize_f103_edition`;
``"2021"`` is an alias of ``"2019"``, the May 2021 amended print):

1. surface area ``A = pi * D * L`` split into linepipe and field-joint areas;
2. design mean current density from Table 5-1 (2010) or Table 6-2 (2019)
   by exposure and fluid temperature;
3. mean and final coating breakdown factors ``f_cm = a + b * t_f / 2`` and
   ``f_cf = a + b * t_f`` from the Table A.1 / A-1 (linepipe, with the 2019
   concrete-weight-coating split) and Table A.2 / A-2 (field-joint)
   constants;
4. mean and final current demand ``I_cm = A * i_cm * f_cm`` and
   ``I_cf = A * i_cm * f_cf`` (F103 uses the mean current density for both);
5. total net anode mass ``M = I_cm * t_f * 8760 / (u * epsilon)`` with the
   bracelet utilisation factor 0.80 (B401 Table 10-8 for 2010, F103 [6.4.2]
   for 2019) and the alloy capacity (B401 Table 10-6 for 2010; F103
   Table 6-3 by anode surface temperature for 2019);
6. anode count ``N = max(N_mass, N_final)`` where the final current-output
   check uses the bracelet resistance ``R_a = 0.315 rho / sqrt(A)`` (B401
   Table 10-7) with the final exposed area ``A = pi * D * L_a``, the inner
   face against the pipe (B401 (2010) Clause 7.9.6), and the design driving
   voltage of the same anode table;
7. anode spacing ``L / N`` checked against twice the protected length of
   2010 Sec. 5.6 Eq. (14) or 2019 Sec. 6.7 Eq. (16), so that every point on the pipe lies within one
   protected length of an anode.

The 2010 model assumes B401 anode data. The 2019 table entries and
clause references are assumed from the repository fixtures and notes.
All formulas are evaluated by :mod:`digitalmodel.cathodic_protection._kernels`;
every table value used is returned with its citation (issue #2211).
"""

from __future__ import annotations

import math
from fractions import Fraction
from typing import Any, Final

from pydantic import (
    BaseModel, ConfigDict, Field, ValidationInfo, computed_field, field_validator, model_validator,
)

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection._edition import (
    F103Edition,
    f103_standard_for_edition,
    normalize_f103_edition,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AMBIENT_ANODE_TEMPERATURE_C,
    AnodeEnvironment,
    AnodeMaterial,
    citation_label,
)
from digitalmodel.cathodic_protection.f103_tables import (
    METALLIC_DROP_LENGTH_REFERENCE,
    Exposure,
    FieldJointCoating,
    FieldJointCoating2019,
    LinepipeCoating,
    anode_capacity,
    bracelet_utilisation_factor,
    design_driving_voltage,
    edition_provenance,
    field_joint_coating_constants,
    linepipe_coating_constants,
    mean_current_density,
)
from digitalmodel.citations import CitedValue
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

#: Steel resistivity [ohm-m] (DNV-RP-F103 Sec. 5.6.10).
STEEL_RESISTIVITY: Final = 2.0e-7

#: Metallic voltage drop [V] allowed along the pipe (DNV-RP-F103 Sec. 5.6.3).
DEFAULT_METALLIC_VOLTAGE_DROP_V: Final = 0.15

#: Seawater resistivity [ohm-m] default for the bracelet resistance.
DEFAULT_SEAWATER_RESISTIVITY_OHM_M: Final = 0.30

#: Lowest physical temperature [°C]; a lower value is a unit or sign error.
ABSOLUTE_ZERO_C: Final = -273.15

GOVERNING_MASS: Final = "mass"
GOVERNING_FINAL: Final = "final"

# Edition label for result dicts that predate ``edition_used`` (2010 tables).
_LEGACY_RESULT_EDITION: Final[F103Edition] = "2010"


# F103 (October 2010), p. 16, Table A.2. The uncoated row applies to
# infill II, III or IV. With no infill, unity breakdown is a model assumption.
# https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2010-10/RP-F103.pdf#page=16
_MASTIC, _PU, _CONCRETE, _PP = "I (Mastic)", "II (PU)", "III (Concrete)", "IV (PP)"
_INFILL_2010 = {
    FieldJointCoating.NONE: ("none", _PU, _CONCRETE, _PP),
    FieldJointCoating.FJC_1A_TAPE_OR_HSS_MASTIC: (_MASTIC, _PU, _CONCRETE),
    FieldJointCoating.FJC_2A_HSS_PE: (_PU, _CONCRETE),
    FieldJointCoating.FJC_2B_HSS_PP: ("none",),
    FieldJointCoating.FJC_3A_FBE: ("none",),
    FieldJointCoating.FJC_3B_FBE_PE_HSS: (_PU, _CONCRETE),
    FieldJointCoating.FJC_3C_FBE_PP_HSS: ("none", _PU),
    FieldJointCoating.FJC_3D_FBE_PP: ("none", _PU),
    FieldJointCoating.FJC_4A_POLYCHLOROPRENE: ("none",),
}


class BraceletDesignInput(BaseModel):
    """Pipeline, coating, environment and bracelet anode data for F103 design.

    Out-of-range input raises ``pydantic.ValidationError``, a ``ValueError``
    whose message names the field. NaN and infinity are rejected in every field.
    """

    model_config = ConfigDict(allow_inf_nan=False)

    outer_diameter_m: float = Field(..., gt=0, description="Pipe outer diameter D [m]")
    wall_thickness_m: float = Field(..., gt=0, description="Pipe wall thickness WT [m]")
    length_m: float = Field(..., gt=0, description="Pipeline length to protect [m]")
    linepipe_coating: LinepipeCoating = Field(
        ..., description="Linepipe coating system (Table A.1 / A-1 row)"
    )
    concrete_weight_coating: bool = Field(
        default=False,
        description=(
            "Concrete weight coating over the linepipe coating; selects the "
            "row where the 2019 Table A-1 splits (FBE). Ignored by the 2010 "
            "Table A.1"
        ),
    )
    field_joint_coating: FieldJointCoating | FieldJointCoating2019 = Field(
        default=FieldJointCoating.NONE,
        description=(
            "Field-joint coating system (2010 Table A.2 id, or a "
            "FieldJointCoating2019 id for the 2019 Table A-2). NONE without "
            "infill means bare steel. Use none+4E(1) for 2019 polyurethane."
        ),
    )
    field_joint_infill: str | None = Field(
        default=None, strict=True,
        description=(
            "2010 Table A.2 infill for the selected coating. For uncoated steel "
            "use II (PU), III (Concrete) or IV (PP), or omit for bare steel."
        ),
    )
    field_joint_area_fraction: float | None = Field(
        default=None,
        ge=0.0,
        lt=1.0,
        description=(
            "Fraction of the pipe surface that is field joint; None with no "
            "joint count means the whole surface is linepipe coating"
        ),
    )
    field_joint_count: int | None = Field(
        default=None,
        ge=0,
        description="Number of field joints (alternative to the area fraction)",
    )
    field_joint_length_m: float | None = Field(
        default=None,
        gt=0,
        description="Axial length of one coated field joint [m] (with a joint count)",
    )
    exposure: Exposure = Field(
        default=Exposure.NON_BURIED, description="Table 5-1 / 6-2 exposure condition"
    )
    fluid_temperature_c: float = Field(
        ..., strict=True,
        gt=ABSOLUTE_ZERO_C,
        description="Internal fluid temperature [°C] (Table 5-1 / 6-2 column)",
    )
    design_life_years: float = Field(..., gt=0, description="Design life t_f [years]")
    seawater_resistivity_ohm_m: float = Field(
        default=DEFAULT_SEAWATER_RESISTIVITY_OHM_M,
        gt=0,
        description="Seawater (or sediment) resistivity at the anode [ohm-m]",
    )
    steel_resistivity_ohm_m: float = Field(
        default=STEEL_RESISTIVITY, gt=0, description="Pipe steel resistivity [ohm-m]"
    )
    anode_material: AnodeMaterial = Field(
        default=AnodeMaterial.ALUMINIUM,
        description="Anode alloy (B401 Table 10-6 for 2010, F103 Table 6-3 for 2019)",
    )
    anode_surface_temperature_c: float = Field(
        strict=True, default=AMBIENT_ANODE_TEMPERATURE_C,
        gt=ABSOLUTE_ZERO_C,
        description=(
            "Anode surface temperature [°C] selecting the 2019 Table 6-3 row "
            "(ambient seawater for non-buried anodes; the fluid temperature is "
            "a conservative estimate for buried anodes, F103 2019 [6.4.4]). "
            "The 2010 model assumes ambient-temperature B401 values only"
        ),
    )
    anode_environment: AnodeEnvironment | None = Field(
        default=None,
        description=(
            "Anode exposure for the anode capacity table; None derives it from "
            "the pipeline exposure (buried -> sediments, else seawater)"
        ),
    )
    bracelet_net_mass_kg: float = Field(
        ..., gt=0, description="Net alloy mass of one bracelet [kg]"
    )
    bracelet_length_m: float = Field(..., gt=0, description="Bracelet axial length [m]")
    bracelet_thickness_m: float | None = Field(
        default=None,
        gt=0,
        description=(
            "Bracelet radial thickness [m]; required when no exposed area is "
            "given (input contract unchanged) but not used in the area: the "
            "final exposed area is the inner face pi * D * L_a "
            "(B401 (2010) Clause 7.9.6)"
        ),
    )
    bracelet_exposed_area_m2: float | None = Field(
        default=None,
        gt=0,
        description=(
            "Final exposed surface area of one bracelet [m2]; overrides the "
            "default inner-face area pi * D * L_a"
        ),
    )
    delta_E_me_V: float = Field(
        default=DEFAULT_METALLIC_VOLTAGE_DROP_V,
        gt=0,
        description="Metallic voltage drop allowed along the pipe [V] (Sec. 5.6.3)",
    )

    @field_validator(
        "outer_diameter_m", "wall_thickness_m", "length_m", "field_joint_area_fraction",
        "field_joint_count", "field_joint_length_m", "fluid_temperature_c", "design_life_years",
        "seawater_resistivity_ohm_m", "steel_resistivity_ohm_m", "anode_surface_temperature_c",
        "bracelet_net_mass_kg", "bracelet_length_m", "bracelet_thickness_m",
        "bracelet_exposed_area_m2", "delta_E_me_V", mode="before",
    )
    @classmethod
    def _numeric_inputs(cls, value: Any, info: ValidationInfo) -> Any:
        """Check real scalars before Pydantic coercion and field-specific bounds."""
        if value is None:
            return value  # optional fields only, required fields reject None
        try:
            validate.finite(info.field_name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        return value

    @property
    def bare_field_joint(self) -> bool:
        """Uncoated and unfilled steel has unity breakdown throughout life."""
        return self.field_joint_coating is FieldJointCoating.NONE and self.field_joint_infill in (
            None, "none"
        )

    @model_validator(mode="after")
    def _check_geometry(self) -> BraceletDesignInput:
        if self.wall_thickness_m >= self.outer_diameter_m / 2.0:
            raise ValueError("wall_thickness_m must be less than half the outer diameter")
        if self.field_joint_area_fraction is not None and self.field_joint_count is not None:
            raise ValueError(
                "give either field_joint_area_fraction or field_joint_count, not both"
            )
        if (
            self.field_joint_length_m is not None
            and self.field_joint_count is None
            and self.field_joint_area_fraction is None
        ):
            raise ValueError(
                "field_joint_length_m has no effect without field_joint_count; "
                "give the joint count or field_joint_area_fraction"
            )
        if self.field_joint_count:
            if self.field_joint_length_m is None:
                raise ValueError("field_joint_length_m is required with field_joint_count")
            # Check both the product used by the solver and the stated decimal
            # lengths: 100 * 0.29 rounds below 29.0 in binary floating point.
            if self.field_joint_count * self.field_joint_length_m >= self.length_m or (
                math.isfinite(self.length_m)
                and self.field_joint_count * Fraction(str(self.field_joint_length_m))
                >= Fraction(str(self.length_m))
            ):
                raise ValueError("total field-joint length must be less than pipeline length")
        if self.bracelet_length_m > self.length_m:
            raise ValueError("bracelet_length_m must not exceed length_m")
        if self.bracelet_thickness_m is None and self.bracelet_exposed_area_m2 is None:
            raise ValueError(
                "give bracelet_thickness_m or bracelet_exposed_area_m2 for the "
                "bracelet exposed area"
            )
        return self

    @property
    def surface_area_m2(self) -> float:
        """External pipe surface ``pi * D * L`` [m2]."""
        return math.pi * self.outer_diameter_m * self.length_m

    @property
    def field_joint_fraction(self) -> float:
        """Fraction of the surface that is field joint (0 when none is given)."""
        if self.field_joint_area_fraction is not None:
            return self.field_joint_area_fraction
        if self.field_joint_count and self.field_joint_length_m is not None:
            return self.field_joint_count * self.field_joint_length_m / self.length_m
        return 0.0

    @property
    def resolved_anode_environment(self) -> AnodeEnvironment:
        """Anode environment: explicit, else sediments when buried."""
        if self.anode_environment is not None:
            return AnodeEnvironment(self.anode_environment)
        if Exposure(self.exposure) is Exposure.BURIED:
            return AnodeEnvironment.SEDIMENT
        return AnodeEnvironment.SEAWATER

    @property
    def bracelet_area_m2(self) -> float:
        """Final exposed area of one bracelet: given, else ``pi D L_a``.

        DNV-RP-B401 (2010) Clause 7.9.6: for bracelet anodes "the final
        exposed area shall be assumed to be equivalent to the initial area
        facing the surface to be protected", i.e. the inner face of the
        bracelet against the pipe, ``pi * D * L_a`` with ``D`` the pipe outer
        diameter and ``L_a`` the bracelet length. The bracelet thickness does
        not enter this area. The outer cylinder ``pi (D + 2 t) L_a`` is not
        used: the F103 design has no initial current-output check.
        """
        if self.bracelet_exposed_area_m2 is not None:
            return self.bracelet_exposed_area_m2
        return math.pi * self.outer_diameter_m * self.bracelet_length_m


class BraceletDesignResult(BaseModel):
    """Result of a DNV-RP-F103 bracelet anode design."""

    surface_area_m2: float = Field(..., description="Pipe external surface area [m2]")
    linepipe_area_m2: float = Field(..., description="Linepipe-coated area [m2]")
    field_joint_area_m2: float = Field(..., description="Field-joint area [m2]")
    mean_current_density_A_m2: float = Field(
        ..., description="Design mean current density i_cm (Table 5-1 / 6-2) [A/m2]"
    )
    f_cm_linepipe: float = Field(..., description="Mean breakdown factor, linepipe")
    f_cf_linepipe: float = Field(..., description="Final breakdown factor, linepipe")
    f_cm_field_joint: float = Field(..., description="Mean breakdown factor, field joint")
    f_cf_field_joint: float = Field(..., description="Final breakdown factor, field joint")
    mean_current_demand_A: float = Field(..., description="I_cm [A]")
    final_current_demand_A: float = Field(..., description="I_cf [A]")
    anode_capacity_Ah_kg: float = Field(..., description="Alloy capacity (B401 Table 10-6 / F103 Table 6-3)")
    utilisation_factor: float = Field(..., description="Bracelet utilisation (B401 Table 10-8 / F103 [6.4.2])")
    driving_voltage_V: float = Field(..., description="Design driving voltage [V]")
    total_net_mass_kg: float = Field(..., description="Required net anode mass [kg]")
    number_of_anodes: int = Field(..., description="Anodes required, max of the cases")
    number_of_anodes_mass: int = Field(..., description="Anodes required by mass")
    number_of_anodes_final: int = Field(
        ..., description="Anodes required by the final current-output check"
    )
    governing_case: str = Field(..., description="'mass' or 'final'")
    anode_spacing_m: float = Field(..., description="Anode spacing L / N [m]")
    protected_length_m: float = Field(..., description="Protected length under metallic voltage drop [m]")
    spacing_ok: bool = Field(..., description="Spacing <= 2 * protected length")
    bracelet_exposed_area_m2: float = Field(
        ..., description="Final exposed area of one bracelet, B401 (2010) Clause 7.9.6 [m2]"
    )
    anode_resistance_ohm: float = Field(..., description="0.315 rho / sqrt(A) [ohm]")
    anode_current_output_A: float = Field(..., description="Output of one bracelet [A]")
    current_output_ok: bool = Field(..., description="N * I_a >= I_cf")
    citations: list[str] = Field(
        default_factory=list,
        description="Rendered citations of every table value used, in first-use order",
    )
    edition_used: F103Edition = Field(..., description="DNV-RP-F103 edition token")
    standard: str = Field(..., description="Report-facing standard string")
    provenance: str = Field(..., description="Table provenance flag for the edition")

    @computed_field
    @property
    def protected_length_reference(self) -> str:
        """Equation for the metallic-drop length in the result edition."""
        return METALLIC_DROP_LENGTH_REFERENCE[self.edition_used]

    @model_validator(mode="before")
    @classmethod
    def _default_legacy_metadata(cls, data: Any) -> Any:
        if not isinstance(data, dict):
            return data
        values = dict(data)
        # A result without ``edition_used`` predates edition support and was
        # computed with the 2010 tables, so it is labelled 2010 regardless of
        # the current default (2019 since 2026-09-27).
        edition = values.get("edition_used") or _LEGACY_RESULT_EDITION
        values["edition_used"] = edition
        values.setdefault("standard", f103_standard_for_edition(edition))
        values.setdefault("provenance", edition_provenance(edition))
        return values


def protected_length(
    delta_E_me: float,
    WT: float,
    D: float,
    rho_me: float,
    f_cf: float,
    i_cm: float,
    edition: F103Edition | None = None,
) -> float:
    """Protected length of a line pipe under metallic voltage drop.

    ``PL = sqrt(delta_E_me * WT * (D - WT) / (rho_me * D * f_cf * i_cm))``

    Parameters
    ----------
    delta_E_me : float
        Metallic voltage drop [V] (0.15 V per Sec. 5.6.3).
    WT : float
        Wall thickness [m].
    D : float
        Outer diameter [m].
    rho_me : float
        Pipe steel resistivity [ohm-m].
    f_cf : float
        Final coating breakdown factor.
    i_cm : float
        Design mean current density [A/m2].
    edition : F103Edition, optional
        F103 edition token; ``None`` warns and defaults to 2019. The relation
        is 2010 Sec. 5.6 Eq. (14) and 2019 Sec. 6.7 Eq. (16).

    Returns
    -------
    float
        Protected length on each side of an anode [m].
    """
    _ = normalize_f103_edition(edition, stacklevel=3)
    for name, value in (
        ("delta_E_me", delta_E_me),
        ("WT", WT),
        ("D", D),
        ("rho_me", rho_me),
        ("f_cf", f_cf),
        ("i_cm", i_cm),
    ):
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be a positive finite number, got {value!r}")
    if 2 * WT >= D:
        raise ValueError(f"WT must be less than D/2 (WT={WT!r}, D={D!r})")
    return math.sqrt((delta_E_me * WT * (D - WT)) / (rho_me * D * f_cf * i_cm))


def _add_citation(labels: list[str], cited: CitedValue) -> None:
    label = citation_label(cited.citation)
    if label not in labels:
        labels.append(label)


def design_bracelet_cp(
    inp: BraceletDesignInput,
    edition: F103Edition | None = None,
) -> BraceletDesignResult:
    """Design bracelet anodes for a coated submarine pipeline per DNV-RP-F103.

    Parameters
    ----------
    inp : BraceletDesignInput
        Pipeline, coating, environment and bracelet data.
    edition : F103Edition, optional
        F103 edition token; ``None`` warns and defaults to 2019.

    Returns
    -------
    BraceletDesignResult
        Demands, mass, count, spacing, protected length and checks.

    Raises
    ------
    ValueError
        For an out-of-range input (the message names it), a coating or anode
        temperature with no row in the edition's tables, or more anodes than
        fit end to end on the pipeline.
    """
    ed = normalize_f103_edition(edition, stacklevel=3)
    citations: list[str] = []

    # Validate again: the model is mutable, so fields may have changed since
    # construction.
    inp = BraceletDesignInput.model_validate(inp.model_dump())
    area = inp.surface_area_m2
    fjc_fraction = inp.field_joint_fraction
    area_fjc = area * fjc_fraction
    area_lp = area - area_fjc

    i_cm = mean_current_density(inp.exposure, inp.fluid_temperature_c, ed)
    _add_citation(citations, i_cm)

    a_lp, b_lp = linepipe_coating_constants(
        inp.linepipe_coating, ed, concrete_weight_coating=inp.concrete_weight_coating
    )
    _add_citation(citations, a_lp)
    f_cm_lp = kernel.coating_breakdown_mean(a_lp.value, b_lp.value, inp.design_life_years)
    f_cf_lp = kernel.coating_breakdown_final(a_lp.value, b_lp.value, inp.design_life_years)

    if inp.field_joint_infill is not None:
        if ed != "2010" or inp.field_joint_infill not in _INFILL_2010.get(inp.field_joint_coating, ()):
            raise ValueError(
                f"field_joint_infill {inp.field_joint_infill!r} is not valid for "
                f"field-joint coating {inp.field_joint_coating.value!r} under F103 ({ed})"
            )
    if inp.bare_field_joint:
        f_cm_fj = f_cf_fj = 1.0
    else:
        a_fj, b_fj = field_joint_coating_constants(inp.field_joint_coating, ed)
        if area_fjc > 0.0:
            _add_citation(citations, a_fj)
        f_cm_fj = kernel.coating_breakdown_mean(a_fj.value, b_fj.value, inp.design_life_years)
        f_cf_fj = kernel.coating_breakdown_final(a_fj.value, b_fj.value, inp.design_life_years)

    I_cm = kernel.current_demand(area_lp, i_cm.value, f_cm_lp) + kernel.current_demand(
        area_fjc, i_cm.value, f_cm_fj
    )
    I_cf = kernel.current_demand(area_lp, i_cm.value, f_cf_lp) + kernel.current_demand(
        area_fjc, i_cm.value, f_cf_fj
    )

    env = inp.resolved_anode_environment
    u = bracelet_utilisation_factor(ed)
    _add_citation(citations, u)
    eps = anode_capacity(
        inp.anode_material,
        env,
        ed,
        anode_surface_temperature_c=inp.anode_surface_temperature_c,
    )
    _add_citation(citations, eps)
    delta_E = design_driving_voltage(
        inp.anode_material,
        ed,
        env,
        anode_surface_temperature_c=inp.anode_surface_temperature_c,
    )
    _add_citation(citations, delta_E)

    total_mass = kernel.anode_mass(I_cm, inp.design_life_years, eps.value, u.value)
    n_mass = kernel.anode_count(total_mass, inp.bracelet_net_mass_kg)

    anode_area = inp.bracelet_area_m2
    R_a = kernel.short_flush_or_bracelet(inp.seawater_resistivity_ohm_m, anode_area)
    I_a = kernel.anode_current_output(delta_E.value, R_a)
    # Uniform demand drains each half pitch linearly from I_cf/(2n) to zero.
    # One voltage budget covers both I_cf*R_a/n and I_cf*r*length/(8*n²).
    line_term = kernel.longitudinal_resistance_per_m(
        inp.steel_resistivity_ohm_m, inp.outer_diameter_m, inp.wall_thickness_m
    ) * inp.length_m / 8.0
    required = kernel.positive_quadratic_root(delta_E.value, -I_cf * R_a, -I_cf * line_term)
    nearest = round(required)
    n_final = nearest if math.isclose(
        required, nearest, rel_tol=kernel.COUNT_RELATIVE_TOLERANCE
    ) else math.ceil(required)

    n_anodes = max(1, n_mass, n_final)
    governing = GOVERNING_MASS if n_mass >= n_final else GOVERNING_FINAL
    spacing = inp.length_m / n_anodes
    if spacing < inp.bracelet_length_m:
        raise ValueError(
            f"{n_anodes} anodes of bracelet_length_m={inp.bracelet_length_m:g} m do "
            f"not fit on length_m={inp.length_m:g} m ({governing} case governs)"
        )

    # Metallic drop with the area-weighted final breakdown factor: equals f_cf of the
    # linepipe coating when there is no field-joint area, and is larger (a
    # shorter, conservative protected length) when bare or lesser-coated
    # field joints share the surface.
    f_cf_effective = I_cf / (area * i_cm.value)
    PL = protected_length(
        inp.delta_E_me_V,
        inp.wall_thickness_m,
        inp.outer_diameter_m,
        inp.steel_resistivity_ohm_m,
        f_cf_effective,
        i_cm.value,
        edition=ed,
    )

    return BraceletDesignResult(
        surface_area_m2=area,
        linepipe_area_m2=area_lp,
        field_joint_area_m2=area_fjc,
        mean_current_density_A_m2=i_cm.value,
        f_cm_linepipe=f_cm_lp,
        f_cf_linepipe=f_cf_lp,
        f_cm_field_joint=f_cm_fj,
        f_cf_field_joint=f_cf_fj,
        mean_current_demand_A=I_cm,
        final_current_demand_A=I_cf,
        anode_capacity_Ah_kg=eps.value,
        utilisation_factor=u.value,
        driving_voltage_V=delta_E.value,
        total_net_mass_kg=total_mass,
        number_of_anodes=n_anodes,
        number_of_anodes_mass=n_mass,
        number_of_anodes_final=n_final,
        governing_case=governing,
        anode_spacing_m=spacing,
        protected_length_m=PL,
        spacing_ok=within_limit(spacing, 2.0 * PL),
        bracelet_exposed_area_m2=anode_area,
        anode_resistance_ohm=R_a,
        anode_current_output_A=I_a,
        current_output_ok=within_limit(
            I_cf / n_anodes * (R_a + line_term / n_anodes), delta_E.value
        ),
        citations=citations,
        edition_used=ed,
        standard=f103_standard_for_edition(ed),
        provenance=edition_provenance(ed),
    )


__all__ = [
    "DEFAULT_METALLIC_VOLTAGE_DROP_V",
    "DEFAULT_SEAWATER_RESISTIVITY_OHM_M",
    "GOVERNING_FINAL",
    "GOVERNING_MASS",
    "STEEL_RESISTIVITY",
    "BraceletDesignInput",
    "BraceletDesignResult",
    "design_bracelet_cp",
    "protected_length",
]
