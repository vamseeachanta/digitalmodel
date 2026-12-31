"""Static S-lay/J-lay installation screening, in m, N, Pa and strain fractions.

This composes existing bending, tension and DNV pressure helpers. It is not
installation qualification. In particular, natural-catenary curvature can
underestimate rigid-pipe touchdown bending; displacement control cannot be
inferred from the lay method. No standard design-factor table is embedded.

Public method sources (no vendor algorithms or paid tables):

* Surrogate models for the stiffened catenaries: applications in subsea
  pipe laying (2023), Marine Systems & Ocean Technology 18, 140-150,
  section 3, equations (19)-(25), doi:10.1007/s40868-023-00131-8.
* Pipeline Wall Thickness Assessment of Various Material Grades and Water
  Depths Using American and Norwegian Standards (2022),
  Jurnal Kejuruteraan 34(6), 1135-1147,
  equations (14)-(20), doi:10.17576/jkukm-2022-34(6)-14. These document
  the DNVGL-ST-F101 (2017) external-pressure method, now DNV-ST-F101.
* Anchor Damage Assessment of Subsea Pipelines (2015),
  University of Stavanger (p. 57 and equation (41) assumed), external-overpressure
  displacement-controlled interaction. Capacity and exponent are inputs;
  current-edition strain-capacity and factor selection is not implemented.
* BSEE TAP 434 (2003), Guidance Document on Strain Based Design, section
  "External Overpressure": collapse cubic and minimum ovality 0.005.

See ``docs/domains/installation/pipelay-screening.md`` for the worked case,
scope, ovality carry-over and native comparison protocol. Results retain public
source locators and validated edition-, section- and sibling-specific Citation
sidecars for the standards-derived pressure and strain checks.
"""

from __future__ import annotations

import math
import re
from dataclasses import dataclass

import yaml

from digitalmodel.citations import Citation, CitationResolutionError, validate_citation
from digitalmodel.citations.resolver import resolve_wiki_base, resolve_wiki_path
from digitalmodel.code_checks.dnv_os_f101 import (
    MINIMUM_OVALITY,
    collapse_pressure,
    elastic_collapse_pressure,
    plastic_collapse_pressure,
    propagation_pressure,
)
from digitalmodel.installation.pipelay.integrity import (
    bending_strain_from_radius,
    top_lay_tension,
)
from digitalmodel.installation.pipelay.stress import _require_finite
from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v


CATENARY_SOURCE = "https://doi.org/10.1007/s40868-023-00131-8#Sec3"
PRESSURE_SOURCE = "https://www.ukm.my/jkukm/wp-content/uploads/2022/3406/14.pdf#page=5"
OVALITY_SOURCE = "https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program/434ab.pdf"
INTERACTION_SOURCE = "https://hdl.handle.net/11250/1248742"

_PRESSURE_CITATIONS = (
    Citation(code_id="DNVGL-ST-F101", publisher="DNV", revision="2017",
             section="Sections 5.4.4-5.4.5", source_sibling="generic",
             wiki_path="wikis/engineering/wiki/standards/dnvgl-st-f101-2017.md",
             note=f"Section numbers assumed pending edition verification. {PRESSURE_SOURCE}"),
    Citation(code_id="BSEE-TAP-434", publisher="BSEE", revision="2003",
             section="External Overpressure", source_sibling="generic",
             wiki_path="wikis/engineering/wiki/sources/bsee-tap-434-2003.md",
             note=OVALITY_SOURCE),
)
_INTERACTION_CITATIONS = (
    Citation(code_id="DNV-OS-F101", publisher="DNV", revision="2013",
             section="Sec. 5 D", source_sibling="generic",
             wiki_path="wikis/engineering/wiki/standards/dnv-os-f101-2013.md",
             note="Section and thesis locators assumed pending verification. "
                  f"{INTERACTION_SOURCE}, p. 57, equation (41)"),
)


class _CitationLoader(yaml.SafeLoader):
    """Reject keys that would silently replace an earlier source value."""

    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep=deep)
        if len(mapping) != len(node.value):
            raise yaml.YAMLError("duplicate citation key")
        return mapping


def _validated_citations(citations: tuple[Citation, ...]) -> tuple[Citation, ...]:
    """Validate the existing contract plus section and sibling/project metadata."""
    try:
        base = resolve_wiki_base()
    except CitationResolutionError as exc:
        raise CitationResolutionError(code_id=citations[0].code_id,
                                      wiki_path=citations[0].wiki_path,
                                      reason="wiki_unavailable") from exc
    for citation in citations:
        path = resolve_wiki_path(citation.wiki_path, override=base)
        # Resolved containment covers symlinks and directory junctions alike.
        if not path.resolve().is_relative_to(base.resolve()):
            raise CitationResolutionError(code_id=citation.code_id,
                                          wiki_path=citation.wiki_path,
                                          reason="source_outside_wiki")
        validate_citation(citation, repo_root=base)
        text = path.read_text(encoding="utf-8")
        match = re.match(r"^---\s*\n(.*?)\n---\s*\n", text, re.DOTALL)
        try:
            metadata = yaml.load(match.group(1), Loader=_CitationLoader) if match else None
        except yaml.YAMLError as exc:
            raise CitationResolutionError(code_id=citation.code_id,
                                          wiki_path=citation.wiki_path,
                                          reason="invalid_frontmatter") from exc
        if not isinstance(metadata, dict):
            raise CitationResolutionError(code_id=citation.code_id,
                                          wiki_path=citation.wiki_path,
                                          reason="invalid_frontmatter")
        for field in ("code_id", "publisher", "revision", "section",
                      "source_sibling", "source_project"):
            actual = metadata.get(field)
            # Unquoted edition years are YAML integers in existing frontmatter.
            if field == "revision" and type(actual) is int:
                actual = str(actual)
            if actual != getattr(citation, field):
                kind = "mismatch" if field in metadata else "missing"
                raise CitationResolutionError(code_id=citation.code_id,
                                              wiki_path=citation.wiki_path,
                                              reason=f"frontmatter_{kind}:{field}")
    return citations


def _real(values: dict[str, object]) -> None:
    """Refuse a boolean, None or text with TypeError; NumPy real scalars pass."""
    for name, value in values.items():
        _v.real(name, value)


def _positive(**values: float) -> None:
    _real(values)
    _require_finite(**values)
    for name, value in values.items():
        if value <= 0:
            raise ValueError(f"{name} must be positive")


def _nonnegative(**values: float) -> None:
    _real(values)
    _require_finite(**values)
    for name, value in values.items():
        if value < 0:
            raise ValueError(f"{name} must be nonnegative")


def _factors(**values: float) -> None:
    _real(values)
    _require_finite(**values)
    for name, value in values.items():
        if value < 1:
            raise ValueError(f"{name} must be >= 1")


@dataclass(frozen=True)
class LayGeometry:
    """Free-span geometry measured from its upper departure point to touchdown."""

    method: str
    sagbend_radius_m: float
    top_tension_n: float
    top_vertical_force_n: float
    suspended_length_m: float
    touchdown_offset_m: float
    departure_angle_from_horizontal_deg: float
    sagbend_strain: float
    overbend_strain: float | None
    sources: tuple[str, ...]


def lay_geometry(
    *, method: str, outer_diameter_m: float, suspended_height_m: float,
    submerged_weight_n_per_m: float, horizontal_tension_n: float,
    stinger_radius_m: float | None = None,
) -> LayGeometry:
    """Natural catenary with a horizontal tangent at touchdown; no bending EI.

    Surrogate models for the stiffened catenaries (2023), section 3,
    equations (19)-(25): a=H/w,
    T=H+w*h, L=sqrt(h*(h+2*a)), x=a*asinh(L/a), R_min=a,
    epsilon_b=D/(2*R). The latter is also used for the stinger overbend.
    These are equilibrium/curvature identities, with no empirical coefficients.

    ``suspended_height_m`` is seabed to departure point (stinger tip for S-lay,
    tower departure for J-lay). T is at that point, not the S-lay tensioner;
    supported-pipe weight, rollers and friction are excluded. Touchdown offset
    has the same origin; vessel position requires the known departure offset.
    S-lay requires a positive pipe-centreline stinger radius. J-lay has no
    stinger check (None). Steel OD excludes coating; weight includes contents,
    coatings and buoyancy, and must be uniform and positive.
    """
    if method not in ("S-Lay", "J-Lay"):
        raise ValueError("method must be S-Lay or J-Lay")
    _positive(outer_diameter_m=outer_diameter_m,
              suspended_height_m=suspended_height_m,
              submerged_weight_n_per_m=submerged_weight_n_per_m,
              horizontal_tension_n=horizontal_tension_n)
    if method == "S-Lay" and stinger_radius_m is None:
        raise ValueError("stinger_radius_m is required for S-Lay")
    if method == "J-Lay" and stinger_radius_m is not None:
        raise ValueError("stinger_radius_m is not applicable to J-Lay")
    if stinger_radius_m is not None:
        _positive(stinger_radius_m=stinger_radius_m)
    try:
        a = horizontal_tension_n / submerged_weight_n_per_m
        length = math.sqrt(suspended_height_m) * math.sqrt(suspended_height_m + 2 * a)
        top = top_lay_tension(submerged_weight_n_per_m, suspended_height_m, a)
        vertical = submerged_weight_n_per_m * length
        offset = a * math.asinh(length / a)
        sag = bending_strain_from_radius(outer_diameter_m, a)
        over = (bending_strain_from_radius(outer_diameter_m, stinger_radius_m)
                if stinger_radius_m is not None else None)
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("derived catenary is outside numerical range") from exc
    _positive(sagbend_radius_m=a, top_tension_n=top, top_vertical_force_n=vertical,
              suspended_length_m=length, touchdown_offset_m=offset, sagbend_strain=sag)
    if over is not None:
        _positive(overbend_strain=over)
    return LayGeometry(method, a, top, vertical, length, offset,
                       math.degrees(math.atan2(vertical, horizontal_tension_n)),
                       sag, over, (CATENARY_SOURCE,))


@dataclass(frozen=True)
class PressureScreen:
    """Characteristic pressures [Pa] and factored external-pressure utilization."""

    net_external_pressure_pa: float
    applied_ovality: float
    elastic_collapse_pa: float
    plastic_collapse_pa: float
    collapse_pa: float
    propagation_pa: float
    collapse_utilisation: float
    propagation_utilisation: float
    collapse_passes: bool
    propagation_passes: bool
    sources: tuple[str, ...]
    citations: tuple[Citation, ...]


def pressure_screen(
    *, outer_diameter_m: float, wall_thickness_m: float,
    yield_strength_pa: float, youngs_modulus_pa: float, poisson_ratio: float,
    fabrication_factor: float, ovality: float, external_pressure_pa: float,
    minimum_internal_pressure_pa: float, gamma_m: float, gamma_sc: float,
) -> PressureScreen:
    """Reuse DNV pressure helpers with explicit inputs and applicability checks.

    Pipeline Wall Thickness Assessment (2022), equations (14)-(20),
    documents the DNVGL-ST-F101 (2017) method. Sections 5.4.4-5.4.5 are
    assumed pending edition verification.
    Pel=2*E*(t/D)^3/(1-nu^2),
    Pp=2*fy*alpha_fab*t/D; (Pc-Pel)*(Pc^2-Pp^2)=Pc*Pel*Pp*f0*D/t;
    Ppr=35*fy*alpha_fab*(t/D)^2.5. The existing helper supplies the
    coefficients 35 and 2.5; the public paper gives 15 < D/t < 45.
    This wrapper enforces that common range for both reported checks.
    Utilization is (pe-pmin)*gamma_m*gamma_sc/P; <=1 meets that criterion.
    Propagation failure means propagation is possible AFTER buckle initiation;
    the calculation does not determine buckle initiation or arrestor spacing.

    BSEE TAP 434 (2003), "External Overpressure", documents f0>=0.005, applied by
    the existing collapse helper and reported here. Measured ovality is
    (Dmax-Dmin)/D, dimensionless. No dent or bending-induced ovalisation model.
    Use separate calls with the applicable characteristic wall (e.g. t1/t2),
    strength and pressure/factor combination for each governing limit state;
    wall selection, corrosion and temperature derating are caller duties.
    All pressures use one datum; pmin must be sustainable. Internal
    overpressure, lined/clad pipe and current-edition qualification are excluded.
    """
    outer_diameter_m = _v.positive("outer_diameter_m", outer_diameter_m)
    wall_thickness_m = _v.positive("wall_thickness_m", wall_thickness_m)
    yield_strength_pa = _v.positive("yield_strength_pa", yield_strength_pa)
    youngs_modulus_pa = _v.positive("youngs_modulus_pa", youngs_modulus_pa)
    fabrication_factor = _v.positive("fabrication_factor", fabrication_factor)
    ovality = _v.non_negative("ovality", ovality)
    external_pressure_pa = _v.non_negative("external_pressure_pa", external_pressure_pa)
    minimum_internal_pressure_pa = _v.non_negative("minimum_internal_pressure_pa", minimum_internal_pressure_pa)
    poisson_ratio = _v.finite("poisson_ratio", poisson_ratio)
    gamma_m = _v.finite("gamma_m", gamma_m)
    gamma_sc = _v.finite("gamma_sc", gamma_sc)
    _factors(gamma_m=gamma_m, gamma_sc=gamma_sc)
    if not -1 < poisson_ratio < 0.5:
        raise ValueError("poisson_ratio must satisfy -1 < nu < 0.5")
    if fabrication_factor > 1:
        raise ValueError("fabrication_factor must be <= 1")
    if ovality >= 1:
        raise ValueError("ovality must be < 1")
    ratio = outer_diameter_m / wall_thickness_m
    if not 15 + math.ulp(15.) < ratio < 45 - math.ulp(45.):
        raise ValueError("pressure screen requires 15 < D/t < 45")
    net = external_pressure_pa - minimum_internal_pressure_pa
    if net < 0:
        raise ValueError("internal overpressure is outside this screen")
    citations = _validated_citations(_PRESSURE_CITATIONS)
    try:
        pel = elastic_collapse_pressure(outer_diameter_m, wall_thickness_m,
                                        youngs_modulus_pa, poisson_ratio)
        pp = plastic_collapse_pressure(outer_diameter_m, wall_thickness_m,
                                      yield_strength_pa, fabrication_factor)
        pc = collapse_pressure(outer_diameter_m, wall_thickness_m, yield_strength_pa,
                               youngs_modulus_pa, ovality, poisson_ratio, fabrication_factor)
        ppr = propagation_pressure(outer_diameter_m, wall_thickness_m,
                                   yield_strength_pa, fabrication_factor)
        _positive(elastic_collapse_pa=pel, plastic_collapse_pa=pp,
                  collapse_pa=pc, propagation_pa=ppr)
        uc = net / pc * gamma_m * gamma_sc
        up = net / ppr * gamma_m * gamma_sc
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("derived pressures are outside numerical range") from exc
    _nonnegative(collapse_utilisation=uc, propagation_utilisation=up)
    # The helper's documented imperfection floor is exposed, never hidden.
    return PressureScreen(
        net,
        max(ovality, MINIMUM_OVALITY),
        pel,
        pp,
        pc,
        ppr,
        uc,
        up,
        within_limit(uc, 1),
        within_limit(up, 1),
        (PRESSURE_SOURCE, OVALITY_SOURCE),
        citations,
    )


@dataclass(frozen=True)
class DisplacementCheck:
    """External-pressure strain interaction; acceptance criterion U <= 1."""

    strain_term: float
    pressure_term: float
    utilisation: float
    passes: bool
    sources: tuple[str, ...]
    citations: tuple[Citation, ...]


def displacement_controlled_check(
    *, design_compressive_strain: float, characteristic_strain_capacity: float,
    gamma_e: float, net_external_pressure_pa: float, collapse_pressure_pa: float,
    gamma_m: float, gamma_sc: float, interaction_exponent: float,
    displacement_controlled: bool,
) -> DisplacementCheck:
    """Evaluate a supplied external-pressure displacement-control design basis.

    The locators in DNV-OS-F101 (2013), Sec. 5 D, and Anchor Damage Assessment
    of Subsea Pipelines (2015), p. 57, equation (41), are assumed pending
    verification. The displacement-controlled interaction is
    U=(epsilon_Sd*gamma_e/epsilon_c)^q + (pe-pmin)*gamma_m*gamma_sc/Pc <=1.
    The published interaction uses q=0.8. q, epsilon_c and every factor are
    required, with no implied DNV-ST-F101 (2021 or later) capacity selection.
    Obtain and independently qualify these inputs for the governing edition,
    D/t, weld, material, pressure regime and wall before design use.

    epsilon_Sd is FACTORED net longitudinal compressive strain (fraction,
    positive compression), including bending and direct axial strain. Effective
    catenary tension is not wall force and is not converted to strain here.
    Pass True only after establishing displacement control for the section.
    A free sagbend may require load-controlled checks instead; this function
    cannot establish that classification. Zero net pressure is permitted;
    internal-overpressure and tensile-fracture checks are outside scope.
    """
    if displacement_controlled is not True:
        raise ValueError("displacement_controlled must be explicitly True")
    _nonnegative(design_compressive_strain=design_compressive_strain,
                 net_external_pressure_pa=net_external_pressure_pa)
    _positive(characteristic_strain_capacity=characteristic_strain_capacity,
              collapse_pressure_pa=collapse_pressure_pa,
              interaction_exponent=interaction_exponent)
    _factors(gamma_e=gamma_e, gamma_m=gamma_m, gamma_sc=gamma_sc)
    if characteristic_strain_capacity >= 1 or design_compressive_strain >= 1:
        raise ValueError("strain inputs must be fractions smaller than 1")
    citations = _validated_citations(_INTERACTION_CITATIONS)
    try:
        strain = (design_compressive_strain / characteristic_strain_capacity * gamma_e
                  ) ** interaction_exponent
        pressure = net_external_pressure_pa / collapse_pressure_pa * gamma_m * gamma_sc
        utilisation = strain + pressure
    except OverflowError as exc:
        raise ValueError("derived utilisation is outside numerical range") from exc
    _nonnegative(strain_term=strain, pressure_term=pressure, utilisation=utilisation)
    return DisplacementCheck(strain, pressure, utilisation, within_limit(utilisation, 1),
                             (INTERACTION_SOURCE,), citations)


@dataclass(frozen=True)
class ARCableTension:
    """A&R cable top demand [N]; no winch, cable or rigging capacity implied."""

    static_top_tension_n: float
    design_top_tension_n: float
    top_vertical_force_n: float
    sources: tuple[str, ...]


def ar_cable_tension(
    *, horizontal_end_force_n: float, downward_end_force_n: float,
    suspended_cable_length_m: float, cable_submerged_weight_n_per_m: float,
    submerged_head_weight_n: float, dynamic_factor: float,
) -> ARCableTension:
    """A&R cable force balance for a specified suspended configuration.

    Derived from Surrogate models for the stiffened catenaries (2023),
    equations (10)-(11), vertical force balance
    and resultant tension: Vtop=Vend+w_c*Lc+Whead, Ttop=hypot(Hend,Vtop).
    Here the lower-end pipe force replaces the zero-end-force boundary in (10).
    Tdesign=dynamic_factor*Ttop is a declared screening envelope, not a
    standard DAF or a time-domain solution; supply dynamic_factor >=1.
    H_end and downward V_end are pipe loads ON the cable, excluding the
    separately supplied head weight. Supply the A&R-stage pipe configuration,
    not the original lay configuration. Lc is actual suspended cable length,
    excluding cable resting on seabed. Its geometric compatibility with the
    lower force and endpoints is a caller duty. Uniform nonnegative wet cable
    weight, no current drag, seabed friction, sheaves, snap loads or buoyant head.
    Compare design demand with separately qualified cable/winch/rigging limits.
    """
    horizontal_end_force_n = _v.non_negative("horizontal_end_force_n", horizontal_end_force_n)
    downward_end_force_n = _v.non_negative("downward_end_force_n", downward_end_force_n)
    cable_submerged_weight_n_per_m = _v.non_negative("cable_submerged_weight_n_per_m", cable_submerged_weight_n_per_m)
    submerged_head_weight_n = _v.non_negative("submerged_head_weight_n", submerged_head_weight_n)
    suspended_cable_length_m = _v.positive("suspended_cable_length_m", suspended_cable_length_m)
    dynamic_factor = _v.finite("dynamic_factor", dynamic_factor)
    _factors(dynamic_factor=dynamic_factor)
    vertical = (downward_end_force_n + submerged_head_weight_n
                + cable_submerged_weight_n_per_m * suspended_cable_length_m)
    static = math.hypot(horizontal_end_force_n, vertical)
    design = dynamic_factor * static
    _nonnegative(top_vertical_force_n=vertical, static_top_tension_n=static,
                 design_top_tension_n=design)
    return ARCableTension(static, design, vertical, (CATENARY_SOURCE,))
