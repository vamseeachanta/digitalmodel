#!/usr/bin/env python3
"""
ABOUTME: Foundational CFD validation case #1166 — 2D laminar flow past a
circular cylinder at Re=100 (Karman vortex street), validated against the
canonical drag coefficient and Strouhal number. Pure analytical reference
values/functions live here with no OpenFOAM dependency; the case builder
reuses the existing transient single-phase (pimpleFoam) VIV path.

Source / citation
-----------------
- Williamson, C.H.K. (1996). "Vortex dynamics in the cylinder wake."
  Annu. Rev. Fluid Mech. 28.
- Henderson, R.D. (1995). "Details of the drag curve near the onset of vortex
  shedding." Phys. Fluids 7, 2102-2104. doi:10.1063/1.868459
- Qu, L., Norberg, C., Davidson, L., Peng, S.-H., Wang, F. (2013). "Quantitative
  numerical analysis of flow past a circular cylinder at Reynolds number between
  50 and 200." J. Fluids Struct. 39, 347-370 (Table 2, case D9: Cd 1.319,
  rms Cl 0.2253, St 0.1648).
- Williamson's St-Re fit (Annu. Rev. Fluid Mech. 28, p. 494, Fig. 7a) gives
  St = 0.1643 at Re = 100.
- Three-grid OpenFOAM v2606 run record with grid uncertainty:
  docs/domains/cfd/runs/vs-01-cylinder-re100/README.md
- OpenFOAM tutorials: incompressible transient pimpleFoam cylinder; community
  canonical case (wolfdynamics "Flow around a cylinder"):
  https://www.wolfdynamics.com/wiki/tut_2D_cylinder.pdf

Validation gate (#1166): mean drag coefficient Cd in 1.33-1.37 (target 1.35,
within ~5%) and Strouhal St ~= 0.164 (within ~5%) from the lift-force FFT.
"""

from __future__ import annotations

import math
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, Tuple

from ..case_builder import _FOOTER, OpenFOAMCaseBuilder, _foam_header
from ..marine_solvers import VIVSetup
from ..models import DomainConfig, TurbulenceModel, TurbulenceType
from .cylinder_mesh import (
    render_cylinder_block_mesh,
    render_cylinder_fields,
    render_force_functions,
    render_wake_perturbation,
)

# Validation tolerance for the Re=100 cylinder known-answer gate (~5%).
CYLINDER_TOLERANCE = 0.05

# Literature reference values at Re=100.
CYLINDER_RE100_CD = 1.35  # mean drag coefficient (target centre of 1.33-1.37)
CYLINDER_RE100_CD_RANGE: Tuple[float, float] = (1.33, 1.37)
CYLINDER_RE100_STROUHAL = 0.164  # Strouhal number St = f*D/U

# Density written to the forces object; the solve test uses the same value.
_WATER_DENSITY = 1000.0


# ---------------------------------------------------------------------------
# Pure analytical reference functions (no OpenFOAM dependency)
# ---------------------------------------------------------------------------


def cylinder_reference_cd() -> float:
    """Reference mean drag coefficient for the Re=100 cylinder (1.35)."""
    return CYLINDER_RE100_CD


def cylinder_reference_strouhal() -> float:
    """Reference Strouhal number for the Re=100 cylinder (0.164)."""
    return CYLINDER_RE100_STROUHAL


def strouhal_number(
    shedding_frequency: float, diameter: float, velocity: float
) -> float:
    """Strouhal number ``St = f*D/U``.

    Args:
        shedding_frequency: Vortex-shedding frequency f (Hz).
        diameter: Cylinder diameter D (m, > 0).
        velocity: Free-stream velocity U (m/s, > 0).

    Returns:
        Non-dimensional Strouhal number.

    Raises:
        ValueError: If ``diameter`` or ``velocity`` is not positive.
    """
    # #5364: refuse NaN and values with no physical meaning.
    v = float(shedding_frequency)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"shedding_frequency must be finite and > 0, got {shedding_frequency!r}")
    if diameter <= 0.0:
        raise ValueError(f"diameter must be positive, got {diameter}")
    if velocity <= 0.0:
        raise ValueError(f"velocity must be positive, got {velocity}")
    return shedding_frequency * diameter / velocity


def shedding_frequency(
    strouhal: float, velocity: float, diameter: float
) -> float:
    """Vortex-shedding frequency ``f = St*U/D`` (Hz).

    Args:
        strouhal: Strouhal number.
        velocity: Free-stream velocity U (m/s).
        diameter: Cylinder diameter D (m, > 0).

    Returns:
        Shedding frequency (Hz).

    Raises:
        ValueError: If ``diameter`` is not positive.
    """
    # #5364: refuse NaN and values with no physical meaning.
    v = float(strouhal)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"strouhal must be finite and > 0, got {strouhal!r}")
    v = float(velocity)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"velocity must be finite and > 0, got {velocity!r}")
    if diameter <= 0.0:
        raise ValueError(f"diameter must be positive, got {diameter}")
    return strouhal * velocity / diameter


# ---------------------------------------------------------------------------
# Case configuration + builder
# ---------------------------------------------------------------------------


@dataclass
class CylinderConfig:
    """Small config for the Re=100 laminar cylinder validation case.

    The inlet velocity is derived from the target Reynolds number, diameter
    and viscosity. The builder writes the configured viscosity explicitly.

    Attributes:
        reynolds: Target diameter Reynolds number ``U*D/nu`` (100 for the gate).
        diameter: Cylinder diameter D (m).
        nu: Kinematic viscosity (m^2/s).
        name: Case directory name.
    """

    reynolds: float = 100.0
    diameter: float = 0.1
    nu: float = 1.0e-6
    name: str = "validation_cylinder_re100"

    @property
    def free_stream_velocity(self) -> float:
        """Free-stream velocity U = Re * nu / D (m/s), finite and positive."""
        for name in ("reynolds", "nu", "diameter"):
            value = getattr(self, name)
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and positive")
        velocity = self.reynolds * self.nu / self.diameter
        if not math.isfinite(velocity) or velocity <= 0:
            raise ValueError("reynolds, nu and diameter must yield finite positive velocity")
        return velocity

    def expected_shedding_frequency(self) -> float:
        """Expected vortex-shedding frequency f = St*U/D (Hz)."""
        return shedding_frequency(
            CYLINDER_RE100_STROUHAL, self.free_stream_velocity, self.diameter
        )


def build_cylinder_case(
    config: CylinderConfig | None = None,
    parent_dir: Path | str = ".",
) -> Path:
    """Generate the Re=100 laminar cylinder-in-crossflow case directory.

    Reuses :class:`VIVSetup` (transient single-phase ``pimpleFoam`` — the
    riser/cylinder cross-flow path) and forces a laminar closure, which is the
    correct closure at Re=100. No new CaseType is introduced: the routing layer
    owns the enum, so we reuse ``CaseType.VIV`` (see #1166). The generic
    box mesh and fields are then replaced (#4274 item 44) by the coarse VS-01
    O-grid round a ``cylinder`` wall patch, one cell deep with ``empty``
    ends, and the controlDict gains ``forces`` and ``forceCoeffs`` function
    objects on that patch (water, rho = 1000 kg/m^3, Aref = D x D). A
    ``system/setFieldsDict`` gives part of the near wake a transverse
    velocity so that shedding starts early; run ``setFields`` to apply it.

    Args:
        config: Cylinder configuration; defaults to ``CylinderConfig()``.
        parent_dir: Directory under which the case directory is created.

    Returns:
        Path to the generated case directory (contains ``system/``,
        ``constant/`` and ``0/``).
    """
    config = config or CylinderConfig()

    setup = VIVSetup(
        current_speed=config.free_stream_velocity,
        name=config.name,
    )
    case = setup.case

    # Laminar closure at Re=100 (Karman vortex street, pre-transition wake).
    case.turbulence_model = TurbulenceModel(TurbulenceType.LAMINAR)

    # A wake-resolving 2D-style domain around the cylinder, one cell deep in z.
    d = config.diameter
    case.domain = DomainConfig(
        min_coords=[-8.0 * d, -8.0 * d, 0.0],
        max_coords=[24.0 * d, 8.0 * d, d],
        n_cells=[160, 80, 1],
    )

    # Resolve several shedding periods so the lift FFT has a clean peak.
    frequency = config.expected_shedding_frequency()
    if not math.isfinite(frequency) or frequency <= 0:
        raise ValueError("reynolds, nu and diameter must yield finite positive shedding frequency")
    period = 1.0 / frequency
    case.solver_config.end_time = 30.0 * period
    case.solver_config.delta_t = period / 200.0
    case.solver_config.write_interval = 50
    for name in ("end_time", "delta_t"):
        value = getattr(case.solver_config, name)
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"reynolds, nu and diameter must yield finite positive {name}")

    case.metadata.update(_provenance(config))

    builder = OpenFOAMCaseBuilder(case)
    case_dir = builder.build(Path(parent_dir))
    # The generic builder has a fixed water template. Bind this case's nu
    # without changing that builder's public API or other case types.
    transport = case_dir / "constant" / "transportProperties"
    content, count = re.subn(
        r"^nu\s+[^;]+;", f"nu              {config.nu};",
        transport.read_text(), flags=re.MULTILINE,
    )
    if count != 1:
        raise ValueError("nu: expected one generated transportProperties entry")
    transport.write_text(content)

    # #4274 item 44: a cylinder body, matching fields and its force history.
    velocity = config.free_stream_velocity
    (case_dir / "system" / "blockMeshDict").write_text(
        _foam_header("dictionary", "blockMeshDict")
        + render_cylinder_block_mesh(config.diameter) + _FOOTER
    )
    for field, (cls, body) in render_cylinder_fields(velocity).items():
        (case_dir / "0" / field).write_text(_foam_header(cls, field) + body + _FOOTER)
    # Run with OpenFOAMRunConfig(run_set_fields=True) to apply it.
    (case_dir / "system" / "setFieldsDict").write_text(
        _foam_header("dictionary", "setFieldsDict")
        + render_wake_perturbation(config.diameter, velocity) + _FOOTER
    )
    control = case_dir / "system" / "controlDict"
    text = control.read_text()
    if "functions" in text:
        raise ValueError("controlDict: unexpected functions block from the builder")
    footer_at = text.rindex(_FOOTER)
    functions = render_force_functions(config.diameter, velocity, _WATER_DENSITY)
    control.write_text(text[:footer_at] + functions + text[footer_at:])
    return case_dir


def _provenance(config: CylinderConfig) -> Dict[str, Any]:
    """Provenance metadata stamped into the case for traceability."""
    return {
        "validation_case": "cylinder_re100",
        "issue": "#1166",
        "reference": "Williamson (1996); Henderson (1995); Qu et al. (2013)",
        "citations": [
            "Williamson, C.H.K. (1996), Vortex dynamics in the cylinder "
            "wake, Annu. Rev. Fluid Mech. 28, 477-539",
            "Henderson, R.D. (1995), Details of the drag curve near the onset "
            "of vortex shedding, Phys. Fluids 7, 2102-2104",
            "Qu, L. et al. (2013), J. Fluids Struct. 39, 347-370, Table 2 case D9",
            "docs/domains/cfd/runs/vs-01-cylinder-re100/README.md",
            "https://www.wolfdynamics.com/wiki/tut_2D_cylinder.pdf",
        ],
        "reynolds": config.reynolds,
        "diameter_m": config.diameter,
        "nu_m2_s": config.nu,
        "free_stream_velocity_m_s": config.free_stream_velocity,
        "tolerance": CYLINDER_TOLERANCE,
        "known_answers": {
            "mean_cd": CYLINDER_RE100_CD,
            "cd_range": list(CYLINDER_RE100_CD_RANGE),
            "strouhal": CYLINDER_RE100_STROUHAL,
            "expected_shedding_frequency_hz": (
                config.expected_shedding_frequency()
            ),
        },
    }
