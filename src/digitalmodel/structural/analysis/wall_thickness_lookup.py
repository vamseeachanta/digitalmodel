# ABOUTME: 50x50 moment-tension allowable lookup table generator for multi-code comparison
# ABOUTME: Generates CSV with utilisation and allowable status across M-T grid for all codes

"""50x50 Moment-Tension Allowable Lookup Table Generator.

Generates a grid of (moment, tension) combinations, runs the combined loading
check for each design code, and outputs a CSV with utilisation values.
"""

from __future__ import annotations

import logging
from collections.abc import Collection
from dataclasses import dataclass, field, replace
from pathlib import Path
from typing import List, Optional

import numpy as np
import pandas as pd

from digitalmodel.common.validate import non_negative, positive
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
    WallThicknessAnalyzer,
)
from digitalmodel.structural.analysis.wall_thickness_codes import CODE_REGISTRY

logger = logging.getLogger(__name__)


def _validated_pipe(geometry, material):
    """Reapply constructor checks to mutable pipe data at the point of use."""
    if not isinstance(geometry, PipeGeometry):
        raise ValueError("geometry must be a PipeGeometry")
    if not isinstance(material, PipeMaterial):
        raise ValueError("material must be a PipeMaterial")
    return replace(geometry), replace(material)


def _validate_grid_inputs(geometry, material, codes, safety_class, **steps):
    """Reject incomplete comparisons before computing grid bounds or traces."""
    pipe = _validated_pipe(geometry, material)
    if not isinstance(safety_class, SafetyClass):
        raise ValueError("safety_class must be a SafetyClass")
    if not isinstance(codes, Collection) or len(codes) == 0:
        raise ValueError("codes must be a nonempty collection")
    if any(not isinstance(c, DesignCode) or c not in CODE_REGISTRY for c in codes):
        raise ValueError("codes must contain registered DesignCode values")
    for name, count in steps.items():
        # positive() refuses bool, timedelta64 and datetime64 before the
        # integer test; np.timedelta64 subclasses np.signedinteger.
        try:
            positive(name, count)
        except TypeError as exc:
            raise ValueError(f"{name} must be a positive integer") from exc
        if not isinstance(count, (int, np.integer)):
            raise ValueError(f"{name} must be a positive integer")
    return pipe


@dataclass
class LookupConfig:
    """Configuration for the M-T lookup table generation."""

    geometry: PipeGeometry
    material: PipeMaterial
    internal_pressure: float = 0.0
    external_pressure: float = 0.0
    safety_class: SafetyClass = SafetyClass.MEDIUM
    codes: List[DesignCode] = field(default_factory=lambda: list(CODE_REGISTRY.keys()))
    n_moment_steps: int = 50
    n_tension_steps: int = 50


class MTLookupGenerator:
    """Generate 50x50 moment-tension utilisation lookup tables.

    For each code, computes the plastic moment (M_p) and plastic tension (S_p)
    capacities, creates a grid from 0 to M_p / S_p, and evaluates the full
    analysis at each grid point. The result is a DataFrame with columns for
    each code's utilisation and allowable status. Codes whose checks do not
    evaluate moment and tension report NaN utilisation and ``False``
    allowable at every point with nonzero moment or tension.
    """

    def __init__(self, config: LookupConfig):
        self.config = config

    def generate(self) -> pd.DataFrame:
        """Generate the M-T lookup table.

        Returns:
            DataFrame with columns: moment_kNm, tension_kN, and for each code:
            util_{code}, allowable_{code}.
        """
        cfg = self.config
        geometry, material = _validate_grid_inputs(
            cfg.geometry, cfg.material, cfg.codes, cfg.safety_class,
            n_moment_steps=cfg.n_moment_steps, n_tension_steps=cfg.n_tension_steps,
        )
        # Subtract pressures as floats so unsigned measurements cannot wrap.
        internal_pressure = non_negative("internal_pressure", cfg.internal_pressure)
        external_pressure = non_negative("external_pressure", cfg.external_pressure)

        # Determine grid bounds from maximum capacities across codes
        max_M_p = 0.0
        max_S_p = 0.0
        for code in cfg.codes:
            strategy = CODE_REGISTRY[code]()
            M_p = strategy.compute_plastic_moment(geometry, material)
            S_p = strategy.compute_plastic_tension(geometry, material)
            max_M_p = max(max_M_p, M_p)
            max_S_p = max(max_S_p, S_p)

        if max_M_p <= 0 or max_S_p <= 0:
            return pd.DataFrame()

        moments = np.linspace(0, max_M_p, cfg.n_moment_steps)
        tensions = np.linspace(0, max_S_p, cfg.n_tension_steps)

        rows = []
        factors = DesignFactors(safety_class=cfg.safety_class)

        for m_val in moments:
            for t_val in tensions:
                row = {
                    "moment_kNm": m_val / 1e3,
                    "tension_kN": t_val / 1e3,
                }

                loads = DesignLoads(
                    internal_pressure=internal_pressure,
                    external_pressure=external_pressure,
                    bending_moment=m_val,
                    effective_tension=t_val,
                )

                for code in cfg.codes:
                    analyzer = WallThicknessAnalyzer(
                        geometry=geometry,
                        material=material,
                        loads=loads,
                        factors=factors,
                        code=code,
                    )
                    result = analyzer.perform_analysis()

                    code_key = code.value.replace("-", "_").replace(".", "_")
                    # A pressure-only code does not evaluate this (M, T)
                    # point: utilisation is NaN and it is never allowable.
                    row[f"util_{code_key}"] = (
                        float("nan") if result.unevaluated_loads else result.max_utilisation
                    )
                    row[f"allowable_{code_key}"] = result.is_safe

                rows.append(row)

        df = pd.DataFrame(rows)
        logger.info(
            "M-T lookup generated: %d rows, %d codes, grid %dx%d",
            len(df), len(cfg.codes), cfg.n_moment_steps, cfg.n_tension_steps,
        )
        return df

    def to_csv(self, output_path: str) -> str:
        """Generate the lookup table and write to CSV.

        Args:
            output_path: File path for the CSV output.

        Returns:
            The output path string.
        """
        df = self.generate()
        path = Path(output_path)
        path.parent.mkdir(parents=True, exist_ok=True)
        df.to_csv(path, index=False)
        logger.info("Lookup CSV written to %s", output_path)
        return str(path)
