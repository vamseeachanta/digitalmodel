"""Worked examples of docs/examples/mooring-explicit-factor-check.md, run on the current code (#5416)."""

from unittest.mock import patch
from digitalmodel.orcaflex.mooring_design import (
    MOORING_MATERIAL_LIBRARY,
    MooringLineDesign,
    MooringLineSegment,
    MooringMaterialProperties,
    SegmentMaterial,
)

DOCUMENT = "docs/examples/mooring-explicit-factor-check.md"


MBL = {"audit_high_mbl": 2000.0, "audit_mid_mbl": 1000.0, "audit_low_mbl": 500.0}


def raw(t):
    lib = {
        k: MooringMaterialProperties(
            material=SegmentMaterial.CHAIN_R4,
            nominal_diameter=10.0,
            mass_per_unit_length=1.0,
            submerged_weight=1.0,
            mbl=m,
            axial_stiffness=10000.0,
            cd_normal=1.0,
        )
        for k, m in MBL.items()
    }
    with patch.dict(MOORING_MATERIAL_LIBRARY, lib, clear=True):
        d = MooringLineDesign(
            segments=[MooringLineSegment(material_key=k, length=1.0) for k in MBL],
            safety_factor_intact=2.0,
            safety_factor_damaged=3.0,
        )
        return d.check_mbl(max_tension_kn=t)


def cases():
    out = []
    for t in (400.0, 1000.0, 1600.0):
        r = raw(t)
        for k, m in MBL.items():
            out.append(
                {
                    "label": f"{t:.0f} kN {k}",
                    "stated": t / m,
                    "computed": r[k],
                    "tolerance": 0.05,
                }
            )
    return out
