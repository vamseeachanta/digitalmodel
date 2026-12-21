"""Worked examples of docs/domains/orcawave/slow-drift-input-validation.md, run on the current code (#5416)."""

# docs/domains/orcawave/slow-drift-input-validation.md lines 94-142.
import numpy as np
from digitalmodel.orcawave.drift_forces import (
    MeanDriftCoefficients,
    QTFMatrix,
    full_qtf_slowly_varying,
    newman_approximation,
)

DOCUMENT = "docs/domains/orcawave/slow-drift-input-validation.md"


def cases():
    omega = np.array([1.0, 2.0, 3.0])
    spectrum = np.array([1.0, 2.0, 1.0])
    d = [1.0, 2.0, 3.0]
    coef = MeanDriftCoefficients(
        heading_deg=0,
        frame="x_forward_y_port_z_up",
        heading_convention="from_clockwise_bow",
        frequencies_rad_s=omega.tolist(),
        surge_kn_m2=d,
        sway_kn_m2=d,
        yaw_knm_m2=d,
    )
    qtf = QTFMatrix(
        dof="surge",
        heading_deg=0,
        frequencies_rad_s=omega.tolist(),
        real_part=[[1, 1.5, 2], [1.5, 2, 2.5], [2, 2.5, 3]],
        imag_part=np.zeros((3, 3)).tolist(),
    )
    psd = newman_approximation(coef, spectrum, omega)
    std = full_qtf_slowly_varying(qtf, spectrum, omega)
    return [
        dict(
            label="PSD[1] (hand 136)",
            stated=136.0,
            computed=float(psd[1]),
            tolerance=0.5,
        ),
        dict(
            label="PSD[2] (hand 32)", stated=32.0, computed=float(psd[2]), tolerance=0.5
        ),
        dict(
            label="Newman variance kN2",
            stated=168.0,
            computed=float(psd.sum() * 1.0),
            tolerance=0.05,
        ),
        dict(label="full-QTF std kN", stated=13.0, computed=float(std), tolerance=0.05),
    ]
