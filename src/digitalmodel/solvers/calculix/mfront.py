"""MFront behaviours in the CalculiX chain: spike helpers (#3862).

MFront (TFEL) compiles a behaviour into a shared library. CalculiX loads it
for a material named ``@<LIBRARY>_<FUNCTION>`` only when ccx was built with
the ``Makefile_MFront`` shipped in the CalculiX sources (TFEL "CalculiX
interface" page; external behaviours supported since CalculiX 2.12). The
material then takes its constants from ``*USER MATERIAL`` and its state
variables from ``*DEPVAR`` (see ``INPWriter.add_user_material``).

``linear_hardening_stress`` is the analytic reference for a single-element
uniaxial tension check of an isotropic linear-hardening behaviour.
"""

from __future__ import annotations

import os
import re
import shutil
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import non_negative, non_negative_values, positive


def is_mfront_available() -> bool:
    """True when the ``mfront`` code generator is on PATH."""
    return shutil.which("mfront") is not None


def ccx_loads_external_behaviours(ccx: str | Path) -> bool:
    """True when ccx can call ``dlopen``, which ``Makefile_MFront`` adds.

    ``Makefile_MFront`` builds a thin ``ccx`` executable linked against
    ``libccx_<version>_helfer.so``, and the loader call sits in that library.
    So the executable is checked first, then each ``libccx*.so`` it names,
    looked up in the ``LD_LIBRARY_PATH`` folders and then the executable's
    own folder; a library that cannot be found counts as no loader.
    A plain ccx build has no dynamic loader call and cannot open an MFront library.
    """
    path = Path(ccx)
    data = path.read_bytes()
    if b"dlopen" in data:
        return True
    folders = [Path(p) for p in os.environ.get("LD_LIBRARY_PATH", "").split(":") if p]
    folders.append(path.parent)
    for name in set(re.findall(rb"libccx[\w.-]*?\.so[\w.]*", data)):
        for folder in folders:
            lib = folder / name.decode()
            if lib.is_file():
                if b"dlopen" in lib.read_bytes():
                    return True
                break  # the loader takes the first match
    return False


def mfront_material_name(library: str, function: str) -> str:
    """Return the native CalculiX interface material name ``@LIBRARY_FUNCTION``.

    ``library`` is the library base name without ``lib`` and ``.so``. Both parts
    are upper-cased (TFEL CalculiX interface). The underscore separates the two
    parts, so each part must be letters and digits, starting with a letter.
    """
    parts = []
    for label, value in (("library", library), ("function", function)):
        if not isinstance(value, str) or not re.fullmatch(r"[A-Za-z][A-Za-z0-9]*", value):
            raise ValueError(f"MFront {label} must be letters and digits, got {value!r}")
        parts.append(value.upper())
    return "@" + "_".join(parts)


def linear_hardening_stress(
    strain, youngs_modulus: float, yield_stress: float, hardening_modulus: float
) -> np.ndarray:
    """Uniaxial stress for monotonic tension with linear isotropic hardening.

    Small strain, rate independent, von Mises yield:
    ``sigma = E eps`` up to ``eps_y = s0 / E``, then
    ``sigma = s0 + E H / (E + H) (eps - eps_y)``, where ``H`` is the slope of
    stress against equivalent plastic strain (``H = 0`` is perfect plasticity).

    Domain: ``strain`` a non-empty array of finite values at least zero;
    ``E`` and ``s0`` finite and positive; ``H`` finite and at least zero.
    Stress takes the unit of ``E``, ``s0`` and ``H``.
    """
    eps = non_negative_values("strain", strain)
    if eps.size == 0:
        raise ValueError("strain must hold at least one value")
    e = positive("youngs_modulus", youngs_modulus)
    s0 = positive("yield_stress", yield_stress)
    h = non_negative("hardening_modulus", hardening_modulus)
    eps_y = s0 / e
    return np.where(eps <= eps_y, e * eps, s0 + e * h / (e + h) * (eps - eps_y))
