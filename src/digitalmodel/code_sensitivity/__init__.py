"""Code choice as an input: the spread of one result across the codes a module holds.

    from digitalmodel.code_sensitivity import code_sensitivity
    code_sensitivity("pressure_containment", {...}, "API RP 1111")

It compares codes on one case; it does not say which code to use.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import CodeEntry, CodeRun, ModuleEntry, NotAvailable, OtherCode, Step, run_module
from .registry import PENDING, REGISTRY

__all__ = ["code_sensitivity", "REGISTRY", "PENDING", "CodeEntry", "CodeRun", "ModuleEntry", "NotAvailable",
           "OtherCode", "Step"]


def code_sensitivity(module: str, inputs: Mapping[str, Any], code: str) -> dict[str, Any]:
    """Run ``inputs`` through every code of ``module`` and compare each with ``code``.

    Returns per code: value and verdict, ratio to the chosen code, the steps that
    differ and the largest of them, and whether the verdict differs; plus the
    lowest, highest and most onerous comparable code. Codes that answer another
    question are listed with the reason and left out of the spread.
    """
    if module not in REGISTRY:
        raise ValueError(f"unknown module {module!r}; registered: {sorted(REGISTRY)}")
    return run_module(REGISTRY[module], inputs, code)
