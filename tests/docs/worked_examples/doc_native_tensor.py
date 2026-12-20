"""Worked examples of docs/domains/ansys/native-tensor-audit.md, run on the current code (#5416)."""

import sys
import json
import subprocess
import os

DOCUMENT = "docs/domains/ansys/native-tensor-audit.md"


STATED = {
    "raw_evidence": "COMPLETE",
    "raw_abs_trace_mpa": "60.0",
    "linearized_face_abs_trace_mpa": "30.0",
    "raw_von_mises_mpa": "0.0",
    "raw_trace_criterion": "NON_PASS",
    "face_trace_criterion": "PASS",
    "design_code_acceptance": "NOT_EVALUATED",
}


def cases():
    out = subprocess.run(
        [sys.executable, "examples/ansys/native_tensor_audit.py"],
        capture_output=True,
        text=True,
        cwd=".",
        env={**os.environ, "PYTHONPATH": "src"},
    )
    print(out.stdout[-2000:], out.stderr[-2000:])
    got = json.loads(out.stdout)
    return [
        {"label": k, "stated": v, "computed": got.get(k), "tolerance": 0}
        for k, v in STATED.items()
    ]
