"""Child process for ``py_pile.solve_py_pile``: builds and solves the OpenSees model.

OpenSees keeps one global model per process, and building one means wiping
whatever is there. Running the solve here leaves the caller's model,
analysis objects and recorders untouched. Reads the model as JSON on stdin and
writes one ``RESULT`` line of JSON on stdout. Imports only the standard
library and openseespy.
"""

import json
import sys

RESULT = "PY_PILE_RESULT "


def _solve(job):
    import openseespy.opensees as ops

    z, n = job["z"], len(job["z"]) - 1
    ops.wipe()
    ops.model("basic", "-ndm", 2, "-ndf", 3)
    ops.geomTransf("Linear", 1)
    for i, x in enumerate(z, start=1):
        ops.node(i, x, 0.0)
        ops.fix(i, 1, 0, 0)
    for e in range(1, n + 1):
        ops.element("elasticBeamColumn", e, e, e + 1, 1.0, job["EI"], 1.0, 1)
    for i, strain, stress in job["springs"]:
        anchor, tag = n + 2 + i, n + 1 + i
        ops.node(anchor, z[i], 0.0)
        ops.fix(anchor, 1, 1, 1)
        ops.uniaxialMaterial("ElasticMultiLinear", tag, 0.0, "-strain", *strain, "-stress", *stress)
        ops.element("zeroLength", tag, anchor, i + 1, "-mat", tag, "-dir", 2)
    ops.timeSeries("Linear", 1)
    ops.pattern("Plain", 1, 1)
    ops.load(1, 0.0, job["shear"], job["moment"])
    ops.system("BandGeneral")
    ops.numberer("RCM")
    ops.constraints("Plain")
    ops.test("NormDispIncr", job["tol"], job["iterations"])
    ops.algorithm("Newton")
    ops.integrator("LoadControl", 1.0 / job["steps"])
    ops.analysis("Static")
    if ops.analyze(job["steps"]) != 0:
        return {"error": "converge"}
    return {"deflection": [ops.nodeDisp(i, 2) for i in range(1, n + 2)],
            "rotation": [ops.nodeDisp(i, 3) for i in range(1, n + 2)]}


def main():
    try:
        out = _solve(json.load(sys.stdin))
    except ImportError as exc:
        out = {"error": "import", "message": str(exc)}
    except Exception as exc:  # reported to the parent, which raises RuntimeError
        out = {"error": "opensees", "message": f"{type(exc).__name__}: {exc}"}
    sys.stdout.write("\n" + RESULT + json.dumps(out) + "\n")
    sys.stdout.flush()


if __name__ == "__main__":
    main()
