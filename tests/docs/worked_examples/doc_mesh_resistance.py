"""Worked examples of docs/domains/ship-design/mesh-resistance-research.md, run on the current code (#5416)."""

# docs/domains/ship-design/mesh-resistance-research.md lines 286-298.
import importlib.util

spec = importlib.util.spec_from_file_location(
    "mre", "examples/naval_architecture/mesh_resistance_example.py"
)
mre = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mre)

DOCUMENT = "docs/domains/ship-design/mesh-resistance-research.md"


def find(d, *keys):
    """Depth-first search for the first key match in nested dicts."""
    if isinstance(d, dict):
        for k in keys:
            if k in d:
                return d[k]
        for v in d.values():
            r = find(v, *keys)
            if r is not None:
                return r
    return None


def cases():
    ex = mre.worked_example()
    rec = ex["resistance"]
    fr = rec["components"]["friction"]
    g = rec["geometry"]
    out = [
        dict(label="volume m3", stated=20.0, computed=g["V"]["value"], tolerance=0.5),
        dict(
            label="wetted area m2", stated=44.0, computed=g["S"]["value"], tolerance=0.5
        ),
        dict(label="Re", stated=1_000_000.0, computed=rec["reynolds"], tolerance=0.5),
        dict(label="Fn", stated=0.1, computed=rec["froude"], tolerance=0.05),
        dict(label="CF", stated=4.7e-3, computed=fr["coefficient"], tolerance=0.05e-3),
        dict(label="RF N", stated=103.1, computed=fr["force_N"], tolerance=0.05),
        dict(
            label="k RF N",
            stated=20.6,
            computed=rec["components"]["viscous_form"]["force_N"],
            tolerance=0.05,
        ),
        dict(
            label="friction power W",
            stated=103.1,
            computed=rec["friction_power_W"],
            tolerance=0.05,
        ),
        dict(
            label="arithmetic_matches",
            stated=True,
            computed=ex["arithmetic_matches"],
            tolerance=0,
        ),
    ]
    return out
