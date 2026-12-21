"""Worked examples of docs/domains/marine-engineering/python-code-passing-ship/configuration_guide.md, run on the current code (#5416)."""

# docs/domains/marine-engineering/python-code-passing-ship/configuration_guide.md lines 97-108.
from digitalmodel.hydrodynamics.passing_ship import YAMLConfigParser

DOCUMENT = (
    "docs/domains/marine-engineering/python-code-passing-ship/configuration_guide.md"
)


def cases():
    cfg = YAMLConfigParser().parse_string("""
variables:
  L: 150.0
moored_vessel: {length: !var L, beam: !eval "var:L / 6", draft: 9.0, block_coefficient: 0.75}
passing_vessel: {length: 120.0, beam: 20.0, draft: 7.0, block_coefficient: 0.72}
environment: {water_depth: null}
calculation: {stagger_distance: 0.0, lateral_separation: 40.0, passing_velocity: 5.0}
""")
    return [
        dict(
            label="moored beam = L/6",
            stated=25.0,
            computed=cfg.moored_vessel.beam,
            tolerance=0.05,
        ),
        dict(
            label="is_infinite_depth",
            stated=True,
            computed=cfg.environment.is_infinite_depth,
            tolerance=0,
        ),
    ]
