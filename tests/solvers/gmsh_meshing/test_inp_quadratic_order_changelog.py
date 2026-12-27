"""The #1675 changelog states how many mid-edge nodes the reorder moves.

The count comes from GMSH_TO_CCX_NODE_ORDER itself, so the public text and the
shipped permutation cannot drift apart. The mapping needs no Gmsh install.
"""

from pathlib import Path

from digitalmodel.solvers.gmsh_meshing.mesh_generator import GMSH_TO_CCX_NODE_ORDER

FRAGMENT = (
    Path(__file__).resolve().parents[3]
    / "changelog.d"
    / "1675-gmsh-inp-quadratic-order.md"
)
WORDS = {2: "two", 11: "eleven"}


def _moved(order):
    return sum(k != gmsh_index for k, gmsh_index in enumerate(order))


def test_permutation_counts():
    # C3D10: positions 9 and 10 (one based) swap. C3D20: positions 10 to 20 move.
    assert _moved(GMSH_TO_CCX_NODE_ORDER["Tetrahedron 10"]) == 2
    assert _moved(GMSH_TO_CCX_NODE_ORDER["Hexahedron 20"]) == 11


def test_changelog_states_the_counts():
    text = FRAGMENT.read_text()
    tet = WORDS[_moved(GMSH_TO_CCX_NODE_ORDER["Tetrahedron 10"])]
    hexa = WORDS[_moved(GMSH_TO_CCX_NODE_ORDER["Hexahedron 20"])]
    assert f"{tet} C3D10 nodes" in text
    assert f"{hexa} of the twelve C3D20 mid-edge nodes" in text
