"""Synthetic MAPDL log text for offline runner tests (never a solver output).

``NORMAL_END`` reproduces the run-end message totals retained from the MAPDL
2026 R1 log summarised in ``fixtures/pressure-coarse-shape-v261.txt``; the
runner treats the last ``NUMBER OF ERROR MESSAGES ENCOUNTERED`` total as its
normal-termination marker (digitalmodel #1524).
"""

NORMAL_END = (
    " NUMBER OF WARNING MESSAGES ENCOUNTERED= 0\n"
    "NUMBER OF ERROR MESSAGES ENCOUNTERED= 0\n"
)
