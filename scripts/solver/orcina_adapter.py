"""Solve one OrcaWave or OrcaFlex input in the current directory.

Runs as a child process of the worker, so a hung solver can be stopped.
"""

import sys


def solve(solver: str, source: str, output: str) -> None:
    import OrcFxAPI

    if solver == "orcawave":
        model = OrcFxAPI.Diffraction(source)
        model.Calculate()
        model.SaveResults(output)
    elif solver == "orcaflex":
        model = OrcFxAPI.Model(source)
        model.RunSimulation()
        if not model.simulationComplete:
            raise RuntimeError("OrcaFlex simulation incomplete")
        model.SaveSimulation(output)
    else:
        raise ValueError(f"missing adapter for {solver}")


if __name__ == "__main__":
    solve(*sys.argv[1:])
