"""RED-PROOF STUB (#5909): calls the stub gate with no inputs."""

from digitalmodel.solvers.openfoam import acceptance_gate as ag


def mesh_topology_case():
    return ag.gate("mesh_topology cavity", "natural_convection_cavity", runs=[])


def ht01_case():
    return ag.gate("HT-01", "natural_convection_cavity", runs=[])


def dc07b_case():
    return ag.gate("DC-07b", "room_airflow", runs=[])


def all_cases():
    return {}
