# Reader imports
from digitalmodel.solvers.orcaflex.iterate_settings import iterate_settings
from digitalmodel.solvers.orcaflex.orcaflex_iterative_runs import OrcaflexIterativeRuns
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities
from digitalmodel.solvers.orcaflex.opp import OrcaFlexPostProcess
from digitalmodel.solvers.orcaflex.mooring import Mooring
from digitalmodel.solvers.orcaflex.orcaflex_custom_analysis import OrcaFlexCustomAnalysis


mooring = Mooring()
ou = OrcaflexUtilities()
oir = OrcaflexIterativeRuns()
opp = OrcaFlexPostProcess()


class OrcaflexAnalysis:
    def __init__(self):
        pass

    def router(self, cfg):

        static_flag = False
        simulation_flag = False
        iterate = iterate_settings(cfg)
        iterate_flag = iterate["flag"]
        mooring_flag = False
        if "analysis" in cfg["orcaflex"]:
            static_flag = cfg["orcaflex"]["analysis"].get("static", False)
            simulation_flag = cfg["orcaflex"]["analysis"].get("simulation", False)
            mooring_flag = (
                cfg["orcaflex"]["analysis"].get("mooring", {}).get("flag", False)
            )

        if static_flag or simulation_flag or iterate_flag:
            orcaflex_license_flag = ou.is_orcaflex_available()
            if not orcaflex_license_flag:
                raise RuntimeError(
                    "OrcaFlex is not available (no OrcFxAPI or no licence); "
                    "static, simulation and iterative runs cannot start"
                )

        if static_flag or simulation_flag:
            # Use OrcaFlexCustomAnalysis which has the perform_simulations method
            orcaFlex_analysis = OrcaFlexCustomAnalysis()
            orcaFlex_analysis.cfg = cfg
            orcaFlex_analysis.perform_simulations()

        if iterate_flag:
            oir.prepare_iterative_runs(cfg)
            if iterate["rerun"]:
                oir.run_iterative_simulations()

        if mooring_flag:
            mooring.router(cfg)

        return cfg
