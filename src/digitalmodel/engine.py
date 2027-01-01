# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Route configuration inputs to engineering workflows."""

import inspect
import os
import sys
from pathlib import Path

from assetutilities.common.ApplicationManager import ConfigureApplicationInputs
from assetutilities.common.data import CopyAndPasteFiles
from assetutilities.common.file_management import FileManagement
from assetutilities.common.update_deep import AttributeDict
from assetutilities.common.yml_utilities import WorkingWithYAML

# Reader imports
from digitalmodel.hydrodynamics.aqwa import Aqwa
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_circular import (
    DNVRPH103_hydrodynamics_circular,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_rectangular import (
    DNVRPH103_hydrodynamics_rectangular,
)
from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    FatigueAnalysis,
)
from digitalmodel.infrastructure.base_solvers.marine.ship.ship_design import ShipDesign
from digitalmodel.subsea.mooring_analysis import MooringDesigner
from digitalmodel.solvers.orcaflex.orcaflex import OrcaFlex
from digitalmodel.solvers.orcaflex.orcaflex_file_management import (
    OrcaflexFileManagement,
)
from digitalmodel.solvers.orcaflex.orcaflex_installation import OrcInstallation
from digitalmodel.solvers.orcaflex.orcaflex_modal_analysis import OrcModalAnalysis
from digitalmodel.solvers.orcaflex.umbilical_analysis_components import (
    UmbilicalAnalysis,
)
from digitalmodel.structural.pipe_capacity.pipe_capacity import PipeCapacity
from digitalmodel.subsea.pipeline.pipeline import Pipeline
from digitalmodel.marine_ops.ct_hydraulics.ct_hydraulics import CTHydraulics
from digitalmodel.hydrodynamics.rao_analysis.rao_analysis import RAOAnalysis
from digitalmodel.signal_processing.time_series.time_series_analysis import (
    TimeSeriesAnalysis,
)
from digitalmodel.infrastructure.transformation.transformation import Transformation

from digitalmodel.subsea.vertical_riser.vertical_riser import vertical_riser
from digitalmodel.subsea.viv_analysis.viv_analysis import VIVAnalysis
from digitalmodel.infrastructure.base_solvers.structural.plate_buckling import (
    PlateBuckling,
)
from loguru import logger
from digitalmodel.solvers.orcaflex.output_control import (
    OutputController,
    get_output_level_from_argv,
)

library_name = "digitalmodel"
wwyaml = WorkingWithYAML()
app_manager = ConfigureApplicationInputs()


def _configure_accepts_root_folder() -> bool:
    """Check whether application configuration accepts a root folder.

    The embed-port (#1136 / workspace-hub#3307) passes ``root_folder`` to
    ``configure``; assetutilities releases that predate that change raise
    ``TypeError: ... unexpected keyword argument 'root_folder'``. Feature-detect
    once so digitalmodel runs against both the old and new dependency API.
    """
    try:
        params = inspect.signature(ConfigureApplicationInputs.configure).parameters
    except (TypeError, ValueError):
        return False
    return "root_folder" in params


_CONFIGURE_HAS_ROOT_FOLDER = _configure_accepts_root_folder()


def _with_overwrite_default(cfg):
    """Return ``cfg`` with ``default.config.overwrite.output`` present.

    ``configure_embed`` of assetutilities v0.2.1 reads that key without a default,
    so an in-memory cfg that leaves it out raised ``KeyError: 'config'``. A missing
    key means no overwrite. A value the caller gives is kept, and the caller's cfg
    is not changed.
    """
    if not isinstance(cfg, dict):
        return cfg
    default = dict(cfg.get("default") or {})
    config = dict(default.get("config") or {})
    config["overwrite"] = {"output": False, **(config.get("overwrite") or {})}
    default["config"] = config
    return {**cfg, "default": default}


# Routers that resolve relative ``output:`` paths against the working folder or
# the checkout root rather than the embed root (#1142).
_EMBED_OUTPUT_ROUTERS = frozenset({"fowt_mooring", "fpso_mooring", "fpso_mooring_full"})


def _embedded_outputs(cfg_base, basename):
    """Rebase relative ``output:`` file paths into the embed result folder (#1142).

    For a ``basename`` in ``_EMBED_OUTPUT_ROUTERS`` only, each relative string
    under ``output`` becomes ``Analysis.result_folder / <file name>``, so the
    file stays under the injected root and is found by result discovery.
    Absolute paths, values without a file name (``""``, ``"."``, ``".."``),
    non-string values, an ``output`` that is not a mapping and a cfg without
    a result folder are kept as given. ``cfg_base`` is changed in place and
    returned.
    """
    if basename not in _EMBED_OUTPUT_ROUTERS:
        return cfg_base
    output = cfg_base.get("output")
    result_folder = (cfg_base.get("Analysis") or {}).get("result_folder")
    if not isinstance(output, dict) or not result_folder:
        return cfg_base
    for key, value in output.items():
        if not isinstance(value, str) or Path(value).is_absolute():
            continue
        if Path(value).name not in ("", ".", ".."):
            output[key] = str(Path(result_folder) / Path(value).name)
    return cfg_base


def _running_under_pytest() -> bool:
    return (
        "PYTEST_CURRENT_TEST" in os.environ
        or "pytest" in sys.modules
        or any(name.startswith("_pytest") for name in sys.modules)
        or any("pytest" in arg or "_pytest" in arg for arg in sys.argv)
    )


def engine(
    inputfile: str = None,
    cfg: dict = None,
    config_flag: bool = True,
    root_folder: str = None,
    log_to_file: bool = True,
    embed: bool = False,
) -> dict:
    """Run a digitalmodel workflow.

    Additive params (workspace-hub#3307, mirroring assetutilities #3297);
    defaults are byte-identical to today's digitalmodel CLI behavior:

    - ``root_folder`` (default None): on the file/default path, explicitly
      override the resolved ``analysis_root_folder`` so outputs land under this
      dir. None => today's input-file-dir / os.getcwd() resolution.
    - ``log_to_file`` (default True): consumed only by the ``embed`` path (passed
      through to ``configure_embed``). The file/default path keeps configure()'s
      forced-file logging regardless (``log_to_file`` is NOT threaded there).
    - ``embed`` (default False): when True, dispatch the caller's in-memory
      ``cfg`` directly under ``root_folder`` (re-entrant, sandboxed) -- the
      embeddable run path #3285's digitalmodel-bound ``run_workflow`` consumes.

    Mudmat installation accepts only the baseline sweep, descriptive metadata
    and supported engine settings. The optional meta.label accepts 1 to 64 ASCII
    letters, digits, underscores or hyphens. Logging defaults to INFO.
    With config_flag=False and embed=False,
    supply Analysis.result_folder as a nonblank string or Path to an existing
    directory. This direct route writes only the screening summary.
    """
    cfg_argv_dict = {}
    if cfg is None:
        try:
            inputfile, cfg_argv_dict = app_manager.validate_arguments_run_methods(
                inputfile
            )
        except Exception as exc:
            if (
                inputfile is None
                or not _running_under_pytest()
                or "2 Input files provided" not in str(exc)
            ):
                raise
            cfg_argv_dict = {}
        cfg = wwyaml.ymlInput(inputfile, updateYml=None)
        cfg = AttributeDict(cfg)
        # Track config file path for relative path resolution
        if inputfile and os.path.exists(inputfile):
            cfg["_config_file_path"] = os.path.abspath(inputfile)
            cfg["_config_dir_path"] = os.path.dirname(os.path.abspath(inputfile))
        logger.info(f"Engine set config dir: {cfg.get('_config_dir_path')}")

    if "basename" in cfg:
        basename = cfg["basename"]
    elif "meta" in cfg:
        basename = cfg["meta"]["basename"]
    else:
        raise ValueError("basename not found in cfg")

    # Refuse a misspelled top-level or default key before it is merged with the
    # module base configuration, where no router could see it (#5415, PRO-107).
    # config_flag=False hands cfg to the router as given, without a merge.
    if embed or config_flag:
        from digitalmodel.common.input_keys import check_input_keys

        check_input_keys(cfg, basename)
        if basename == "mudmat_installation":
            from digitalmodel.installation.mudmat_installation import MudmatInput

            # Configuration replaces caller fields such as Analysis.result_folder.
            validated = MudmatInput.model_validate(cfg)
            if cfg_argv_dict:
                MudmatInput.model_validate({**cfg, **cfg_argv_dict})
            if inputfile is None and not embed:
                # configure() reloads the module defaults and drops in-memory inputs.
                root_folder = os.getcwd() if root_folder is None else root_folder
                embed = True
            if embed:
                # configure_embed reads the log level even without file logging.
                cfg = {**cfg, "default": validated.default.model_dump()}

    if embed:
        # ---- EMBEDDABLE RUN PATH (workspace-hub#3307; mirrors #3297) ----
        # The entrypoint #3285's digitalmodel-bound run_workflow calls. Dispatches
        # the caller's in-memory cfg directly under the injected root_folder.
        if cfg is None or root_folder is None:
            raise ValueError(
                "engine(embed=True) requires both cfg and root_folder"
            )
        fm = FileManagement()
        # Per-call instance => no module-singleton (app_manager) re-entrancy bleed
        # across repeated in-process embed runs. configure_embed (assetutilities
        # #3297) sets analysis_root_folder=root, log folders under root, AND
        # rebases cfg["_config_dir_path"]=root so config-relative routers (the
        # wall-thickness quickcheck + ~20 peers that read _config_dir_path) write
        # under root, not the input-file dir or cwd. Positional call -- NO
        # library_name (that arg exists only on the regular configure()).
        embed_app_manager = ConfigureApplicationInputs()
        if not hasattr(embed_app_manager, "configure_embed"):
            raise NotImplementedError(
                "engine(embed=True) requires assetutilities with "
                "ConfigureApplicationInputs.configure_embed (assetutilities#3297); "
                "the installed assetutilities does not provide it — upgrade it."
            )
        cfg_base = embed_app_manager.configure_embed(
            _with_overwrite_default(cfg), basename, root_folder, log_to_file=log_to_file
        )
        # DELIBERATELY skip the _config_dir_path/_config_file_path re-copy that the
        # default path does below -- re-copying the original cfg's input-file dir
        # would clobber the rebased root and send config-relative routers back
        # outside the injected root, defeating isolation. configure_embed already
        # created the results folders, so no second configure_result_folder.
        cfg_base = fm.router(_embedded_outputs(cfg_base, basename))
    elif config_flag:
        fm = FileManagement()
        # Pass root_folder only when the installed assetutilities supports it;
        # older releases don't accept the kwarg (see _configure_accepts_root_folder).
        configure_kwargs = {"inputfile": inputfile}
        if _CONFIGURE_HAS_ROOT_FOLDER:
            configure_kwargs["root_folder"] = root_folder
        elif root_folder is not None:
            logger.warning(
                "root_folder=%r ignored: installed assetutilities "
                "ConfigureApplicationInputs.configure() does not accept it; "
                "upgrade assetutilities for embed/root-folder routing.",
                root_folder,
            )
        # Outside pytest the file loader reads argv[1] instead of inputfile.
        if inputfile is not None and (
            basename == "mudmat_installation" or _running_under_pytest()
        ):
            original_argv = sys.argv[:]
            sys.argv = [original_argv[0], inputfile]
            try:
                cfg_base = app_manager.configure(
                    cfg,
                    library_name,
                    basename,
                    cfg_argv_dict,
                    **configure_kwargs,
                )
            finally:
                sys.argv = original_argv
        else:
            cfg_base = app_manager.configure(
                cfg,
                library_name,
                basename,
                cfg_argv_dict,
                **configure_kwargs,
            )
        # Preserve config file path from original cfg
        if "_config_file_path" in cfg:
            cfg_base["_config_file_path"] = cfg["_config_file_path"]
        if "_config_dir_path" in cfg:
            cfg_base["_config_dir_path"] = cfg["_config_dir_path"]
        cfg_base = fm.router(cfg_base)
        result_folder_dict, cfg_base = app_manager.configure_result_folder(
            None, cfg_base
        )
    else:
        cfg_base = cfg

    # Apply output control settings from command line
    output_level = get_output_level_from_argv()
    if output_level == OutputController.QUIET:
        cfg_base["quiet"] = True
        cfg_base["verbose"] = False
    elif output_level == OutputController.VERBOSE:
        cfg_base["quiet"] = False
        cfg_base["verbose"] = True

    logger.info(f"{basename}, application ... START")

    if "catenary" in basename:
        from digitalmodel.subsea.catenary_riser.legacy.catenary import Catenary

        catenary = Catenary()
        cfg_base = catenary.router(cfg_base)
    elif basename == "vertical_riser":
        cfg_base = vertical_riser(cfg_base)
    elif basename in ["orcaflex", "orcaflex_analysis", "orcaflex_post_process"]:
        ofx = OrcaFlex()
        cfg_base = ofx.router(cfg_base)
    elif basename in ["aqwa"]:
        aqwa = Aqwa()
        cfg_base = aqwa.router(cfg_base)
    elif basename in ["ansys"]:
        # Licensed ANSYS/MAPDL solve via a prepared APDL script (#940).
        from digitalmodel.ansys.workflow import AnsysWorkflow

        cfg_base = AnsysWorkflow().router(cfg_base)
    elif basename == "modal_analysis":
        oma = OrcModalAnalysis()
        cfg_base = oma.run_modal_analysis(cfg_base)
    elif basename == "copy_and_paste":
        cpf = CopyAndPasteFiles()
        cfg_base = cpf.iterate_all_cfgs(cfg_base)
    elif basename == "umbilical_analysis":
        ua = UmbilicalAnalysis()
        cfg_base = ua.perform_analysis(cfg_base)
    elif basename in ["orcaflex_file_management", "orcaflex_file_preparation"]:
        ofm = OrcaflexFileManagement()
        cfg_base = ofm.file_management(cfg_base)
    elif basename == "rigging":
        from digitalmodel.specialized.rigging.rigging import Rigging

        rigging = Rigging()
        cfg_base = rigging.get_rigging_groups(cfg_base)
    elif basename == "code_dnvrph103":
        if cfg_base["inputs"]["shape"] == "rectangular":
            code_dnvrph103 = DNVRPH103_hydrodynamics_rectangular()
        elif cfg_base["inputs"]["shape"] == "circular":
            code_dnvrph103 = DNVRPH103_hydrodynamics_circular()
        cfg_base = code_dnvrph103.get_orcaflex_6dbuoy(cfg_base)
    elif basename == "rao_analysis":
        rao = RAOAnalysis()
        cfg_base = rao.read_orcaflex_displacement_raos(cfg_base)
    elif basename == "rao_tabulation":
        from digitalmodel.hydrodynamics.rao_tabulation.workflow import (
            router as rao_tabulation,
        )

        cfg_base = rao_tabulation(cfg_base)
    elif basename == "motion_forecast":
        from digitalmodel.motion_forecast.workflow import (
            router as motion_forecast,
        )

        cfg_base = motion_forecast(cfg_base)
    elif basename == "installation":
        orc_install = OrcInstallation()
        if cfg_base["structure"]["flag"]:
            cfg_base = orc_install.create_model_for_water_depth(cfg_base)
    elif basename == "mudmat_installation":
        from digitalmodel.installation.mudmat_installation import run_mudmat_installation

        if not (embed or config_flag):
            # No generated Analysis or configuration file to save on this route.
            return run_mudmat_installation(cfg_base)
        folder = cfg_base["Analysis"]["result_folder"]
        result = run_mudmat_installation({**cfg_base, "Analysis": {"result_folder": folder}})
        cfg_base["screening_status"] = result["screening_status"]
        cfg_base["outputs"] = result["outputs"]
    elif basename == "jumper_installation":
        from digitalmodel.installation.jumper_installation.workflow import (
            router as jumper_installation,
        )

        cfg_base = jumper_installation(cfg_base)
    elif basename == "installation_pamphlet":
        from digitalmodel.installation.installation_pamphlet.workflow import (
            router as installation_pamphlet,
        )

        cfg_base = installation_pamphlet(cfg_base)
    elif basename == "ship_design":
        ship_design = ShipDesign()
        cfg_base = ship_design.router(cfg_base)
    elif basename == "ship_design_aqwa":
        ship_design = ShipDesign()
        cfg_base = ship_design.router(cfg_base)
    elif basename == "alt_fuel_ship_sizing":
        # Alternative-fuel (LH2) concept sizing: fuel chain + BOG, wind-assist,
        # trade study, ITC 69 tonnage. NEW basename; no existing arm touched.
        from digitalmodel.alt_fuel_ship_sizing.workflow import (
            router as alt_fuel_ship_sizing,
        )

        cfg_base = alt_fuel_ship_sizing(cfg_base)
    elif basename == "fatigue_analysis":
        fatigue_analysis = FatigueAnalysis()
        cfg_base = fatigue_analysis.router(cfg_base)
    elif basename == "mooring_chain_degradation":
        from digitalmodel.asset_integrity.mooring_chain_degradation import router

        cfg_base = router(cfg_base)
    elif basename == "mooring_tension_iteration":
        # #1318: iterate line lengths to target pretensions. NEW basename.
        from digitalmodel.solvers.orcaflex.mooring_tension_iteration.workflow import (
            router as mooring_tension_iteration,
        )

        cfg_base = mooring_tension_iteration(cfg_base)
    elif basename == "mooring_fatigue":
        from digitalmodel.mooring_fatigue.workflow import router as mooring_fatigue

        cfg_base = mooring_fatigue(cfg_base)
    elif basename == "riser_fatigue":
        from digitalmodel.riser_fatigue.input_keys import refuse_and_list
        from digitalmodel.riser_fatigue.workflow import router as riser_fatigue

        not_used = refuse_and_list(cfg_base)
        cfg_base = riser_fatigue(cfg_base)
        cfg_base["riser_fatigue"]["inputs_not_used"] = not_used
    elif basename == "viv_screening":
        from digitalmodel.viv_screening.workflow import router as viv_screening

        cfg_base = viv_screening(cfg_base)
    elif basename == "synthetic_rope_mooring_fatigue":
        from digitalmodel.synthetic_rope_mooring_fatigue.workflow import (
            router as synthetic_rope_mooring_fatigue,
        )

        cfg_base = synthetic_rope_mooring_fatigue(cfg_base)
    elif basename == "spectral_fatigue":
        from digitalmodel.spectral_fatigue.workflow import (
            router as spectral_fatigue,
        )

        cfg_base = spectral_fatigue(cfg_base)
    elif basename == "report_pack":
        # Standard marine engineering report pack: md + self-contained html +
        # optional pdf (fail-soft renderer chain) + citations sidecar +
        # report-layer provenance manifest. NEW basename; no existing arm touched.
        from digitalmodel.report_pack.workflow import router as report_pack

        cfg_base = report_pack(cfg_base)
    elif basename == "rao_spectral_fatigue":
        from digitalmodel.rao_spectral_fatigue.workflow import (
            router as rao_spectral_fatigue,
        )

        cfg_base = rao_spectral_fatigue(cfg_base)
    elif basename == "fatg_spectral_fatigue":
        from digitalmodel.fatg_spectral_fatigue.workflow import (
            router as fatg_spectral_fatigue,
        )

        cfg_base = fatg_spectral_fatigue(cfg_base)
    elif basename == "vessel_seakeeping":
        from digitalmodel.vessel_seakeeping.workflow import (
            router as vessel_seakeeping,
        )

        cfg_base = vessel_seakeeping(cfg_base)
    elif basename == "flange_analysis":
        from digitalmodel.structural.flange_analysis.workflow import router as flange_analysis

        cfg_base = flange_analysis(cfg_base)
    elif basename == "lifting_lug":
        from digitalmodel.lifting_lug.workflow import router as lifting_lug

        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "lifting_lug")  # #5415
        cfg_base = lifting_lug(cfg_base)
    elif basename == "weld_fatigue":
        from digitalmodel.fatigue.weld_fatigue_quickcheck import router as weld_fatigue

        cfg_base = weld_fatigue(cfg_base)
    elif basename == "inspection_planning":
        from digitalmodel.asset_integrity.inspection_planning import (
            router as inspection_planning,
        )

        cfg_base = inspection_planning(cfg_base)
    elif basename == "weather_window":
        from digitalmodel.weather_window.workflow import router as weather_window

        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "weather_window")  # #5415
        cfg_base = weather_window(cfg_base)
    elif basename == "platform_screen":
        from digitalmodel.naval_architecture.platform_screen import router as platform_screen

        cfg_base = platform_screen(cfg_base)
    elif basename == "code_sensitivity":
        from digitalmodel.code_sensitivity.workflow import router as code_sensitivity

        cfg_base = code_sensitivity(cfg_base)
    elif basename == "esp_pump_hydraulics":
        from digitalmodel.production_engineering.esp_pump_hydraulics import (
            router as esp_pump_hydraulics,
        )

        cfg_base = esp_pump_hydraulics(cfg_base)
    elif basename == "span_rectification":
        from digitalmodel.subsea.pipeline.span_rectification import (
            router as span_rectification,
        )

        cfg_base = span_rectification(cfg_base)
        # Inputs the screen does not read, beside the result (#5415, PRO-107).
        if isinstance(cfg_base.get("span_rectification"), dict):
            from digitalmodel.subsea.pipeline.span_rectification_inputs import (
                span_rectification_inputs_not_used,
            )

            cfg_base["span_rectification"]["inputs_not_used"] = span_rectification_inputs_not_used(
                cfg_base["span_rectification"]
            )
    elif basename == "pipelay":
        from digitalmodel.pipelay.workflow import router as pipelay

        cfg_base = pipelay(cfg_base)
    elif basename == "cathodic_protection":
        # #2210: adapter onto the cathodic_protection package (DNV-RP-B401 /
        # DNV-RP-F103); ABS routes and the *_legacy keys wrap the legacy solver.
        cfg_base = run_cathodic_protection(cfg_base)
    elif basename == "transformation":
        trans = Transformation()
        cfg_base = trans.router(cfg_base)
    elif basename == "pipeline":
        pl = Pipeline()
        cfg_base = pl.router(cfg_base)
    elif basename == "pipe_capacity":
        pc = PipeCapacity()
        cfg_base = pc.router(cfg_base)
    elif basename == "wall_thickness":
        from digitalmodel.structural.wall_thickness_quickcheck import (
            WallThicknessQuickCheck,
        )

        wt = WallThicknessQuickCheck()
        cfg_base = wt.router(cfg_base)
    elif basename == "API579":
        from digitalmodel.asset_integrity.API579 import API579

        result_folder = cfg_base.get("Analysis", {}).get("result_folder")
        if result_folder and not str(result_folder).endswith(os.sep):
            cfg_base["Analysis"]["result_folder"] = f"{result_folder}{os.sep}"
        cfg_base = API579(cfg_base)
    elif basename == "ct_hydraulics":
        ct_hydraulics = CTHydraulics()
        cfg_base = ct_hydraulics.router(cfg_base)
    elif basename == "viv_analysis":
        viv = VIVAnalysis()
        cfg_base = viv.router(cfg_base)
        # Inputs the tubular member screen does not read, beside the result (#5415, PRO-107).
        if isinstance(cfg_base.get("viv"), dict):
            from digitalmodel.subsea.viv_analysis.input_keys import tubular_inputs_not_used

            cfg_base["viv"]["inputs_not_used"] = tubular_inputs_not_used(cfg_base)
    elif basename == "parametric_run":
        from digitalmodel.workflows.parametric_run import router as parametric_run

        cfg_base = parametric_run(cfg_base)
    elif basename == "orcaflex_run_batch":
        from digitalmodel.workflows.orcaflex_run_batch import (
            router as orcaflex_run_batch,
        )

        cfg_base = orcaflex_run_batch(cfg_base)
    elif basename == "openfoam_run_batch":
        from digitalmodel.workflows.openfoam_run_batch import (
            router as openfoam_run_batch,
        )

        cfg_base = openfoam_run_batch(cfg_base)
    elif basename == "parametric_query":
        from digitalmodel.parametric.query import router as parametric_query

        cfg_base = parametric_query(cfg_base)
    elif basename == "stress_strain":
        from digitalmodel.structural.stress.workflow import router as stress_strain

        cfg_base = stress_strain(cfg_base)
    elif basename == "riser_stackup":
        from digitalmodel.drilling_riser.workflow import router as riser_stackup

        cfg_base = riser_stackup(cfg_base)
    elif basename == "tsj_sizing":
        from digitalmodel.drilling_riser.tsj_workflow import router as tsj_sizing

        cfg_base = tsj_sizing(cfg_base)
    elif basename == "riser_stackup_drawing":
        # #2152: data-driven stack-up SVG + reconcile report. NEW basename.
        from digitalmodel.drilling_riser.stackup_drawing.workflow import (
            router as riser_stackup_drawing,
        )

        cfg_base = riser_stackup_drawing(cfg_base)
    elif basename == "sn_curve":
        from digitalmodel.fatigue.workflow import router as sn_curve

        cfg_base = sn_curve(cfg_base)
    elif basename == "compare_tool":
        from digitalmodel.compare_tool.workflow import router as compare_tool

        cfg_base = compare_tool(cfg_base)
    elif basename == "code_check":
        from digitalmodel.code_checks.workflow import router as code_check

        cfg_base = code_check(cfg_base)
    elif basename == "pipe_ovality":
        from digitalmodel.structural.ovality.workflow import router as pipe_ovality

        cfg_base = pipe_ovality(cfg_base)
    elif basename in ["wave_spectrum", "wave_spectra"]:
        from digitalmodel.hydrodynamics.wave_spectrum.workflow import (
            router as wave_spectrum,
        )

        cfg_base = wave_spectrum(cfg_base)
    elif basename == "hydro_coefficients":
        from digitalmodel.marine_ops.marine_engineering.hydrodynamic_coefficients.workflow import (
            router as hydro_coefficients,
        )

        cfg_base = hydro_coefficients(cfg_base)
    elif basename == "passing_ship":
        from digitalmodel.hydrodynamics.passing_ship.workflow import (
            router as passing_ship,
        )

        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "passing_ship")  # #5415
        cfg_base = passing_ship(cfg_base)
    elif basename == "passing_ship_forces":
        from digitalmodel.passing_ship_forces.workflow import (
            router as passing_ship_forces,
        )

        cfg_base = passing_ship_forces(cfg_base)
    elif basename == "hull_wastage_screen":
        from digitalmodel.hull_wastage_screen.workflow import router as hull_wastage_screen

        cfg_base = hull_wastage_screen(cfg_base)
    elif basename == "hull_girder_screening":
        from digitalmodel.hull_girder_screening.workflow import (
            router as hull_girder_screening,
        )

        cfg_base = hull_girder_screening(cfg_base)
    elif basename == "vessel_stability_screening":
        from digitalmodel.vessel_stability_screening.workflow import (
            router as vessel_stability_screening,
        )

        cfg_base = vessel_stability_screening(cfg_base)
    elif basename == "von_mises":
        from digitalmodel.structural.fe.von_mises_workflow import router as von_mises

        cfg_base = von_mises(cfg_base)
    elif basename == "elastic_buckling":
        from digitalmodel.structural.fe.elastic_buckling_workflow import (
            router as elastic_buckling,
        )

        cfg_base = elastic_buckling(cfg_base)
    elif basename == "time_series":
        tsa = TimeSeriesAnalysis()
        cfg_base = tsa.router(cfg_base)
    elif basename == "gis":
        from digitalmodel.specialized.gis import GISModule

        gis = GISModule()
        cfg_base = gis.router(cfg_base)

    elif basename == "plate_buckling":
        pb = PlateBuckling()
        cfg_base = pb.router(cfg_base)

    elif basename == "dynmoor_mooring":
        from digitalmodel.dynmoor_mooring.workflow import (
            router as dynmoor_mooring,
        )

        cfg_base = dynmoor_mooring(cfg_base)
    elif basename == "foam_system_sizing":
        from digitalmodel.foam_system.workflow import (
            router as foam_system_sizing,
        )

        cfg_base = foam_system_sizing(cfg_base)
    elif basename == "mooring":
        logger.info("Mooring analysis routed to mooring_analysis module")
        from digitalmodel.subsea.mooring_analysis.cli import cli as mooring_cli

        raise NotImplementedError(
            "Mooring via engine requires mooring_analysis CLI or direct API. "
            "Use: python -m digitalmodel.subsea.mooring_analysis.cli"
        )
    elif basename == "artificial_lift":
        from digitalmodel.marine_ops.artificial_lift.dynacard.solver import (
            DynacardWorkflow,
        )

        al = DynacardWorkflow()
        cfg_base = al.router(cfg_base)
    elif basename == "artificial_lift_field_health":
        from digitalmodel.marine_ops.artificial_lift.field_health import (
            router as artificial_lift_field_health,
        )

        cfg_base = artificial_lift_field_health(cfg_base)
    elif basename == "digitalmarketing":
        from digitalmodel.specialized.digitalmarketing.digitalmarketing import (
            DigitalMarketing,
        )

        dm = DigitalMarketing()
        cfg_base = dm.router(cfg_base)
    elif basename == "on_bottom_stability_e305":
        from digitalmodel.subsea.on_bottom_stability.e305_workflow import router as run_e305

        cfg_base = run_e305(cfg_base)
    elif basename == "on_bottom_stability":
        from digitalmodel.subsea.pipeline.integrity_workflows import (
            run_on_bottom_stability,
        )

        cfg_base = run_on_bottom_stability(cfg_base)
    elif basename == "free_span":
        from digitalmodel.subsea.pipeline.integrity_workflows import run_free_span

        cfg_base = run_free_span(cfg_base)
    elif basename == "riser_screening":
        from digitalmodel.subsea.riser.riser_case_screening import (
            run_riser_screening,
        )

        cfg_base = run_riser_screening(cfg_base)
    elif basename == "wall_thickness_compare":
        from digitalmodel.structural.analysis.wall_thickness_compare_workflow import (
            run_wall_thickness_compare,
        )

        cfg_base = run_wall_thickness_compare(cfg_base)
    elif basename == "lateral_buckling":
        from digitalmodel.subsea.pipeline.integrity_workflows import (
            run_lateral_buckling,
        )

        cfg_base = run_lateral_buckling(cfg_base)
    elif basename == "upheaval_buckling":
        from digitalmodel.subsea.pipeline.integrity_workflows import (
            run_upheaval_buckling,
        )

        cfg_base = run_upheaval_buckling(cfg_base)
    elif basename == "diffraction":
        from digitalmodel.hydrodynamics.diffraction.workflow import DiffractionWorkflow

        diffraction = DiffractionWorkflow()
        cfg_base = diffraction.router(cfg_base)
    elif basename == "fpso_mooring":
        from digitalmodel.subsea.mooring_analysis.fpso_workflow import (
            FPSOMooringWorkflow,
        )

        fmw = FPSOMooringWorkflow()
        cfg_base = fmw.router(cfg_base)
    elif basename == "fowt_mooring":
        from digitalmodel.orcaflex.fowt_mooring_workflow import (
            FOWTMooringWorkflow,
        )

        fowt_mooring = FOWTMooringWorkflow()
        cfg_base = fowt_mooring.router(cfg_base)
    elif basename == "floating_wind_sizing":
        from digitalmodel.floating_wind.workflow import (
            FloatingWindSizingWorkflow,
        )

        cfg_base = FloatingWindSizingWorkflow().router(cfg_base)
    elif basename == "floating_wind_economics":
        from digitalmodel.floating_wind.economics_workflow import (
            FloatingWindEconomicsWorkflow,
        )

        cfg_base = FloatingWindEconomicsWorkflow().router(cfg_base)
    elif basename == "fpso_mooring_full":
        from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
            FPSOMooringFullWorkflow,
        )

        fmw = FPSOMooringFullWorkflow()
        cfg_base = fmw.router(cfg_base)
    elif basename == "jacket_checks":
        from digitalmodel.structural.jacket_topside.workflow import JacketChecksWorkflow

        jacket_checks = JacketChecksWorkflow()
        cfg_base = jacket_checks.router(cfg_base)
    elif basename == "ocimf":
        from digitalmodel.marine_ops.marine_analysis.environmental_loading.workflow import (
            OCIMFWorkflow,
        )

        ocimf = OCIMFWorkflow()
        cfg_base = ocimf.router(cfg_base)
    elif basename == "naval_arch":
        from digitalmodel.naval_architecture.workflow import NavalArchitectureWorkflow

        naval_arch = NavalArchitectureWorkflow()
        cfg_base = naval_arch.router(cfg_base)
    elif basename == "propeller_rudder":
        from digitalmodel.hydrodynamics.propeller_rudder_workflow import (
            PropellerRudderWorkflow,
        )

        propeller_rudder = PropellerRudderWorkflow()
        cfg_base = propeller_rudder.router(cfg_base)
    elif basename == "geotechnical":
        from digitalmodel.geotechnical.workflow import GeotechnicalWorkflow

        geotechnical = GeotechnicalWorkflow()
        cfg_base = geotechnical.router(cfg_base)
    elif basename == "anchor_capacity":
        from digitalmodel.geotechnical.cfg_workflows import AnchorCapacityWorkflow

        anchor_capacity = AnchorCapacityWorkflow()
        from digitalmodel.geotechnical.cfg_inputs import refuse_unknown_geotechnical_keys

        refuse_unknown_geotechnical_keys(cfg_base, "anchor_capacity")  # #5415
        cfg_base = anchor_capacity.router(cfg_base)
    elif basename == "pile_capacity":
        from digitalmodel.geotechnical.cfg_workflows import PileCapacityWorkflow

        pile_capacity = PileCapacityWorkflow()
        from digitalmodel.geotechnical.cfg_inputs import refuse_unknown_geotechnical_keys

        refuse_unknown_geotechnical_keys(cfg_base, "pile_capacity")  # #5415
        cfg_base = pile_capacity.router(cfg_base)
    elif basename == "scour":
        from digitalmodel.geotechnical.cfg_workflows import ScourWorkflow

        scour = ScourWorkflow()
        from digitalmodel.geotechnical.cfg_inputs import refuse_unknown_geotechnical_keys

        refuse_unknown_geotechnical_keys(cfg_base, "scour")  # #5415
        cfg_base = scour.router(cfg_base)
        # Inputs the scour screen does not read, beside the result (#5415, PRO-107).
        if isinstance(cfg_base.get("scour"), dict):
            from digitalmodel.geotechnical.scour_inputs import scour_inputs_not_used

            cfg_base["scour"]["inputs_not_used"] = scour_inputs_not_used(cfg_base["scour"])
    elif basename == "mudmat_bearing_capacity":
        from digitalmodel.geotechnical.cfg_workflows import (
            MudmatBearingCapacityWorkflow,
        )

        mudmat = MudmatBearingCapacityWorkflow()
        from digitalmodel.geotechnical.cfg_inputs import refuse_unknown_geotechnical_keys

        refuse_unknown_geotechnical_keys(cfg_base, "mudmat_bearing_capacity")  # #5415
        cfg_base = mudmat.router(cfg_base)
    elif basename == "slope_stability":
        from digitalmodel.geotechnical.slope_workflow import SlopeStabilityWorkflow

        cfg_base = SlopeStabilityWorkflow().router(cfg_base)
    elif basename == "liquefaction":
        from digitalmodel.geotechnical.cfg_workflows import LiquefactionWorkflow

        liquefaction = LiquefactionWorkflow()
        from digitalmodel.geotechnical.cfg_inputs import refuse_unknown_geotechnical_keys

        refuse_unknown_geotechnical_keys(cfg_base, "liquefaction")  # #5415
        cfg_base = liquefaction.router(cfg_base)
    elif basename == "response_spectrum":
        from digitalmodel.seismic.response_spectrum.workflow import (
            router as response_spectrum,
        )

        cfg_base = response_spectrum(cfg_base)
    elif basename == "rig_capability_assessment":
        from digitalmodel.field_development.rig_capability import (
            router as rig_capability,
        )

        cfg_base = rig_capability(cfg_base)
    elif basename in [
        "capex_estimate",
        "opex_estimate",
        "concept_selection",
        "concept_screening",
    ]:
        from digitalmodel.field_development.registry_workflows import (
            FieldDevelopmentRegistryWorkflow,
        )

        field_development = FieldDevelopmentRegistryWorkflow()
        cfg_base = field_development.router(cfg_base)
    elif basename == "well_access":
        from digitalmodel.well_access.router import router as well_access_router

        cfg_base = well_access_router(cfg_base)
    elif basename == "production":
        from digitalmodel.production_engineering.workflow import (
            ProductionEngineeringWorkflow,
        )

        production = ProductionEngineeringWorkflow()
        cfg_base = production.router(cfg_base)
    elif basename == "well_bore_design":
        from digitalmodel.well.workflow import run_well_bore_design

        cfg_base = run_well_bore_design(cfg_base)
    elif basename == "well_hydraulics":
        from digitalmodel.well.workflow import run_well_hydraulics

        cfg_base = run_well_hydraulics(cfg_base)
    elif basename == "swab_surge":
        from digitalmodel.well.workflow import run_swab_surge

        cfg_base = run_swab_surge(cfg_base)
    elif basename == "casing_design":
        from digitalmodel.well.workflow import run_casing_design

        cfg_base = run_casing_design(cfg_base)
    elif basename == "pore_pressure":
        from digitalmodel.well.drilling.pore_pressure import (
            router as run_pore_pressure,
        )

        cfg_base = run_pore_pressure(cfg_base)
    elif basename == "dual_gradient":
        from digitalmodel.well.drilling.dual_gradient import (
            router as run_dual_gradient,
        )

        cfg_base = run_dual_gradient(cfg_base)
    elif basename == "loading_computer":
        from digitalmodel.naval_architecture.loading_computer import (
            router as run_loading_computer,
        )

        cfg_base = run_loading_computer(cfg_base)
    elif basename == "wellpath":
        from digitalmodel.well.wellpath.workflow import router as wellpath

        cfg_base = wellpath(cfg_base)
    elif basename == "rop_analysis":
        from digitalmodel.well.workflow import run_rop_analysis

        cfg_base = run_rop_analysis(cfg_base)
    elif basename == "tubular_design":
        from digitalmodel.well.workflow import run_tubular_design

        cfg_base = run_tubular_design(cfg_base)
    elif basename in ["nodal_analysis", "vlp_correlations"]:
        from digitalmodel.production_engineering.workflow import (
            ProductionEngineeringWorkflow,
        )

        production = ProductionEngineeringWorkflow()
        cfg_base = production.router(cfg_base)
    elif basename == "ffs":
        # workspace-hub#3285: Phase-1 FFS coordinator (assess_component) engine route.
        # NEW basename -- legacy "API579" arm (a different engine) is untouched.
        from digitalmodel.asset_integrity.assessment.ffs_workflow import FFSWorkflow
        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "ffs")  # #5415
        cfg_base = FFSWorkflow().router(cfg_base)
    elif basename == "ffs_campaign":
        from digitalmodel.asset_integrity.ffs_campaign import router

        cfg_base = router(cfg_base)
    elif basename == "api579_part9_crack_fad":
        from digitalmodel.asset_integrity.part9_workflow import router
        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "api579_part9_crack_fad")  # #5415
        refuse_unknown_block_keys(cfg_base, "part9_report")
        cfg_base = router(cfg_base)
    elif basename == "api579_pitting_screen":
        from digitalmodel.asset_integrity.assessment.pitting import router

        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "api579_pitting_screen")  # #5415
        cfg_base = router(cfg_base)
    elif basename == "api579_coverage_screen":
        from digitalmodel.asset_integrity.api579_coverage import router

        cfg_base = router(cfg_base)
    elif basename == "api579_dent_screen":
        from digitalmodel.asset_integrity.dent_assessment import router

        from digitalmodel.common.block_keys import refuse_unknown_block_keys

        refuse_unknown_block_keys(cfg_base, "api579_dent_screen")  # #5415
        cfg_base = router(cfg_base)
    elif basename == "pipeline_defect_screen":
        from digitalmodel.asset_integrity.pipeline_defect_screen import router

        cfg_base = router(cfg_base)
    elif basename == "riser_joint_ffs":
        # #1292: drilling-riser joint FFS — Level-1 envelopes, placement, rollup.
        from digitalmodel.asset_integrity.riser_joint_ffs import (
            RiserJointFFSWorkflow,
        )

        cfg_base = RiserJointFFSWorkflow().router(cfg_base)
    elif basename == "buckling_parametric":
        # workspace-hub#3285-OWNED: DNV-RP-C201 parametric plate-buckling sweep.
        # NEW basename -- legacy "plate_buckling" arm (PlateBuckling class) untouched.
        from digitalmodel.structural.buckling_workflow import (
            BucklingParametricWorkflow,
        )

        cfg_base = BucklingParametricWorkflow().router(cfg_base)
    elif basename == "viv_parametric_screening":
        # digitalmodel#1505: synthetic DNV-RP-C205 VIV parametric screening pilot.
        # NEW basename -- the legacy "viv_analysis" arm is untouched. Wraps the pure
        # orcaflex/viv_screening.py; embed-aware, byte-stable (results.json + cases.csv).
        from digitalmodel.orcaflex.viv_screening_workflow import (
            VIVParametricScreeningWorkflow,
        )

        cfg_base = VIVParametricScreeningWorkflow().router(cfg_base)
    elif basename == "mooring_mbl":
        # workspace-hub#3285: ABS DEC dynamic mooring MBL pilot. NEW basename --
        # the reserved "mooring" arm (subsea/mooring_analysis/ redirect) is untouched.
        from digitalmodel.orcaflex.mooring_workflow import MooringMBLWorkflow

        cfg_base = MooringMBLWorkflow().router(cfg_base)
    elif basename in ["openfoam", "cfd"]:
        # digitalmodel #1161: route an OpenFOAM CFD case through the engine.
        # Thin handler -- builds the case (OpenFOAMCaseBuilder) and optionally
        # runs it (OpenFOAMRunner, fail-closed). NEW basename; the existing
        # solver arms (ansys/aqwa/orcawave) are untouched.
        from digitalmodel.solvers.openfoam.workflow import OpenFOAMWorkflow

        cfg_base = OpenFOAMWorkflow().router(cfg_base)
    elif basename == "solver_smoke_test":
        # End-to-end OrcaFlex/AQWA licence-checkout probe, so a licensed host can
        # be asked "can you actually solve right now?" through the same lane
        # command as a real run. NEW basename; the solver arms are untouched.
        from digitalmodel.solvers.smoke.workflow import SolverSmokeTestWorkflow

        cfg_base = SolverSmokeTestWorkflow().router(cfg_base)
    else:
        raise (Exception(f"Analysis for basename: {basename} not found. ... FAIL"))

    # #2212 part 2: standard report engine hook. A domain YAML that carries
    # `report: {kind: ...}` renders HTML/PDF beside its results through the
    # "<basename>.<kind>" adapter (digitalmodel.<basename>.report_adapters is
    # imported on demand). `report:` blocks without `kind` are legacy,
    # domain-owned settings and are left alone.
    report_block = cfg_base.get("report") if isinstance(cfg_base, dict) else None
    if isinstance(report_block, dict) and "kind" in report_block:
        from digitalmodel.reporting.adapters import maybe_render_report

        maybe_render_report(cfg_base, basename)

    logger.debug(f"{basename}, application ... END")
    if basename == "viv_screening":
        from digitalmodel.viv_screening.workflow import save_echo

        save_echo(cfg_base)
    else:
        app_manager.save_cfg(cfg_base=cfg_base)

    return cfg_base
