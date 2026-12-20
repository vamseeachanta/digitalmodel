# Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data:
# Dynamics; General data: Implicit integration, "Use variable time step" and
# "Time step / maximum time step". The implicit timestep controls apply only to
# the implicit time-domain method, and the constant step only when variable
# time stepping is off. The same basis governs the modular generic builder.
_METHODS = ("Implicit time domain", "Explicit time domain", "Frequency domain")
_IMPLICIT_CONTROLS = ("ImplicitUseVariableTimeStep", "ImplicitConstantTimeStep")


def _given(cfg, key):
    return key in cfg and cfg[key] is not None


class General:
    def __init__(self, cfg):
        self.cfg = cfg

    def getGeneralOrcaFlexSetUp(self):
        general = {}
        unit_system = {"UnitsSystem": "SI"}
        general.update(unit_system)

        statics = {
            "StaticsMethod": "Whole System statics",
            "BuoysIncludedInStatics": "Individually Specified",
            "StaticsMaxIterations": 800,
        }
        general.update(statics)

        dynamics = {
            "DynamicsSolutionMethod": "Implicit time domain",
            "ImplicitUseVariableTimeStep": "No",
            "ImplicitConstantTimeStep": 0.25,
            "LogPrecision": "Single",
            "TargetLogSampleInterval": 0.1,
        }
        general.update(dynamics)

        stage_duration = {"StageDuration": [10, 600]}
        general.update(stage_duration)

        update_cfg = self.cfg.copy()
        calculate_function_prefix = "get_general_"
        property_group = general
        self.update_property_group(
            calculate_function_prefix, property_group, update_cfg
        )
        self.drop_inactive_dynamics_controls(general, update_cfg)

        return {"General": general}

    @staticmethod
    def drop_inactive_dynamics_controls(general, cfg):
        """Write only the timestep controls the selected dynamics mode reads (#2132).

        A user-supplied control that the selected mode ignores is refused.
        """
        method = general["DynamicsSolutionMethod"]
        if method not in _METHODS:
            raise ValueError(
                f"DynamicsSolutionMethod {method!r} is not one of {list(_METHODS)}"
            )
        if method != "Implicit time domain":
            inactive = _IMPLICIT_CONTROLS
        else:
            variable = general["ImplicitUseVariableTimeStep"]
            if variable not in ("Yes", "No", True, False):
                raise ValueError(
                    "ImplicitUseVariableTimeStep must be True, False, 'Yes' or 'No'"
                )
            inactive = (
                ("ImplicitConstantTimeStep",) if variable in ("Yes", True) else ()
            )
        given = [key for key in inactive if _given(cfg, key)]
        if given:
            mode = repr(method)
            if method == "Implicit time domain":
                variable = general["ImplicitUseVariableTimeStep"]
                mode += f" with ImplicitUseVariableTimeStep {variable!r}"
            raise ValueError(
                f"General {', '.join(given)} would have no effect under "
                f"DynamicsSolutionMethod {mode}; remove it"
            )
        for key in inactive:
            general.pop(key, None)

    def update_property_group(self, calculate_function_prefix, property_group, cfg):
        for key_item in property_group.keys():
            if key_item in cfg and cfg[key_item] is not None:
                if cfg[key_item] != "Calculated":
                    property_group[key_item] = cfg[key_item]
                else:
                    calculate_function = getattr(
                        self, calculate_function_prefix + key_item
                    )
                    property_group[key_item] = calculate_function(cfg)
