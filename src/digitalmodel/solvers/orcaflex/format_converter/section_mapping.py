"""OrcaFlex section-to-file mappings.

Canonical source for SECTION_MAPPING (section name -> include filename)
and INPUT_PARAMETERS (OrcaFlex paths -> simplified parameter names).

Extracted from scripts/conversion/yaml_to_include.py.
"""

# Maps OrcaFlex YAML section names to numbered include filenames. The keys are
# the names in ``yaml_validator.VALID_TOP_LEVEL_SECTIONS`` (#4955).
# The file names sort into the include order in master.yml. OrcaFlex reads
# declarations in sequence, so types referenced by Lines or Shapes come before
# 07_lines.yml, and sections that refer to other objects come after them. The
# order follows ``_SECTION_ORDER`` in modular_generator/builders/generic_builder.py.
SECTION_MAPPING: dict[str, str] = {
    'General': '01_general.yml',
    'VariableData': '02_var_data.yml',
    'Environment': '03_environment.yml',
    'VesselTypes': '04_vessel_types.yml',
    'LineTypes': '05_line_types.yml',
    'Vessels': '06_vessels.yml',
    'Lines': '07_lines.yml',
    '6DBuoys': '08_buoys.yml',
    'Buoys': '08_buoys.yml',
    'BuoyTypes': '08a_buoy_types.yml',
    'Shapes': '09_shapes.yml',
    'Constraints': '10_constraints.yml',
    'Links': '11_links.yml',
    'Winches': '12_winches.yml',
    'Supports': '13_supports.yml',
    'SupportTypes': '13_supports.yml',
    'MorisonElementTypes': '14_morison.yml',
    '3DBuoys': '08_buoys.yml',
    'Groups': '10_groups.yml',
    'TurbineTypes': '14_turbine_types.yml',
    'Turbines': '15_turbines.yml',
    'DragChainTypes': '16_drag_chain_types.yml',
    'DragChains': '17_drag_chains.yml',
    'FlexJoints': '18_flex_joints.yml',
    'SolidFrictionCoefficients': '19_friction.yml',
    'ExpansionTables': '02a_expansion_tables.yml',
    'RayleighDampingCoefficients': '02b_rayleigh_damping.yml',
    'ClumpTypes': '05a_attachment_types.yml',
    'WingTypes': '05a_attachment_types.yml',
    'LineContents': '05b_line_contents.yml',
    'FlexJointTypes': '05c_flex_joint_types.yml',
    'SolidTypes': '05d_solid_types.yml',
    'StiffenerTypes': '05e_stiffener_types.yml',
    'P-yModels': '05f_py_models.yml',
    'WakeModels': '05g_wake_models.yml',
    'MultibodyGroups': '15a_multibody_groups.yml',
    # 'FrictionCoefficients' is the modern key for 'SolidFrictionCoefficients'
    # (modular_generator/extractor.py _SECTION_ALIASES).
    'FrictionCoefficients': '19_friction.yml',
    'AttachedBuoys': '20_attached_buoys.yml',
    'LineContactData': '20a_line_contact_data.yml',
    'CodeChecks': '21_code_checks.yml',
    'Shear7Data': '21a_shear7_data.yml',
    'VIVAData': '21b_viva_data.yml',
    'BrowserGroups': '22_browser_groups.yml',
}

# Reverse mapping: include filename -> list of section names
REVERSE_SECTION_MAPPING: dict[str, list[str]] = {}
for _section, _file in SECTION_MAPPING.items():
    REVERSE_SECTION_MAPPING.setdefault(_file, []).append(_section)

# Maps OrcaFlex parameter paths to simplified input parameter names.
# Used for extracting key parameters for parametric analysis.
INPUT_PARAMETERS: dict[str, dict[str, str]] = {
    'Environment': {
        'SeabedOriginDepth': 'water_depth',
        'WaterDepth': 'water_depth',
        'WaveHeight': 'hs',
        'WavePeriod': 'tp',
        'RefCurrentSpeed': 'current_speed',
        'RefCurrentDirection': 'current_direction',
        'WindSpeed': 'wind_speed',
        'Density': 'water_density',
    },
    'General': {
        'StageDuration': 'stage_durations',
        'ImplicitConstantTimeStep': 'time_step',
    },
}
