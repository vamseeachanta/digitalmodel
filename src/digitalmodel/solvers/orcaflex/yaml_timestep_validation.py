"""Conservative source-order checks before YAML mappings lose information.

This is not an include interpreter or a native OrcaFlex acceptance check.
"""

from collections import Counter
from copy import deepcopy

import yaml
from yaml.nodes import MappingNode, ScalarNode, SequenceNode

from digitalmodel.common.validate import positive

MAXIMUM = "ImplicitVariableMaxTimeStep"
MODE = "ImplicitUseVariableTimeStep"
METHOD = "DynamicsSolutionMethod"
CONSTANT = "ImplicitConstantTimeStep"
EXPLICIT_STEPS = {"InnerTimeStep", "OuterTimeStep"}
EXPLICIT_METHODS = {"Explicit", "Explicit time domain"}
IMPLICIT_METHODS = {"Implicit", "Implicit time domain"}
RELEVANT = {MAXIMUM, MODE, METHOD}
# Path edge for a complex mapping key: its content is not an assignment in the
# parent mapping, so it never inherits that mapping's section (issue 2090).
KEY_EDGE = object()


def _key(node):
    return node.value if isinstance(node, ScalarNode) else None


def _inventory(root, max_visits):
    """Bound expanded traversal as well as unique nodes (alias fan-out)."""
    stack = [(root, (), frozenset())]
    mappings, counts, visits = [], Counter(), 0
    while stack:
        node, path, ancestors = stack.pop()
        visits += 1
        if id(node) in ancestors:
            return mappings, counts, "Unsupported cyclic YAML alias graph"
        if visits > max_visits or len(ancestors) > 100:
            return mappings, counts, "Unsupported YAML graph traversal limit"
        counts[id(node)] += 1
        ancestors = ancestors | {id(node)}
        if isinstance(node, MappingNode):
            mappings.append((node, path))
            for key, value in reversed(node.value):
                stack.append((value, path + (_key(key),), ancestors))
                stack.append((key, path + (KEY_EDGE,), ancestors))
        elif isinstance(node, SequenceNode):
            for value in reversed(node.value):
                stack.append((value, path + (None,), ancestors))
    return mappings, counts, None


def _ambiguous(node, counts):
    keys = Counter(_key(key) for key, _ in node.value)
    if keys["<<"] or any(keys[key] > 1 for key in RELEVANT):
        return True
    return counts[id(node)] > 1 or any(
        counts[id(value)] > 1 or counts[id(key)] > 1
        for key, value in node.value if _key(key) in RELEVANT
    )


def _boolean(node):
    if not isinstance(node, ScalarNode):
        return None
    if node.tag == "tag:yaml.org,2002:bool":
        return node.value.lower() in {"true", "yes", "on"}
    if node.tag == "tag:yaml.org,2002:str" and node.value in {"Yes", "No"}:
        return node.value == "Yes"
    return None


def _positive_number(node):
    if not isinstance(node, ScalarNode) or node.tag not in {
        "tag:yaml.org,2002:int", "tag:yaml.org,2002:float"
    }:
        return False
    try:
        # Construct the scalar with its original tag, not a guessed string type.
        loader = yaml.SafeLoader("")
        try:
            value = loader.construct_object(node)
        finally:
            loader.dispose()
        positive("value", value)
        return True
    except (ValueError, TypeError, OverflowError, IndexError):
        return False


def _maximum_issue(value, method, mode, ambiguous, placement):
    if not _positive_number(value):
        return "error", f"{MAXIMUM} must be a finite positive number"
    if placement == "wrong":
        return "error", f"{MAXIMUM} belongs in General, not this section"
    # A conflict already established by preceding assignments, read in source
    # order, is an error even where later context is ambiguous (round 4, point 5).
    if mode is False or method in EXPLICIT_METHODS or method == "Frequency domain":
        return "error", f"{MAXIMUM} conflicts with preceding solution method or variable-step mode"
    if ambiguous or placement == "unknown":
        return "warning", f"Unresolved or ambiguous General context for {MAXIMUM}"
    if mode is not True or method not in IMPLICIT_METHODS:
        return "warning", f"Unresolved inherited context for {MAXIMUM}"
    return None


def source_pairs(node):
    """Return effective key/value nodes of a bounded, acyclic YAML mapping.

    A single merge supplies defaults, with earlier sources taking priority.
    Keep every local assignment in order, including repeated OrcaFlex keys.
    Preserve key nodes for diagnostics. See https://yaml.org/type/merge.html.
    """
    if not isinstance(node, MappingNode):
        return []
    local, sources = [], []
    for key, value in node.value:
        if key.tag == "tag:yaml.org,2002:merge":
            sources = value.value if isinstance(value, SequenceNode) else [value]
        else:
            local.append((key, value))
    if not sources:
        return local
    overridden = {_key(key) for key, _ in local}
    inherited = []
    for source in sources:
        pairs = source_pairs(source)
        inherited.extend((key, value) for key, value in pairs if _key(key) not in overridden)
        overridden.update(_key(key) for key, _ in pairs)
    return inherited + local


def _mapping_issues(node, placement, ambiguous, *, initial_implicit=False):
    return _scan_mapping(node, placement, ambiguous, (None, None, initial_implicit))[0]


def _scan_mapping(node, placement, ambiguous, state):
    """Issues and the (method, mode, initial_implicit) state after this mapping.

    Read a bounded YAML mapping in general, wrong or unknown placement.
    Method is a solver name, mode is a boolean, and either can be unknown.
    Constant and maximum steps require finite positive real seconds.
    """
    method, mode, initial_implicit = state
    issues = []
    for key_node, value in source_pairs(node):
        key = _key(key_node)
        if key in {"includefile", "IncludeFile", "BaseFile"}:
            initial_implicit = False
            method, mode = None, None
        elif key == METHOD:
            method = _key(value)
            initial_implicit = False
        elif key in EXPLICIT_STEPS or key in {CONSTANT, MODE}:
            line = key_node.start_mark.line + 1
            if key == CONSTANT and not _positive_number(value):
                issues.append(("error", f"{key} must be a finite positive number", key, line))
            # Orcina, Text data files. An assignment uses the method active
            # at that line. A base or include can supply an unknown method.
            if placement == "general" and (
                method == "Frequency domain"
                or (key in EXPLICIT_STEPS and (initial_implicit or method in IMPLICIT_METHODS))
                or (key in {CONSTANT, MODE} and method in EXPLICIT_METHODS)
                or (key == CONSTANT and mode is True)
            ):
                issues.append(("error", f"{key} conflicts with the active solution method", key, line))
            if key == MODE:
                mode = _boolean(value)
        elif key == MAXIMUM:
            issue = _maximum_issue(value, method, mode, ambiguous, placement)
            if issue:
                issues.append((*issue, MAXIMUM, key_node.start_mark.line + 1))
    return issues, (method, mode, initial_implicit)


def _mapping_key_issues(node, strict_profile):
    """Enforce the property-name profile before construction loses information.

    Source: YAML 1.2.2 (2021), sections 3.2.1.1 Nodes and 3.2.1.3 Node
    Comparison, https://yaml.org/spec/1.2.2/#3213-node-comparison.
    String equality uses decoded content, so quoting cannot hide a duplicate.
    The application profile requires string property names; general YAML allows
    arbitrary keys. Retain SafeLoader's existing merge directive separately.
    """
    # In both profiles reject repeated merge directives. Only a *single*
    # merge may supply a sequence of sources (https://yaml.org/spec/1.1/).
    first_lines = {}
    issues = []
    for key, _ in node.value:
        if not strict_profile and key.tag != "tag:yaml.org,2002:merge":
            continue
        line = key.start_mark.line + 1
        if not isinstance(key, ScalarNode) or key.tag not in {
            "tag:yaml.org,2002:str", "tag:yaml.org,2002:merge",
        }:
            issues.append(("error", "Mapping keys must be strings in the "
                           f"OrcaFlex property-name profile; found tag '{key.tag}'",
                           "", line))
            continue
        identity = (key.tag, key.value)
        if identity in first_lines:
            issues.append((
                "error", f"Duplicate mapping key '{key.value}'; "
                f"first declared on line {first_lines[identity]}", key.value, line,
            ))
        else:
            first_lines[identity] = line
    return issues


def _is_include_entry(node):
    """Check the effective reference on a mapping from the copied graph."""
    if not isinstance(node, MappingNode):
        return False
    loader = yaml.SafeLoader("")
    try:
        loader.flatten_mapping(node)
    finally:
        loader.dispose()
    effective = {_key(key): value for key, value in node.value}
    value = effective.get("includefile")
    return (isinstance(value, ScalarNode)
            and value.tag == "tag:yaml.org,2002:str" and bool(value.value.strip()))


def _document_shape_issues(root):
    """Require content and recognizable property-section containers.

    Source: Orcina, OrcaFlex help, Text data files, Indentation (online,
    retrieved 2026-10-19; no edition stated):
    https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm
    Include lists follow the repository's CRITICAL_YAML_FORMAT_FINDINGS.md,
    Correct OrcaFlex YAML Formats, Format 2 (2025-11-15).
    This profile does not resolve property defaults or require absent sections.
    """
    if root is None or (isinstance(root, ScalarNode)
                        and root.tag == "tag:yaml.org,2002:null"):
        return [("error", "Document contains no model or fragment", "",
                 root.start_mark.line + 1 if root is not None else None)]
    if not isinstance(root, MappingNode):
        return []
    # Flatten a copy: the original nodes still carry assignment-order evidence.
    effective_root = deepcopy(root)
    loader = yaml.SafeLoader("")
    try:
        loader.flatten_mapping(effective_root)
    finally:
        loader.dispose()
    # SafeLoader places inherited pairs first and local overrides last; the
    # last value for each name is the section that construction will expose.
    effective = {_key(key): (key, value) for key, value in effective_root.value}
    issues = []
    for name, (key, value) in effective.items():
        if name not in {"General", "Environment"}:
            continue
        if isinstance(value, MappingNode):
            continue
        if isinstance(value, SequenceNode) and value.value and all(
            _is_include_entry(item) for item in value.value
        ):
            continue
        issues.append(("error", f"{name} must be a mapping or a nonempty include list",
                       name, key.start_mark.line + 1))
    return issues


def _depth_source_issue(node, repeated_environment):
    """Catch depths that construction would discard or fail to decode."""
    depths = [(k, v) for k, v in node.value if _key(k) == "WaterDepth"]
    for key, value in depths:
        if value.tag == "tag:yaml.org,2002:null":
            # SafeLoader turns even !!null wrong into None.
            if value.value in ("", "~", "null", "Null", "NULL"):
                continue
        elif repeated_environment or len(depths) > 1:
            if _positive_number(value):
                continue
        elif isinstance(value, ScalarNode):
            # Malformed tags, impossible dates and oversized integers can
            # raise ordinary Python exceptions before the normal value check.
            loader = yaml.SafeLoader("")
            try:
                loader.construct_object(value)
                continue
            except (yaml.YAMLError, ValueError, OverflowError, LookupError, AttributeError):
                pass
            finally:
                loader.dispose()
        else:
            continue  # The normal check rejects collections.
        return ("error", f"WaterDepth must be numeric, finite and positive, got {value.value!r}",
                "WaterDepth", key.start_mark.line + 1)
    return None


def _general_issues(root, counts):
    """Check effective General mappings once, in assignment order.

    The input is the bounded document graph and its alias visit counts.
    Orcina's Text data files ordering rule starts a model in implicit mode.
    Only a base or include can introduce unknown external solver settings.
    """
    sections = source_pairs(root)
    repeated = sum(_key(key) == "General" for key, _ in sections) > 1
    issues = []
    state = (None, None, True)
    for key, value in sections:
        name = _key(key)
        if name in {"BaseFile", "IncludeFile", "includefile"}:
            state = (None, None, False)
        elif name == "General":
            if not isinstance(value, MappingNode):
                state = (None, None, False)  # Section include list.
                continue
            found, state = _scan_mapping(
                value, "general", repeated or _ambiguous(value, counts), state
            )
            issues.extend(found)
    return issues


def inspect_source(raw_text, sections, invalid_properties, *, strict_profile=False):
    """Inspect YAML text against section and forbidden property name sets.

    Both profiles require a bounded alias graph and unique merge directives.
    Strict mode additionally requires unique string property names.
    """
    root = yaml.compose(raw_text, Loader=yaml.SafeLoader)
    # Large vessel tables are legitimate linear-size documents. Bound expansion
    # relative to source size, so compact alias fan-out cannot amplify work.
    mappings, counts, failure = _inventory(root, max(100000, 2 * len(raw_text)))
    if failure:
        return [("error", failure, "", None)], True
    issues = _document_shape_issues(root) if strict_profile else []
    repeated_environment = isinstance(root, MappingNode) and sum(
        _key(key) == "Environment" for key, _ in root.value
    ) > 1
    seen = set()
    profile_failure = bool(issues)
    for node, path in mappings:
        key_issues = _mapping_key_issues(node, strict_profile)
        profile_failure = profile_failure or bool(key_issues)
        issues.extend(key_issues)
        # A merge may inherit a depth from a mapping or a list of mappings.
        if not profile_failure and all(part in ("Environment", "<<", None) for part in path):
            issue = _depth_source_issue(node, repeated_environment)
            if issue:
                issues.append(issue)
                profile_failure = True
        # Preserve forbidden properties even when duplicate keys would hide them.
        for key, _ in node.value:
            name = _key(key)
            if name in invalid_properties and (id(key), name) not in seen:
                seen.add((id(key), name))
                issues.append(("error", f"Invalid property '{name}' — this property does not exist in OrcaFlex",
                               name, key.start_mark.line + 1))
        # A merge source supplies defaults to its parent. Scanning it again
        # as a nested section would check overridden values in the wrong place.
        if path[-1:] == ("<<",) or path[-2:] == ("<<", None):
            continue
        if path[-1:] == ("General",) and all(p in ("<<", None) for p in path[:-1]):
            continue  # Checked in order below, including inherited sections.
        placement = "general" if not path else "unknown"
        if path and path[0] in sections and KEY_EDGE not in path:
            placement = "wrong"
        issues.extend(_mapping_issues(node, placement, not path or _ambiguous(node, counts)))
    issues.extend(_general_issues(root, counts))
    return issues, profile_failure
