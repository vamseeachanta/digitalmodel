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


def _mapping_issues(node, placement, ambiguous, *, initial_implicit=False):
    return _scan_mapping(node, placement, ambiguous, (None, None, initial_implicit))[0]


def _scan_mapping(node, placement, ambiguous, state):
    """Issues and the (method, mode, initial_implicit) state after this mapping.

    ``state`` is the context active before the mapping's first assignment.
    """
    method, mode, initial_implicit = state
    issues = []
    for key_node, value in node.value:
        key = _key(key_node)
        if key in {"includefile", "IncludeFile", "BaseFile", "<<"}:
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


def _mapping_key_issues(node):
    """Enforce the property-name profile before construction loses information.

    Source: YAML 1.2.2 (2021), sections 3.2.1.1 Nodes and 3.2.1.3 Node
    Comparison, https://yaml.org/spec/1.2.2/#3213-node-comparison.
    String equality uses decoded content, so quoting cannot hide a duplicate.
    The application profile requires string property names; general YAML allows
    arbitrary keys. Retain SafeLoader's existing merge directive separately.
    """
    first_lines = {}
    issues = []
    for key, _ in node.value:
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


def _general_contexts(root):
    """Solver context active at the start of each root General mapping.

    Orcina, Text data files
    (https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm):
    data are read in source order, so a repeated General section continues
    from the method and variable-step mode left by the earlier one, and only a
    base or include that precedes a section can supply an unknown method.
    The model starts with the default implicit method.
    """
    contexts, state = {}, (None, None, True)
    if not isinstance(root, MappingNode):
        return contexts
    for key, value in root.value:
        name = _key(key)
        if name in {"BaseFile", "IncludeFile", "includefile", "<<"}:
            state = (None, None, False)
        elif name == "General":
            if isinstance(value, MappingNode) and id(value) not in contexts:
                contexts[id(value)] = state
                state = _scan_mapping(value, "general", False, state)[1]
            else:
                # An include list or a reused alias leaves the context unknown.
                contexts.pop(id(value), None)
                state = (None, None, False)
    return contexts


def inspect_source(raw_text, sections, invalid_properties, *, strict_profile=False):
    """Return source diagnostics and halt flag, with optional strict preflight."""
    root = yaml.compose(raw_text, Loader=yaml.SafeLoader)
    # Large vessel tables are legitimate linear-size documents. Bound expansion
    # relative to source size, so compact alias fan-out cannot amplify work.
    mappings, counts, failure = _inventory(root, max(100000, 2 * len(raw_text)))
    issues = _document_shape_issues(root) if strict_profile and not failure else []
    duplicate_general = isinstance(root, MappingNode) and sum(
        _key(key) == "General" for key, _ in root.value
    ) > 1
    repeated_environment = isinstance(root, MappingNode) and sum(
        _key(key) == "Environment" for key, _ in root.value
    ) > 1
    general_contexts = _general_contexts(root)
    seen = set()
    profile_failure = bool(issues)
    for node, path in mappings:
        key_issues = _mapping_key_issues(node) if strict_profile else []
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
        # Bare settings have no inherited method, but a local selection
        # activates the same checks as one in a General section.
        placement = "general" if not path or path == ("General",) else "unknown"
        if path and path[0] in sections and placement != "general" and KEY_EDGE not in path:
            placement = "wrong"
        ambiguous = not path or _ambiguous(node, counts) or duplicate_general
        # Orcina, Text data files: data are read in source order, so each
        # General section starts from the context left by what precedes it.
        state = (general_contexts.get(id(node), (None, None, False))
                 if placement == "general" else (None, None, False))
        issues.extend(_scan_mapping(node, placement, ambiguous, state)[0])
    if failure:
        issues.append(("error", failure, "", None))
    return issues, failure is not None or profile_failure
