# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Offline structural integrity checks with explicit caller-controlled budgets.

No files, solvers, rights resolvers or execution entrypoints are accessed.
Limits are required inputs, not engineering criteria. Callers must supply an
independent complete inventory and extract every reference from their own format.
Self-consistent caller assertions do not establish authority or reproducibility.
"""

from __future__ import annotations

import hashlib
import json
import keyword
import math
import re
from collections.abc import Iterator
from typing import Any, NoReturn

import yaml

FieldPath = tuple[str | int, ...]


def _limit(value: int, name: str, *, allow_zero: bool = False) -> None:
    if type(value) is not int or value < 0 or (value == 0 and not allow_zero):
        raise ValueError(f"Invalid {name} limit")


def _children(value: dict | list, path: FieldPath) -> Iterator[tuple[FieldPath, Any]]:
    entries = value.items() if type(value) is dict else enumerate(value)
    for key, child in entries:
        if type(value) is dict and type(key) is not str:
            raise ValueError("Object keys must be strings")
        yield path + (key,), child


def bounded_leaves(value: Any, *, max_nodes: int, max_depth: int) -> dict:
    """Return typed tuple paths only after the entire structure is checked.

    Root depth is zero; every value visit consumes one node, including repeated
    aliases and empty containers. Keys are path labels, not additional nodes.
    Dotted and empty string keys remain distinct; array indices are integers.
    Ancestor cycles refuse; shared acyclic containers are expanded per use.
    Values must be JSON types with finite floats. Empty containers remain leaves.
    Returned leaf containers are references; concurrent mutation is unsupported.
    """
    _limit(max_nodes, "node")
    _limit(max_depth, "depth", allow_zero=True)
    frames: list[tuple[Iterator[tuple[FieldPath, Any]], int | None]] = [
        (iter((((), value),)), None),
    ]
    active: set[int] = set()
    leaves: dict[FieldPath, Any] = {}
    visited = 0
    while frames:
        try:
            path, node = next(frames[-1][0])
        except StopIteration:
            _, identity = frames.pop()
            if identity is not None:
                active.remove(identity)
            continue
        visited += 1
        if visited > max_nodes:
            raise ValueError("Source traversal node budget exceeded")
        if len(path) > max_depth:
            raise ValueError("Source traversal depth limit exceeded")
        if type(node) in (dict, list):
            if id(node) in active:
                raise ValueError("Source traversal cycle")
            if node:
                active.add(id(node))
                frames.append((iter(_children(node, path)), id(node)))
                continue
        elif type(node) not in (str, int, float, bool, type(None)):
            raise ValueError("Unsupported source value type")
        elif type(node) is float and not math.isfinite(node):
            raise ValueError("Non-finite source value")
        leaves[path] = node
    return leaves


def _check_json_nesting(text: str, max_depth: int) -> None:
    # RFC 8259 (2017), sections 7 and 9: strings escape structural characters;
    # parser limits are implementation policy. Zero denotes the root depth.
    depth = -1
    quoted = escaped = False
    for char in text:
        if quoted:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                quoted = False
        elif char == '"':
            quoted = True
        elif char in "[{":
            depth += 1
            if depth > max_depth:
                raise ValueError("JSON nesting depth limit exceeded")
        elif char in "]}":
            depth -= 1


def _unique_pairs(pairs: list) -> dict:
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("Duplicate JSON key")
        result[key] = value
    return result


def _reject_constant(value: str) -> NoReturn:
    raise ValueError("Non-finite JSON value")


def load_bounded_json(raw: bytes, *, max_bytes: int, max_nodes: int,
                      max_depth: int) -> Any:
    """Decode strict UTF-8 JSON after byte-size and nesting preflight.

    RFC 8259 (2017), sections 4, 6, 8.1 and 9: duplicate names refuse,
    non-finite numbers refuse, and limits remain explicit implementation policy.
    Node limits apply after decoding; byte/depth limits bound decoder exposure.
    The standard decoder's numeric and recursion limits can refuse earlier.
    YAML input uses load_bounded_yaml.
    """
    _limit(max_bytes, "byte")
    _limit(max_nodes, "node")
    _limit(max_depth, "depth", allow_zero=True)
    if type(raw) is not bytes or len(raw) > max_bytes:
        raise ValueError("JSON requires bounded bytes")
    try:
        text = raw.decode("utf-8")
        _check_json_nesting(text, max_depth)
        value = json.loads(text, object_pairs_hook=_unique_pairs,
                           parse_constant=_reject_constant)
    except (UnicodeError, json.JSONDecodeError, RecursionError) as error:
        raise ValueError("Invalid or excessive JSON input") from error
    bounded_leaves(value, max_nodes=max_nodes, max_depth=max_depth)
    return value


class _StrictSafeLoader(yaml.SafeLoader):
    """SafeLoader that refuses duplicate keys and merge keys."""

    def construct_mapping(self, node, deep=False):
        if not isinstance(node, yaml.MappingNode):
            raise ValueError("YAML mapping expected")
        seen = set()
        for key_node, _ in node.value:
            if key_node.tag == "tag:yaml.org,2002:merge":
                raise ValueError("YAML merge keys are not admitted")
            key = self.construct_object(key_node, deep=deep)
            if type(key) is not str:
                raise ValueError("Object keys must be strings")
            if key in seen:
                raise ValueError("Duplicate YAML key")
            seen.add(key)
        return super().construct_mapping(node, deep=deep)


_YAML_NODE_EVENTS = (yaml.ScalarEvent, yaml.AliasEvent,
                     yaml.SequenceStartEvent, yaml.MappingStartEvent)


def _check_yaml_events(text: str, max_depth: int, max_aliases: int) -> None:
    # The PyYAML parser emits events iteratively, so depth and alias counts are
    # checked before the recursive composer and constructor run.
    level = documents = aliases = 0
    for event in yaml.parse(text, Loader=_StrictSafeLoader):
        if isinstance(event, yaml.DocumentStartEvent):
            documents += 1
        if isinstance(event, _YAML_NODE_EVENTS):
            if level > max_depth:
                raise ValueError("YAML nesting depth limit exceeded")
            if getattr(event, "tag", None) is not None:
                raise ValueError("Explicit YAML tags are not admitted")
        if isinstance(event, yaml.AliasEvent):
            aliases += 1
            if aliases > max_aliases:
                raise ValueError("YAML alias limit exceeded")
        if isinstance(event, (yaml.SequenceStartEvent, yaml.MappingStartEvent)):
            level += 1
        elif isinstance(event, (yaml.SequenceEndEvent, yaml.MappingEndEvent)):
            level -= 1
    if documents != 1:
        raise ValueError("Exactly one YAML document required")


def load_bounded_yaml(raw: bytes, *, max_bytes: int, max_nodes: int,
                      max_depth: int, max_aliases: int) -> Any:
    """Load one strict UTF-8 YAML document under explicit caller budgets.

    Accepted domain: ``raw`` is ``bytes``; every limit is a plain ``int``
    (bool and NumPy integers refuse), ``max_bytes`` and ``max_nodes`` positive,
    ``max_depth`` and ``max_aliases`` non-negative. Byte size, nesting depth,
    alias events, explicit tags and document count are checked on the parser
    event stream before composition. Duplicate keys, merge keys and non-string
    keys refuse during construction. The result then passes bounded_leaves, so
    aliases are charged on every use and only JSON types with finite floats
    are returned (implicit timestamps, NaN and infinity refuse). YAML 1.1
    implicit resolution (for example unquoted ``yes`` as true) is unchanged.
    Limits are implementation policy, not engineering criteria.
    """
    _limit(max_bytes, "byte")
    _limit(max_nodes, "node")
    _limit(max_depth, "depth", allow_zero=True)
    _limit(max_aliases, "alias", allow_zero=True)
    if type(raw) is not bytes or len(raw) > max_bytes:
        raise ValueError("YAML requires bounded bytes")
    try:
        text = raw.decode("utf-8")
        _check_yaml_events(text, max_depth, max_aliases)
        loader = _StrictSafeLoader(text)
        try:
            value = loader.get_single_data()
        finally:
            loader.dispose()
    except (UnicodeError, yaml.YAMLError, RecursionError) as error:
        raise ValueError("Invalid or excessive YAML input") from error
    bounded_leaves(value, max_nodes=max_nodes, max_depth=max_depth)
    return value


def _field_names(names: Any) -> frozenset:
    if type(names) not in (set, frozenset) or any(
            type(name) is not str or not name for name in names):
        raise ValueError("Field declaration must be a set of nonempty strings")
    return frozenset(names)


def check_closed_fields(record: dict, *, required: set | frozenset,
                        optional: set | frozenset) -> dict:
    """Refuse a record whose field names differ from a closed declaration.

    Accepted domain: ``record`` is a plain ``dict`` with plain ``str`` keys;
    ``required`` and ``optional`` are ``set`` or ``frozenset`` of nonempty plain
    ``str``, disjoint, with at least one name in total. Missing required and
    undeclared fields both refuse, so a limiting term (for example ``revoked``)
    cannot be silently ignored. Field values are not inspected: the receipt
    marks ``terms`` as NOT_EVALUATED, and no field grants permission.
    """
    required = _field_names(required)
    optional = _field_names(optional)
    if required & optional or not required | optional:
        raise ValueError("Field declaration sets must be disjoint and nonempty")
    if type(record) is not dict or any(type(key) is not str for key in record):
        raise ValueError("Record must be an object with string keys")
    missing = sorted(required - record.keys())
    if missing:
        raise ValueError(f"Missing required fields: {', '.join(missing)}")
    undeclared = sorted(record.keys() - required - optional)
    if undeclared:
        raise ValueError(f"Undeclared fields: {', '.join(undeclared)}")
    return {"field_set": "CLOSED", "field_count": len(record),
            "terms": "NOT_EVALUATED"}


def verify_payload_inventory(payloads: dict, expected_sha256: dict,
                             references: dict) -> dict:
    """Verify an exact nonempty inventory and its declared reference endpoints.

    Every ID must appear in payloads, independently supplied digest pins and the
    reference map (an empty list declares no outgoing references). Cyclic
    references are allowed; structural cycles in bounded_leaves are not.
    The caller owns completeness of required IDs and reference extraction.
    No runtime discovery, retention, rights or engineering assessment occurs.
    The receipt applies to the supplied bytes at the time of the call only.
    """
    if any(type(item) is not dict for item in (payloads, expected_sha256, references)):
        raise ValueError("Inventory, pins and references must be objects")
    if not payloads or any(type(key) is not str or not key.strip() for key in payloads):
        raise ValueError("Nonempty inventory and IDs required")
    if set(payloads) != set(expected_sha256) or set(payloads) != set(references):
        raise ValueError("Payload, pin and reference inventories differ")
    # hashlib SHA-256 digest_size specifies the digest width; hex uses two
    # characters per byte. This is a representation length, not a design limit.
    hex_width = hashlib.sha256().digest_size * 2
    reference_count = 0
    for identity, raw in payloads.items():
        pin = expected_sha256[identity]
        if (type(raw) is not bytes or type(pin) is not str
                or not re.fullmatch(f"[0-9a-f]{{{hex_width}}}", pin)
                or hashlib.sha256(raw).hexdigest() != pin):
            raise ValueError("Payload digest mismatch or invalid pin/bytes")
        edges = references[identity]
        if (type(edges) not in (list, tuple)
                or any(type(edge) is not str or edge not in payloads for edge in edges)):
            raise ValueError("Unresolved or invalid payload reference")
        if len(set(edges)) != len(edges):
            raise ValueError("Duplicate payload reference")
        reference_count += len(edges)
    return {"integrity": "VERIFIED", "references": "VERIFIED",
            "artifact_count": len(payloads), "reference_count": reference_count,
            "inventory_completeness": "NOT_EVALUATED",
            "source_rights": "NOT_EVALUATED", "retention": "NOT_EVALUATED",
            "engineering_qualification": "NOT_EVALUATED"}


def _ids(mapping: Any, name: str) -> dict:
    if type(mapping) is not dict or not mapping:
        raise ValueError(f"{name} must be a nonempty object")
    if any(type(key) is not str or not key.strip() for key in mapping):
        raise ValueError(f"{name} IDs must be nonblank strings")
    return mapping


def verify_retained_package(retained: dict, source_sha256: dict,
                            emitted: list | tuple) -> dict:
    """Verify a replay package retains its pinned sources and resolves references.

    Accepted domain: ``retained`` is a nonempty plain ``dict`` mapping nonblank
    plain ``str`` IDs to plain ``bytes`` (the package contents, including the
    derived case and any generated check receipt). ``source_sha256`` is a
    nonempty plain ``dict`` of source ID to a lowercase SHA-256 hex pin,
    supplied independently of the package. ``emitted`` is a ``list`` or
    ``tuple`` of the plain ``str`` IDs the derived case refers to, extracted
    by the caller; a repeated ID counts once. A pin whose bytes are absent
    refuses as not retained, which is distinct from a digest mismatch: a pin
    alone prevents substitution but keeps no evidence for reproduction.
    Rerunning the case is not attempted, so reproducibility is NOT_EVALUATED.
    """
    retained = _ids(retained, "Retained package")
    source_sha256 = _ids(source_sha256, "Source pins")
    if type(emitted) not in (list, tuple):
        raise ValueError("Emitted references must be a list or tuple")
    if any(type(raw) is not bytes for raw in retained.values()):
        raise ValueError("Retained payloads must be bytes")
    # hashlib SHA-256 digest_size gives the width; hex uses two characters
    # per byte. A representation length, not a design limit.
    hex_width = hashlib.sha256().digest_size * 2
    for identity, pin in source_sha256.items():
        if type(pin) is not str or not re.fullmatch(f"[0-9a-f]{{{hex_width}}}", pin):
            raise ValueError("Invalid source pin")
        if identity not in retained:
            raise ValueError(f"Pinned source not retained: {identity}")
        if hashlib.sha256(retained[identity]).hexdigest() != pin:
            raise ValueError(f"Retained source digest mismatch: {identity}")
    for edge in emitted:
        if type(edge) is not str or edge not in retained:
            raise ValueError("Unresolved emitted reference")
    return {"integrity": "VERIFIED", "retention": "VERIFIED",
            "references": "VERIFIED", "source_count": len(source_sha256),
            "reference_count": len(set(emitted)),
            "reproducibility": "NOT_EVALUATED", "source_rights": "NOT_EVALUATED",
            "engineering_qualification": "NOT_EVALUATED"}


def _pid(value: Any, *, parent: bool = False) -> int:
    # PIDs are identifiers, not quantities: only plain int is admitted, so
    # bool, NumPy integers, floats, NaN, None, complex and text refuse.
    if type(value) is not int or value < (0 if parent else 1):
        raise ValueError("Invalid PID")
    return value


def _pid_set(values: Any, parents: dict, name: str) -> frozenset:
    if type(values) not in (set, frozenset):
        raise ValueError(f"{name} PIDs must be a set")
    for pid in values:
        if _pid(pid) not in parents:
            raise ValueError(f"{name} PID not observed")
    return frozenset(values)


def descendant_closure(parents: dict, *, seeds: set | frozenset,
                       bound: set | frozenset = frozenset()) -> frozenset:
    """Return the seeds, bound PIDs and every descendant of either.

    Accepted domain: ``parents`` is a nonempty plain ``dict`` mapping each
    observed PID (plain ``int`` >= 1) to its parent PID (plain ``int`` >= 0;
    0 or an unobserved PID places the parent outside the population).
    ``seeds`` is a nonempty and ``bound`` a possibly empty ``set`` or
    ``frozenset`` of observed PIDs. Bound owner/controller PIDs are closure
    roots, not additions after closure, so their ordinary children are kept.
    Parent cycles refuse. One snapshot does not show continuous observation.
    """
    if type(parents) is not dict or not parents:
        raise ValueError("A nonempty parent map is required")
    children: dict[int, list[int]] = {}
    for pid, parent in parents.items():
        children.setdefault(_pid(parent, parent=True), []).append(_pid(pid))
    seeds = _pid_set(seeds, parents, "Seed")
    if not seeds:
        raise ValueError("Seed PIDs must be a nonempty set")
    roots = seeds | _pid_set(bound, parents, "Bound")
    acyclic: set[int] = set()
    for start in parents:
        chain, cursor = set(), start
        while cursor in parents and cursor not in acyclic:
            if cursor in chain:
                raise ValueError("Parent PID cycle")
            chain.add(cursor)
            cursor = parents[cursor]
        acyclic |= chain
    closure, stack = set(roots), list(roots)
    while stack:
        for child in children.get(stack.pop(), ()):
            if child not in closure:
                closure.add(child)
                stack.append(child)
    return frozenset(closure)


def check_stable_closure(samples: list, *, seeds: set | frozenset,
                         bound: set | frozenset = frozenset()) -> dict:
    """Refuse unless every sampled closure has the same PIDs and parents.

    Accepted domain: ``samples`` is a plain ``list`` of two or more parent
    maps (for example initial enumeration, detail collection and final
    stability), each valid for descendant_closure with the same ``seeds`` and
    ``bound``. A descendant seen in only one sample, or a closure PID whose
    parent differs between samples (PID reuse), refuses. Processes outside
    the closure may change. Agreement between samples does not establish
    observation between them, so the receipt marks it NOT_EVALUATED.
    """
    if type(samples) is not list or len(samples) < 2:
        raise ValueError("At least two samples are required in a list")
    first = descendant_closure(samples[0], seeds=seeds, bound=bound)
    for sample in samples[1:]:
        closure = descendant_closure(sample, seeds=seeds, bound=bound)
        if closure != first or any(sample[pid] != samples[0][pid]
                                   for pid in closure):
            raise ValueError("Process population changed between samples")
    return {"closure": "STABLE", "process_count": len(first),
            "sample_count": len(samples),
            "continuous_observation": "NOT_EVALUATED"}


def _dotted(name: Any, role: str) -> tuple[str, ...]:
    # Names are identifiers, not quantities: only plain str is admitted, so
    # bool, NumPy scalars, floats, NaN, None, complex and bytes refuse.
    parts = name.split(".") if type(name) is str else None
    if not parts or any(not part.isidentifier() or keyword.iskeyword(part)
                        for part in parts):
        raise ValueError(f"Invalid {role} name: {name!r}")
    return tuple(parts)


def _name_set(values: Any, name: str) -> frozenset:
    if type(values) not in (set, frozenset) or not values:
        raise ValueError(f"{name} must be a nonempty set")
    return frozenset(values)


def check_module_closure(modules: set | frozenset, *,
                         entrypoints: set | frozenset) -> dict:
    """Refuse a runtime module inventory missing a parent or an entrypoint.

    Accepted domain: ``modules`` and ``entrypoints`` are nonempty ``set`` or
    ``frozenset`` of plain ``str``. A module name is dotted Python identifiers
    (no keywords); an entrypoint is ``module`` or ``module:attr.path``. Every
    parent package of an inventoried module (``a`` and ``a.b`` for ``a.b.c``)
    and every entrypoint module must be inventoried, since importing a module
    first executes its parents. Whether an attribute exists, where a module
    was loaded from and which bytecode ran are not inspected: the receipt
    marks them NOT_EVALUATED. The caller supplies the observed inventory.
    """
    modules = _name_set(modules, "Module inventory")
    entrypoints = _name_set(entrypoints, "Entrypoints")
    parsed = [_dotted(module, "module") for module in modules]
    targets = []
    for entry in entrypoints:
        pieces = entry.split(":") if type(entry) is str else None
        if not pieces or len(pieces) > 2:
            raise ValueError(f"Invalid entrypoint name: {entry!r}")
        _dotted(pieces[0], "entrypoint")
        if len(pieces) == 2:
            _dotted(pieces[1], "entrypoint attribute")
        targets.append(pieces[0])
    for parts in sorted(parsed):
        for end in range(1, len(parts)):
            parent = ".".join(parts[:end])
            if parent not in modules:
                raise ValueError(f"Parent module not inventoried: {parent}")
    for target in sorted(targets):
        if target not in modules:
            raise ValueError(f"Entrypoint module not inventoried: {target}")
    return {"parent_modules": "CLOSED", "entrypoints": "RESOLVED",
            "module_count": len(modules), "entrypoint_count": len(entrypoints),
            "attributes": "NOT_EVALUATED", "module_origins": "NOT_EVALUATED",
            "bytecode_identity": "NOT_EVALUATED"}
