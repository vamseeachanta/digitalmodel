"""Parametric generators for common mechanical part families (build123d / OpenCascade).

Each generator returns a build123d ``Solid``/``Part`` in a local frame (Z is the axis
or the extrusion direction, the base sits on z = 0) and has a closed-form volume
function ``<name>_volume(**same params)`` used by the tests and by callers who want a
mass estimate without the geometry kernel.

Units are whatever the caller uses (millimetres by convention). Standard sizes come
from ``standards.py``, which cites its sources; nothing here holds a tabulated value.

Simplifications, stated so a user can judge fitness:
- Threads are not modelled; a nut bore is the nominal thread diameter and a bolt shank
  is a plain cylinder of the nominal diameter.
- Nut and bolt-head chamfers are not modelled.
- Weld neck flanges: straight-cone hub, no weld bevel, no raised-face serration.
"""

from __future__ import annotations

import math


def _b3d():
    try:
        import build123d  # noqa: PLC0415
    except ImportError as exc:  # pragma: no cover - exercised only without the extra
        raise ImportError(
            "digitalmodel.cad.generators needs build123d (OpenCascade); install it with "
            "`pip install build123d`"
        ) from exc
    return build123d


def _bolt_holes(b, part, bolt_circle, n_bolts, hole_d, z0, depth, phase_deg=None):
    """Cut n through holes on a bolt circle, straddling the X axis by default."""
    if n_bolts <= 0:
        return part
    phase = 180.0 / n_bolts if phase_deg is None else phase_deg
    for k in range(n_bolts):
        a = math.radians(phase + 360.0 * k / n_bolts)
        x, y = bolt_circle / 2 * math.cos(a), bolt_circle / 2 * math.sin(a)
        hole = b.Cylinder(hole_d / 2, depth, align=(b.Align.CENTER, b.Align.CENTER, b.Align.MIN))
        part = part - hole.moved(b.Location((x, y, z0)))
    return part


def _revolve_profile(b, pts):
    """Revolve a closed (r, z) polygon about Z."""
    w = b.Wire.make_polygon([b.Vector(r, 0, z) for r, z in pts], close=True)
    return b.revolve(b.Face(w), b.Axis.Z, 360)


# ---------------------------------------------------------------- flanges


def _check_hub_bore(bore, hub_base_d, hub_weld_d):
    if not 0 <= bore < min(hub_base_d, hub_weld_d):
        raise ValueError("bore must be nonnegative and smaller than both hub diameters")


def _check_bolt_circle(od, bore, bolt_circle, n_bolts, bolt_hole_d):
    if n_bolts and not bore + bolt_hole_d < bolt_circle < od - bolt_hole_d:
        raise ValueError("bolt holes must clear the bore and outer edge")


def weld_neck_flange(od, thickness, hub_base_d, hub_weld_d, length_thru_hub, bolt_circle, n_bolts,
                     bolt_hole_d, bore, raised_face_d=None, raised_face_h=0.0):
    """Weld neck flange. Flange face on z = 0, hub towards +z.

    ``thickness`` and ``length_thru_hub`` include the raised face when ``raised_face_h`` > 0
    (the convention of the cited B16.5 tables); the raised face is the first
    ``raised_face_h`` of the thickness, with diameter ``raised_face_d``.
    """
    b = _b3d()
    _check_hub_bore(bore, hub_base_d, hub_weld_d)
    _check_bolt_circle(od, bore, bolt_circle, n_bolts, bolt_hole_d)
    rf = raised_face_h if raised_face_d else 0.0
    rb = bore / 2
    pts = [(rb, 0.0)]
    if rf > 0:
        pts += [(raised_face_d / 2, 0.0), (raised_face_d / 2, rf), (od / 2, rf)]
    else:
        pts += [(od / 2, 0.0)]
    pts += [(od / 2, thickness), (hub_base_d / 2, thickness), (hub_weld_d / 2, length_thru_hub),
            (rb, length_thru_hub)]
    part = _revolve_profile(b, pts)
    return _bolt_holes(b, part, bolt_circle, n_bolts, bolt_hole_d, rf - 1e-6 * od, thickness - rf + 2e-6 * od)


def weld_neck_flange_volume(od, thickness, hub_base_d, hub_weld_d, length_thru_hub, bolt_circle, n_bolts,
                            bolt_hole_d, bore, raised_face_d=None, raised_face_h=0.0):
    # #5364: refuse NaN and values with no physical meaning.
    v = float(thickness)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"thickness must be finite and > 0, got {thickness!r}")
    v = float(hub_base_d)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"hub_base_d must be finite and > 0, got {hub_base_d!r}")
    v = float(hub_weld_d)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"hub_weld_d must be finite and > 0, got {hub_weld_d!r}")
    v = float(n_bolts)
    if not (math.isfinite(v) and v >= 0 and float(v).is_integer()):
        raise ValueError(f"n_bolts must be a whole number >= 0, got {n_bolts!r}")
    _check_hub_bore(bore, hub_base_d, hub_weld_d)
    _check_bolt_circle(od, bore, bolt_circle, n_bolts, bolt_hole_d)
    rf = raised_face_h if raised_face_d else 0.0
    disk = math.pi / 4 * od ** 2 * (thickness - rf)
    face = math.pi / 4 * raised_face_d ** 2 * rf if rf > 0 else 0.0
    h = length_thru_hub - thickness
    r1, r2 = hub_base_d / 2, hub_weld_d / 2
    cone = math.pi * h / 3 * (r1 * r1 + r1 * r2 + r2 * r2)
    bore_v = math.pi / 4 * bore ** 2 * length_thru_hub
    holes = n_bolts * math.pi / 4 * bolt_hole_d ** 2 * (thickness - rf)
    return disk + face + cone - bore_v - holes


def asme_b16_5_weld_neck(nps, pressure_class, bore, unit="mm", raised_face_d=None, raised_face_h=0.0):
    """Weld neck flange with B16.5 dimensions from ``standards.weld_neck_dims``.
    ``bore`` (pipe ID, set by the schedule) and the raised face are inputs."""
    from .standards import weld_neck_dims  # noqa: PLC0415

    d = weld_neck_dims(nps, pressure_class, unit)
    return weld_neck_flange(d["od"], d["thickness"], d["hub_base_d"], d["hub_weld_d"], d["length_thru_hub"],
                            d["bolt_circle"], d["n_bolts"], d["bolt_hole_d"], bore, raised_face_d, raised_face_h)


def plate_flange(od, bore, thickness, bolt_circle, n_bolts, bolt_hole_d):
    """Flat ring flange (slip-on plate or blind when bore = 0) with a bolt circle."""
    _check_bolt_circle(od, bore, bolt_circle, n_bolts, bolt_hole_d)
    b = _b3d()
    part = b.Cylinder(od / 2, thickness, align=(b.Align.CENTER, b.Align.CENTER, b.Align.MIN))
    if bore > 0:
        part = part - b.Cylinder(bore / 2, thickness, align=(b.Align.CENTER, b.Align.CENTER, b.Align.MIN))
    return _bolt_holes(b, part, bolt_circle, n_bolts, bolt_hole_d, 0.0, thickness)


def plate_flange_volume(od, bore, thickness, bolt_circle, n_bolts, bolt_hole_d):
    # #5364: refuse NaN and values with no physical meaning.
    v = float(thickness)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"thickness must be finite and > 0, got {thickness!r}")
    v = float(n_bolts)
    if not (math.isfinite(v) and v >= 0 and float(v).is_integer()):
        raise ValueError(f"n_bolts must be a whole number >= 0, got {n_bolts!r}")
    _check_bolt_circle(od, bore, bolt_circle, n_bolts, bolt_hole_d)
    return math.pi / 4 * thickness * (od ** 2 - bore ** 2 - n_bolts * bolt_hole_d ** 2)


# ---------------------------------------------------------------- fasteners


def _hexagon(b, across_flats, height):
    return b.extrude(b.RegularPolygon(across_flats / 2, 6, major_radius=False), amount=height)


def _chamfer_body(b, across_flats, height, chamfer_d, ends, angle=30.0):
    """Solid of revolution that trims hexagon corners with a chamfer cone starting at diameter
    ``chamfer_d`` on the bottom ('b'), top ('t') or both ('bt') faces; ``angle`` is measured
    from the face (30 deg is usual)."""
    rc = across_flats / math.sqrt(3) * 1.001  # just past the corners
    r0 = chamfer_d / 2
    zc = (rc - r0) * math.tan(math.radians(angle))
    pts = [(0.0, 0.0)]
    pts += [(r0, 0.0), (rc, zc)] if "b" in ends else [(rc, 0.0)]
    pts += [(rc, height - zc), (r0, height)] if "t" in ends else [(rc, height)]
    pts += [(0.0, height)]
    return _revolve_profile(b, pts)


def _hex_area_in_disk(af, r):
    """Area of a regular hexagon (across flats af) intersected with a concentric disk of radius r."""
    a, rc = af / 2, af / math.sqrt(3)
    if r <= a:
        return math.pi * r * r
    if r >= rc:
        return math.sqrt(3) / 2 * af * af
    return math.pi * r * r - 6 * (r * r * math.acos(a / r) - a * math.sqrt(r * r - a * a))


def _chamfer_loss(af, chamfer_d, angle=30.0, n=2000):
    """Volume a corner chamfer removes at one end of a hexagon prism (Simpson's rule in z)."""
    rc, r0 = af / math.sqrt(3), chamfer_d / 2
    t = math.tan(math.radians(angle))
    zc = (rc - r0) * t
    if zc <= 0:
        return 0.0
    full = math.sqrt(3) / 2 * af * af
    h = zc / n
    tot = 0.0
    for i in range(n + 1):
        z = i * h
        f = full - _hex_area_in_disk(af, r0 + z / t)
        tot += f * (1 if i in (0, n) else 4 if i % 2 else 2)
    return tot * h / 3


def _cone_ring_loss(r_big, r_small, semi_angle_deg):
    """Material removed by a conical countersink (or a 45 deg-type end chamfer) from a solid
    of radius r_small up to r_big: the ring between a frustum and the inner cylinder."""
    h = (r_big - r_small) / math.tan(math.radians(semi_angle_deg))
    return math.pi * h / 3 * (r_big ** 2 + r_big * r_small + r_small ** 2) - math.pi * r_small ** 2 * h


def _end_chamfer_loss(r, c):
    """Material a 45 deg chamfer of size c removes from the end of a cylinder of radius r:
    cylinder r x c minus the frustum r -> r - c."""
    return math.pi * r * r * c - math.pi * c / 3 * (r * r + r * (r - c) + (r - c) ** 2)


def _check_countersink(csk_d, csk_angle):
    if csk_d and (csk_angle is None or not 0 < csk_angle < 180):
        raise ValueError("csk_angle must be between 0 and 180 degrees")


def hex_nut(across_flats, thickness, thread_d, chamfer_d=None, chamfer_angle=30.0, csk_d=None, csk_angle=90.0):
    """Hex nut without thread: hexagon prism with a bore of the thread diameter.

    ``chamfer_d``: corner chamfer on both faces starting at that diameter, ``chamfer_angle``
    from the face. ``csk_d``: countersink of the bore on both faces, ``csk_angle`` included angle.
    """
    _check_countersink(csk_d, csk_angle)
    b = _b3d()
    part = _hexagon(b, across_flats, thickness)
    if chamfer_d:
        part = part & _chamfer_body(b, across_flats, thickness, chamfer_d, "bt", chamfer_angle)
    r = thread_d / 2
    pts = [(0.0, 0.0)]
    if csk_d:
        hc = (csk_d / 2 - r) / math.tan(math.radians(csk_angle / 2))
        pts += [(csk_d / 2, 0.0), (r, hc), (r, thickness - hc), (csk_d / 2, thickness)]
    else:
        pts += [(r, 0.0), (r, thickness)]
    pts += [(0.0, thickness)]
    return part - _revolve_profile(b, pts)


def hex_nut_volume(across_flats, thickness, thread_d, chamfer_d=None, chamfer_angle=30.0, csk_d=None, csk_angle=90.0):
    _check_countersink(csk_d, csk_angle)
    v = float(thread_d)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"thread_d must be finite and > 0, got {thread_d!r}")
    if csk_d is not None and not (math.isfinite(float(csk_d)) and float(csk_d) >= 0):
        raise ValueError(f"csk_d must be finite and >= 0, got {csk_d!r}")
    if csk_angle is not None and not (math.isfinite(float(csk_angle)) and float(csk_angle) >= 0):
        raise ValueError(f"csk_angle must be finite and >= 0, got {csk_angle!r}")
    v = float(thickness)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"thickness must be finite and > 0, got {thickness!r}")
    v = (math.sqrt(3) / 2 * across_flats ** 2 - math.pi / 4 * thread_d ** 2) * thickness
    if chamfer_d:
        v -= 2 * _chamfer_loss(across_flats, chamfer_d, chamfer_angle)
    if csk_d:
        v -= 2 * _cone_ring_loss(csk_d / 2, thread_d / 2, csk_angle / 2)
    return v


def asme_heavy_hex_nut(size, unit="mm", chamfer_d=None):
    """Heavy hex nut with B18.2.2 across-flats and thickness (basic) from ``standards``.
    The chamfer diameter is not in the cited table, so it is an input (None = no chamfer)."""
    from .standards import heavy_hex_nut_dims  # noqa: PLC0415

    d = heavy_hex_nut_dims(size, unit)
    return hex_nut(d["across_flats"], d["thickness"], d["thread_d"], chamfer_d)


def hex_bolt(d, length, head_across_flats, head_height, chamfer_d=None, chamfer_angle=30.0, tip_chamfer=0.0):
    """Hex head bolt: head on z in [0, head_height], plain shank of diameter d below to z = -length.
    ``chamfer_d`` puts a corner chamfer (``chamfer_angle`` from the face) on the top of the head;
    ``tip_chamfer`` is a 45 deg chamfer of that radial size on the shank end."""
    b = _b3d()
    head = _hexagon(b, head_across_flats, head_height)
    if chamfer_d:
        head = head & _chamfer_body(b, head_across_flats, head_height, chamfer_d, "t", chamfer_angle)
    r, c = d / 2, tip_chamfer
    pts = [(0.0, 0.0), (r, 0.0), (r, -length + c), (r - c, -length), (0.0, -length)]
    shank = _revolve_profile(b, [p for i, p in enumerate(pts) if i == 0 or p != pts[i - 1]])
    return head + shank


def hex_bolt_volume(d, length, head_across_flats, head_height, chamfer_d=None, chamfer_angle=30.0, tip_chamfer=0.0):
    # #5364: refuse NaN and values with no physical meaning.
    v = float(length)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"length must be finite and > 0, got {length!r}")
    v = float(head_height)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"head_height must be finite and > 0, got {head_height!r}")
    v = float(tip_chamfer)
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"tip_chamfer must be finite and >= 0, got {tip_chamfer!r}")
    v = math.sqrt(3) / 2 * head_across_flats ** 2 * head_height + math.pi / 4 * d ** 2 * length
    if chamfer_d:
        v -= _chamfer_loss(head_across_flats, chamfer_d, chamfer_angle)
    if tip_chamfer:
        v -= _end_chamfer_loss(d / 2, tip_chamfer)
    return v


def stud_bolt(d, length, chamfer=0.0):
    """Fully threaded stud bolt as a plain cylinder of the nominal diameter, optional 45 deg
    end chamfers."""
    return pin(d, length, chamfer)


def stud_bolt_volume(d, length, chamfer=0.0):
    return pin_volume(d, length, chamfer)


def washer(inner_d, outer_d, thickness):
    b = _b3d()
    return _revolve_profile(b, [(inner_d / 2, 0), (outer_d / 2, 0), (outer_d / 2, thickness), (inner_d / 2, thickness)])


def washer_volume(inner_d, outer_d, thickness):
    return math.pi / 4 * (outer_d ** 2 - inner_d ** 2) * thickness


# ---------------------------------------------------------------- pins, rings, hubs


def pin(d, length, chamfer=0.0, head_d=0.0, head_h=0.0):
    """Cylindrical pin, optional 45 deg end chamfers and an optional plain head at z = 0."""
    b = _b3d()
    c = chamfer
    z0 = head_h if head_d > 0 else 0.0
    pts = [(0, 0)]
    if head_d > 0:
        pts += [(head_d / 2, 0), (head_d / 2, head_h), (d / 2, head_h)]
    else:
        pts += [(d / 2 - c, 0), (d / 2, c)]
    pts += [(d / 2, z0 + length - c), (d / 2 - c, z0 + length), (0, z0 + length)]
    return _revolve_profile(b, [p for i, p in enumerate(pts) if i == 0 or p != pts[i - 1]])


def pin_volume(d, length, chamfer=0.0, head_d=0.0, head_h=0.0):
    # #5364: refuse NaN and values with no physical meaning.
    v = float(length)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"length must be finite and > 0, got {length!r}")
    r, c = d / 2, chamfer

    def chamfer_loss():  # cylinder r, height c minus frustum r -> r - c
        return math.pi * r * r * c - math.pi * c / 3 * (r * r + r * (r - c) + (r - c) ** 2)

    v = math.pi * r * r * length - (chamfer_loss() if c > 0 else 0.0)
    if head_d > 0:
        v += math.pi / 4 * head_d ** 2 * head_h
    elif c > 0:
        v -= chamfer_loss()
    return v


def stepped_hub(sections, bore=0.0):
    """Turned part from coaxial cylinders stacked along +z: ``sections`` = [(diameter, length), ...]."""
    b = _b3d()
    pts = [(bore / 2, 0.0)]
    z = 0.0
    for dia, ln in sections:
        pts += [(dia / 2, z), (dia / 2, z + ln)]
        z += ln
    pts += [(bore / 2, z)]
    clean = [p for i, p in enumerate(pts) if i == 0 or p != pts[i - 1]]
    return _revolve_profile(b, clean)


def stepped_hub_volume(sections, bore=0.0):
    return sum(math.pi / 4 * (d * d - bore * bore) * ln for d, ln in sections)


# ---------------------------------------------------------------- padeye


def padeye(base_width, hole_height, thickness, hole_d, cheek_d=0.0, cheek_t=0.0):
    """Plate padeye: a rectangle ``base_width`` wide from the base (y = 0) up to the pin-hole
    centre at ``hole_height``, closed by a semicircle of radius base_width / 2 about the hole
    centre (tangent sides). Plate thickness along z, centred on z = 0. Optional cheek plates
    (discs of ``cheek_d``, ``cheek_t`` thick) on both faces. Geometry inputs only: proportions
    follow common practice and are not taken from a standard; size them by calculation.
    """
    b = _b3d()
    r = base_width / 2
    with b.BuildSketch() as sk:
        with b.Locations((0, hole_height / 2)):
            b.Rectangle(base_width, hole_height)
        with b.Locations((0, hole_height)):
            b.Circle(r)
        if hole_height < r:
            with b.Locations((0, -r)):
                b.Rectangle(base_width, 2 * r, mode=b.Mode.SUBTRACT)
    part = b.extrude(sk.sketch, amount=thickness / 2, both=True)
    if cheek_d > 0 and cheek_t > 0:
        for z0 in (thickness / 2, -thickness / 2 - cheek_t):
            part = part + b.Cylinder(cheek_d / 2, cheek_t, align=(b.Align.CENTER, b.Align.CENTER, b.Align.MIN)).moved(
                b.Location((0, hole_height, z0)))
    total = thickness + (2 * cheek_t if cheek_d > 0 else 0.0)
    hole = b.Cylinder(hole_d / 2, total, align=(b.Align.CENTER, b.Align.CENTER, b.Align.CENTER))
    return part - hole.moved(b.Location((0, hole_height, 0)))


def padeye_volume(base_width, hole_height, thickness, hole_d, cheek_d=0.0, cheek_t=0.0):
    # #5364: refuse NaN and values with no physical meaning.
    v = float(base_width)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"base_width must be finite and > 0, got {base_width!r}")
    v = float(hole_height)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"hole_height must be finite and > 0, got {hole_height!r}")
    v = float(thickness)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"thickness must be finite and > 0, got {thickness!r}")
    r = base_width / 2
    plate = (base_width * hole_height + math.pi * r * r / 2 - math.pi / 4 * hole_d ** 2) * thickness
    cheeks = 2 * math.pi / 4 * (cheek_d ** 2 - hole_d ** 2) * cheek_t if cheek_d > 0 and cheek_t > 0 else 0.0
    return plate + cheeks


# ---------------------------------------------------------------- clamp segment


def clamp_segment(inner_d, outer_d, length, lug_width, lug_thickness, bolt_hole_d=0.0, n_bolts_per_lug=0):
    """Half-shell clamp segment (180 deg, split on the XZ plane, body on y >= 0) with a bolting
    lug at each split face. Each lug is a block from the bore (x = inner radius) out to
    outer radius + ``lug_width``, ``lug_thickness`` thick in y from the split plane, the full
    ``length`` along z. Bolt holes run along y through the lug outside the shell.
    Requires lug_thickness < inner radius.
    """
    b = _b3d()
    ri, ro = inner_d / 2, outer_d / 2
    if lug_thickness >= ri:
        raise ValueError("lug_thickness must be smaller than the inner radius")
    with b.BuildSketch() as sk:
        b.Circle(ro)
        b.Circle(ri, mode=b.Mode.SUBTRACT)
        with b.Locations((0, -ro)):
            b.Rectangle(2 * ro + 2, 2 * ro, mode=b.Mode.SUBTRACT)
        for sgn in (1, -1):
            x0, x1 = ri, ro + lug_width
            with b.Locations((sgn * (x0 + x1) / 2, lug_thickness / 2)):
                b.Rectangle(x1 - x0, lug_thickness)
    part = b.extrude(sk.sketch, amount=length)
    if bolt_hole_d > 0 and n_bolts_per_lug > 0:
        xc = ro + lug_width / 2
        for sgn in (1, -1):
            for k in range(n_bolts_per_lug):
                zc = length * (k + 0.5) / n_bolts_per_lug
                h = b.Cylinder(bolt_hole_d / 2, lug_thickness, rotation=(-90, 0, 0),
                               align=(b.Align.CENTER, b.Align.CENTER, b.Align.MIN))
                part = part - h.moved(b.Location((sgn * xc, 0, zc)))
    return part


def clamp_segment_volume(inner_d, outer_d, length, lug_width, lug_thickness, bolt_hole_d=0.0, n_bolts_per_lug=0):
    # #5364: refuse NaN and values with no physical meaning.
    v = float(outer_d)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"outer_d must be finite and > 0, got {outer_d!r}")
    v = float(length)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"length must be finite and > 0, got {length!r}")
    v = float(lug_width)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"lug_width must be finite and > 0, got {lug_width!r}")
    v = float(lug_thickness)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"lug_thickness must be finite and > 0, got {lug_thickness!r}")
    ri, ro, t = inner_d / 2, outer_d / 2, lug_thickness

    shell = math.pi / 2 * (ro * ro - ri * ri)
    # Above the intersection with x = ri the shell no longer overlaps the lug.
    y = min(t, math.sqrt(ro * ro - ri * ri))
    strip = 0.5 * (y * math.sqrt(ro * ro - y * y) + ro * ro * math.asin(y / ro))
    overlap = strip - ri * y
    lug = (ro + lug_width - ri) * t
    area = shell + 2 * (lug - overlap)
    holes = 2 * n_bolts_per_lug * math.pi / 4 * bolt_hole_d ** 2 * t if bolt_hole_d > 0 else 0.0
    return area * length - holes


# ---------------------------------------------------------------- pipe runs


def _pipe_path(points, bend_radii):
    """Centreline of a pipe run: [("line", p, q)] and [("arc", p, q, tangent, radius, angle)] pieces.

    Each corner is a tangent arc of its bend radius, or a mitre when the radius is 0.
    """
    pts = [tuple(float(c) for c in p) for p in points]
    if not all(math.isfinite(c) for p in pts for c in p):
        raise ValueError("pipe coordinates must be finite")
    if len(pts) < 2:
        raise ValueError("a pipe run needs at least 2 points")
    n = len(pts) - 2
    radii = [float(bend_radii)] * n if isinstance(bend_radii, (int, float)) else [float(r) for r in bend_radii]
    if len(radii) != n:
        raise ValueError(f"{n} corners but {len(radii)} bend radii")
    for k, r in enumerate(radii):
        # A negative radius moved the tangent points past the corner and left the pieces
        # disconnected, so the expected volume and the solid disagreed (review of #5214).
        if not (math.isfinite(r) and r >= 0.0):
            raise ValueError(f"bend radius {k + 1} must be finite and at least 0 (0 makes a "
                             f"mitre), got {r!r}")

    def along(p, d, s):
        return tuple(a + b * s for a, b in zip(p, d))

    size = max(math.dist(pts[0], p) for p in pts)
    dirs, lens = [], []
    for p, q in zip(pts, pts[1:]):
        length = math.dist(p, q)
        if length <= 1e-9 * size:
            raise ValueError("two consecutive points coincide")
        lens.append(length)
        dirs.append(tuple((b - a) / length for a, b in zip(p, q)))
    out, at, used = [], pts[0], 0.0  # used = length of this leg taken by the previous bend
    for k, r in enumerate(radii):
        cos = max(-1.0, min(1.0, sum(a * b for a, b in zip(dirs[k], dirs[k + 1]))))
        angle = math.acos(cos)
        if angle > math.pi - 1e-6:
            raise ValueError("a corner turns back on itself; use two corners for a U-bend")
        t = r * math.tan(angle / 2)
        straight = lens[k] - used - t
        if straight < -1e-6 * size:
            raise ValueError(f"the bends at both ends of leg {k + 1} do not fit in its length "
                             f"({lens[k]:g}: {used:g} + {t:g} needed)")
        corner = pts[k + 1]
        start, end = along(corner, dirs[k], -t), along(corner, dirs[k + 1], t)
        if straight > 1e-7 * size:
            out.append(("line", at, start))
        if t > 0:
            out.append(("arc", start, end, dirs[k], r, angle))
        at, used = end, t
    straight = lens[-1] - used
    if straight < -1e-6 * size:
        raise ValueError(f"the last bend does not fit in its leg ({lens[-1]:g}: {used:g} needed)")
    if straight > 1e-7 * size:
        out.append(("line", at, pts[-1]))
    return out, dirs[0]


def pipe_run(od, points, bore=0.0, bend_radii=0.0):
    """Round pipe, tube or bar along a path of centreline points.

    bend_radii: centreline radius at each corner (one value for all, or a list); 0 makes a mitre.
    The ends are cut square. A U-bend needs two corners.
    """
    if not 0 <= bore < od:
        raise ValueError("bore must be at least 0 and smaller than od")
    b = _b3d()
    pieces, first = _pipe_path(points, bend_radii)
    edges, at = [], pieces[0][1]
    for pc in pieces:  # chained, so that neighbouring edges share their end point exactly
        if pc[0] == "line":
            edges.append(b.Edge.make_line(at, pc[2]))
        else:
            edges.append(b.Edge.make_tangent_arc(at, pc[3], pc[2]))
        at = pc[2]
    plane = b.Plane(origin=pieces[0][1], z_dir=first)
    inner = [b.Wire.make_circle(bore / 2, plane)] if bore > 0 else []
    face = b.Face(b.Wire.make_circle(od / 2, plane), inner)
    return b.sweep(face, path=b.Wire(edges), transition=b.Transition.RIGHT)


def pipe_run_volume(od, points, bore=0.0, bend_radii=0.0):
    """Section area times centreline length. Exact for bends (Pappus) and for mitres (cut on the bisector)."""
    if not 0 <= bore < od:
        raise ValueError("bore must be at least 0 and smaller than od")
    pieces, _ = _pipe_path(points, bend_radii)
    length = sum(math.dist(p[1], p[2]) if p[0] == "line" else p[4] * p[5] for p in pieces)
    return math.pi / 4 * (od ** 2 - bore ** 2) * length


# ---------------------------------------------------------------- registry

# ---------------------------------------------------------------- L bracket (#5906)


def _l_bracket_check(length, width, thickness, flange_height, flange_thickness, fillet_r):
    """Refuse an L bracket that cannot be built: non-finite or non-positive sizes, or a root
    fillet that does not fit between the arm top and the flange top or along the arm."""
    vals = dict(length=length, width=width, thickness=thickness, flange_height=flange_height,
                flange_thickness=flange_thickness)
    for name, v in vals.items():
        v = float(v)
        if not (math.isfinite(v) and v > 0):
            raise ValueError(f"{name} must be finite and > 0, got {v!r}")
    r = float(fillet_r)
    if not (math.isfinite(r) and r >= 0):
        raise ValueError(f"fillet_r must be finite and >= 0, got {fillet_r!r}")
    if flange_height <= thickness:
        raise ValueError("flange_height must exceed the arm thickness")
    if r >= flange_height - thickness or r >= length:
        raise ValueError("fillet_r must be smaller than flange_height - thickness and than length")


def l_bracket_profile(length, width, thickness, flange_height, flange_thickness, fillet_r=0.0):
    """Closed (x, z) outline of the L bracket, counter-clockwise, as a list of segments.

    Each segment is ``("line", p0, p1)`` or ``("arc", p0, centre, p1)`` (a quarter circle).
    The flange (wall plate) occupies x in [-flange_thickness, 0], z in [0, flange_height];
    the arm occupies x in [0, length], z in [0, thickness]; the concave root corner at
    (0, thickness) carries a fillet of radius ``fillet_r``. The solid is this outline
    extruded along +y by ``width``. Shared by the build123d solid and the gmsh mesher.
    """
    _l_bracket_check(length, width, thickness, flange_height, flange_thickness, fillet_r)
    L, t, h, tf, r = length, thickness, flange_height, flange_thickness, fillet_r
    segs = [("line", (-tf, 0.0), (L, 0.0)), ("line", (L, 0.0), (L, t))]
    if r > 0:
        segs += [("line", (L, t), (r, t)), ("arc", (r, t), (r, t + r), (0.0, t + r)),
                 ("line", (0.0, t + r), (0.0, h))]
    else:
        segs += [("line", (L, t), (0.0, t)), ("line", (0.0, t), (0.0, h))]
    segs += [("line", (0.0, h), (-tf, h)), ("line", (-tf, h), (-tf, 0.0))]
    return segs


def l_bracket(length, width, thickness, flange_height, flange_thickness, fillet_r=0.0):
    """L bracket: a wall flange and a cantilever arm, one extruded outline (see
    ``l_bracket_profile``). Fixed face x = -flange_thickness, arm tip face x = length,
    width along +y from y = 0. Generic proportions, not taken from a standard."""
    b = _b3d()
    edges = []
    for seg in l_bracket_profile(length, width, thickness, flange_height, flange_thickness, fillet_r):
        if seg[0] == "line":
            (x0, z0), (x1, z1) = seg[1], seg[2]
            edges.append(b.Edge.make_line(b.Vector(x0, 0, z0), b.Vector(x1, 0, z1)))
        else:
            (x0, z0), (cx, cz), (x1, z1) = seg[1], seg[2], seg[3]
            a = math.radians(-45.0)  # arc midpoint, bisecting the quarter circle towards the corner
            mid = b.Vector(cx + fillet_r * math.sin(a), 0, cz + fillet_r * -math.cos(a))
            edges.append(b.Edge.make_three_point_arc(b.Vector(x0, 0, z0), mid, b.Vector(x1, 0, z1)))
    face = b.Face(b.Wire(edges))
    return b.extrude(face, amount=width, dir=(0, 1, 0))


def l_bracket_volume(length, width, thickness, flange_height, flange_thickness, fillet_r=0.0):
    """Flange plus arm plus the root fillet fill, (r^2 - pi r^2 / 4), times the width."""
    _l_bracket_check(length, width, thickness, flange_height, flange_thickness, fillet_r)
    area = flange_thickness * flange_height + length * thickness + fillet_r ** 2 * (1 - math.pi / 4)
    return area * width


GENERATORS = {
    "weld_neck_flange": (weld_neck_flange, weld_neck_flange_volume),
    "plate_flange": (plate_flange, plate_flange_volume),
    "hex_nut": (hex_nut, hex_nut_volume),
    "hex_bolt": (hex_bolt, hex_bolt_volume),
    "stud_bolt": (stud_bolt, stud_bolt_volume),
    "washer": (washer, washer_volume),
    "pin": (pin, pin_volume),
    "stepped_hub": (stepped_hub, stepped_hub_volume),
    "padeye": (padeye, padeye_volume),
    "clamp_segment": (clamp_segment, clamp_segment_volume),
    "pipe_run": (pipe_run, pipe_run_volume),
    "l_bracket": (l_bracket, l_bracket_volume),
}


def generate(family: str, **params):
    """Build one part: ``generate("plate_flange", od=200, bore=100, ...)``. The base of a
    future ``cad_generate(family, params)`` tool."""
    try:
        fn = GENERATORS[family][0]
    except KeyError as exc:
        raise KeyError(f"unknown family {family!r}; known: {sorted(GENERATORS)}") from exc
    return fn(**params)


def expected_volume(family: str, **params) -> float:
    return GENERATORS[family][1](**params)
