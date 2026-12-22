"""Animation of the strongest gusts of the hour and their averaging periods, for the HTML edition.

The record is the one in Figure 1 (seed 0 of the spectrum study). Only the
zoom of Figure 1 is animated, 900 s to 1400 s, where the largest 1 min, 30 s
and 3 s means of the whole hour fall. The record and its running 1 min and
30 s means draw themselves at a steady pace; each period's largest mean of the
hour appears once, when the trace reaches the end of its window, and stays.
The hourly mean and the largest 10 min mean, whose window spans the view, are
fixed references from the first frame. Nothing moves except the cursor and the
reveal, so nothing bounces. The last frame is the zoom of Figure 1 and Table 1.

Everything is inline: an SVG with the traces drawn once, the record slice as
JSON, and a small script that only moves a clip edge and shows marks. No
external request. With reduced motion asked for, the page shows the last frame
and plays only on request. Output depends only on the register and the seed,
so two builds give the same text.
"""
from __future__ import annotations

import json
from html import escape

from digitalmodel.wind.mooring import averaging_trace
from digitalmodel.wind.mooring_figures import _STYLE, GRID, INK, PERIOD_COLOURS, RECORD, _scale, _spread, _text, _tint

WIDTH, HEIGHT = 1160, 524
A = dict(left=60, right=800, top=78, bottom=400)      # the zoom of Figure 1
C = dict(left=1000, right=1140, top=118, bottom=400)  # largest mean in the hour over the hourly mean
LO, HI = 20.0, 38.0
ZOOM = (900.0, 1400.0)     # Figure 1's zoom: the strongest gusts of the hour
PRE = 60.0                 # record kept before the zoom, so the running 1 min mean starts full
RUNNING = ("1 min", "30 s")  # running means drawn as traces
EVENTS = ("1 min", "30 s", "3 s")  # largest means that fall in the zoom and appear when reached
DIGITS = 4
ORDER = ("1 h", "10 min", "1 min", "30 s", "3 s")
SECONDS_PER_PLAY = 30.0    # 500 s of wind in about 30 s: about 17 times real time


def animation_data(seed: int = 0, dt: float = 0.5) -> dict:
    """The record slice (m/s, rounded to DIGITS), the zoom and each period's largest mean of the hour."""
    speed, rows = averaging_trace(seed, dt)
    t0, t1 = ZOOM
    k0, k1 = int(round((t0 - PRE)/dt)), int(round(t1/dt))
    return dict(dt=dt, u0=round(rows[0]["formula_m_s"], 6), t0=t0, t1=t1, pre=PRE, lo=LO, hi=HI,
                speed=[round(float(v), DIGITS) for v in speed[k0:k1]],
                periods=[dict(key=r["period"], seconds=r["seconds"], colour=PERIOD_COLOURS[r["period"]],
                              formula=round(r["formula_m_s"], 6), peak=round(r["record_m_s"], 6),
                              start=r["start_s"], end=r["end_s"]) for r in rows])


def _running(data: dict, seconds: float) -> list[tuple[float, float]]:
    """Trailing mean of the slice, at each window end time inside the zoom (complete windows only)."""
    speed, dt, start = data["speed"], data["dt"], data["t0"] - data["pre"]
    n = int(round(seconds/dt))
    prefix = [0.0]
    for v in speed:
        prefix.append(prefix[-1] + v)
    out = []
    for j in range(n, len(speed) + 1):
        t = start + j*dt
        if t >= data["t0"]:
            out.append((t, (prefix[j] - prefix[j-n])/n))
    return out


def final_peaks(data: dict) -> dict[str, tuple[float, float, float]]:
    """Largest mean per period, as the last frame shows it: ``(value, start_s, end_s)``.

    For the periods whose largest window ends inside the zoom, the value is
    recomputed from the embedded slice (first window wins a tie, as in
    ``numpy.argmax``); the hour and 10 min references are the embedded values.
    """
    out = {}
    for p in data["periods"]:
        if p["key"] in EVENTS:
            run = _running(data, p["seconds"])
            best = max(range(len(run)), key=lambda i: (run[i][1], -i))
            end, value = run[best]
            out[p["key"]] = (value, end - p["seconds"], end)
        else:
            out[p["key"]] = (p["peak"], p["start"], p["end"])
    return out


def _polyline(points, sx, sy, colour, width, extra=""):
    pts = " ".join(f"{sx(t):.1f},{sy(v):.1f}" for t, v in points)
    return f'<polyline points="{pts}" fill="none" stroke="{colour}" stroke-width="{width}"{extra}/>'


def svg(data: dict) -> str:
    """The whole drawing; the script only moves the clip edge and the cursor and shows the peak marks."""
    u0, dt, t0, t1 = data["u0"], data["dt"], data["t0"], data["t1"]
    by = {p["key"]: p for p in data["periods"]}
    sx, sy = _scale(t0, t1, A["left"], A["right"]), _scale(LO, HI, A["bottom"], A["top"])
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" id="wind-anim-svg" width="{WIDTH}" height="{HEIGHT}" '
           f'viewBox="0 0 {WIDTH} {HEIGHT}" role="img" aria-labelledby="wind-anim-title wind-anim-desc">',
           '<title id="wind-anim-title">Animation: the strongest gusts of the hour and their averaging periods, at 10 m</title>',
           '<desc id="wind-anim-desc">The 500 s of the Figure 1 record that hold the largest 1 min, 30 s and 3 s means of '
           'the hour draw themselves with the running 1 min and 30 s means. Each largest mean appears when the trace '
           'reaches the end of its window. The hourly mean and the largest 10 min mean are fixed references. The right '
           'panel divides each largest mean by the hourly mean and squares it to give the force ratio. The last frame '
           'matches the zoom of Figure 1 and Table 1.</desc>',
           '<rect width="100%" height="100%" fill="#fbfcfd"/>', _STYLE,
           _text(15, 26, f"The strongest gusts of the hour: {t0:g} s to {t1:g} s of the Figure 1 record (m/s at 10 m)", "t"),
           _text(15, 46, f"NPD (Froya) spectrum about the hourly mean of {u0:.3f} m/s, seed 0, 0.5 s steps. Simulated, "
                 "not measured. The largest 1 min, 30 s and 3 s means of the whole hour all fall in this view.", "s")]
    for u in range(20, 40, 5):
        out.append(f'<line x1="{A["left"]}" x2="{A["right"]}" y1="{sy(u):.1f}" y2="{sy(u):.1f}" stroke="{GRID}"/>')
        out.append(_text(A["left"]-8, sy(u)+4, f"{u}", "s", "end"))
    t = t0
    while t <= t1:
        out.append(f'<line x1="{sx(t):.1f}" x2="{sx(t):.1f}" y1="{A["top"]}" y2="{A["bottom"]}" stroke="{GRID}"/>')
        out.append(_text(sx(t), A["bottom"]+16, f"{t:g} s", "s", "middle"))
        t += 50
    # Fixed references: the hourly mean and the largest 10 min mean (its window spans the view).
    for key, text in (("1 h", "hourly mean"), ("10 min", "largest 10 min mean")):
        p = by[key]
        y = sy(p["peak"])
        out.append(f'<line x1="{A["left"]}" x2="{A["right"]}" y1="{y:.1f}" y2="{y:.1f}" stroke="{p["colour"]}" '
                   f'stroke-width="3" stroke-dasharray="10 4"><title>{escape(text.capitalize())}: {p["peak"]:.2f} m/s, '
                   f'{p["start"]:g} to {p["end"]:g} s</title></line>')
    # Traces, revealed by the clip edge.
    first = int(round(data["pre"]/dt))
    record = [(t0 + (k - first)*dt, v) for k, v in enumerate(data["speed"]) if k >= first]
    out.append(f'<clipPath id="wa-clip"><rect id="wa-clip-rect" x="{A["left"]-2}" y="{A["top"]-12}" '
               f'width="{A["right"]-A["left"]+4}" height="{A["bottom"]-A["top"]+24}"/></clipPath>')
    out.append('<g clip-path="url(#wa-clip)">')
    out.append(_polyline(record, sx, sy, _tint(RECORD, 0.85), 1.1))
    for key in RUNNING:
        out.append(_polyline(_running(data, by[key]["seconds"]), sx, sy, by[key]["colour"], 2.2,
                             ' stroke-linejoin="round"' + ('' if key == "1 min" else ' stroke-dasharray="6 3"')))
    out.append("</g>")
    out.append(f'<line id="wa-cursor" x1="{A["right"]}" x2="{A["right"]}" y1="{A["top"]}" y2="{A["bottom"]}" '
               f'stroke="{INK}" stroke-width="1.2"/>')
    # Largest mean of the hour on each short period: shown once its window is complete.
    for key in EVENTS:
        p = by[key]
        y, x0, x1 = sy(p["peak"]), sx(p["start"]), sx(p["end"])
        c = p["colour"]
        out.append(f'<g class="wa-peak" data-key="{key}" data-end="{p["end"]:g}">'
                   f'<line x1="{x0:.1f}" x2="{x1:.1f}" y1="{y:.1f}" y2="{y:.1f}" stroke="{c}" stroke-width="6"/>'
                   f'<line x1="{x0:.1f}" x2="{x0:.1f}" y1="{y-8:.1f}" y2="{y+8:.1f}" stroke="{c}" stroke-width="2"/>'
                   f'<line x1="{x1:.1f}" x2="{x1:.1f}" y1="{y-8:.1f}" y2="{y+8:.1f}" stroke="{c}" stroke-width="2"/>'
                   + _text(x0, y-11, key, "b h") +
                   f'<title>Largest {escape(key)} mean of the hour: {p["peak"]:.2f} m/s, {p["start"]:g} to {p["end"]:g} s</title></g>')
    # Right edge: formula triangles and fixed labels, placed once.
    labels = []
    for key in ORDER:
        p = by[key]
        fy = sy(p["formula"])
        out.append(f'<path d="M{A["right"]} {fy:.1f} l9 -5 v10 z" fill="{p["colour"]}" stroke="{INK}" stroke-width="0.5">'
                   f'<title>Formula {escape(key)}: {p["formula"]:.2f} m/s</title></path>')
        labels.append((key, sy(p["peak"])))
    ys = _spread([y for _, y in labels], 17, A["top"], A["bottom"])
    out.append(_text(A["right"]+16, A["top"]-12, "Largest mean in the hour", "s b"))
    for (key, _), ly in zip(labels, ys):
        p = by[key]
        cls = "b wa-label" if key in EVENTS else "b"
        out.append(f'<text class="{cls}" data-key="{key}" x="{A["right"]+16}" y="{ly+4:.1f}" fill="{p["colour"]}">'
                   f'{escape(key)}: {p["peak"]:.2f}</text>')
    # Panel C: speed and force over the hourly mean, at their final values.
    out.append(_text(C["left"]-60, C["top"]-34, "Over the hourly mean", "b"))
    out.append(_text(C["left"]-60, C["top"]-18, "pale: speed; solid: force", "s"))
    sc = _scale(0, 2.0, C["left"], C["right"])
    for v in (0, 1, 2):
        dash = ' stroke-dasharray="5 3"' if v == 1 else ""
        out.append(f'<line x1="{sc(v):.1f}" x2="{sc(v):.1f}" y1="{C["top"]}" y2="{C["bottom"]}" '
                   f'stroke="{INK if v == 1 else GRID}"{dash}/>')
        out.append(_text(sc(v), C["bottom"]+14, f"{v}", "s", "middle"))
    rowh = (C["bottom"]-C["top"])/len(ORDER)
    for k, key in enumerate(ORDER):
        p = by[key]
        y = C["top"] + k*rowh + 8
        c, g = p["colour"], p["peak"]/u0
        cls = ' class="wa-ratio"' if key in EVENTS else ""
        out.append(_text(C["left"]-8, y+11, key, "b", "end"))
        out.append(f'<g{cls} data-key="{key}"><rect x="{C["left"]}" y="{y:.1f}" height="12" width="{sc(g)-C["left"]:.1f}" '
                   f'fill="{_tint(c, 0.35)}" stroke="{c}" stroke-width="0.6"/><rect x="{C["left"]}" y="{y+14:.1f}" '
                   f'height="12" width="{sc(g*g)-C["left"]:.1f}" fill="{c}" stroke="{INK}" stroke-width="0.6"/>'
                   + _text(C["left"]-8, y+26, f"{g:.2f} \u2192 {g*g:.2f}", "s", "end") +
                   f'<title>Largest {escape(key)} mean over the hourly mean: speed {g:.3f}, force {g*g:.3f}</title></g>')
    out.append(f'<text id="wa-now" x="{A["left"]}" y="{A["bottom"]+44}" class="b">'
               'All three largest short means of the hour are marked.</text>')
    out.append(_text(15, HEIGHT-46, "Pale: the record, 0.5 s samples. Solid: running 1 min mean; dashed: running 30 s mean, each "
                     "drawn at the end of its window. Long dashes: hourly mean and largest 10 min mean.", "s"))
    out.append(_text(15, HEIGHT-30, "Thick bar: the window of the largest mean of the hour on that period, at its level. "
                     "Triangle at the right edge: conversion formula.", "s"))
    g3 = by["3 s"]["peak"]/u0
    out.append(_text(15, HEIGHT-14, f"Force follows the speed squared: the 3 s gust {round((g3-1)*100)} % above the hourly mean "
                     f"pushes {round((g3*g3-1)*100)} % harder.", "s"))
    out.append(f'<text x="18" y="{(A["top"]+A["bottom"])/2:.0f}" class="s" '
               f'transform="rotate(-90 18 {(A["top"]+A["bottom"])/2:.0f})" text-anchor="middle">Wind speed (m/s)</text>')
    out.append("</svg>")
    return "\n".join(out)


def widget(number: int = 1, data: dict | None = None) -> str:
    """The animation block: figure, controls and the embedded record slice."""
    data = animation_data() if data is None else data
    payload = json.dumps(data, separators=(",", ":"), sort_keys=True)
    return (f'<figure class="anim" id="wind-anim" aria-label="Animation {number}">{svg(data)}'
            '<div class="anim-controls"><button type="button" id="wa-play" aria-pressed="false">Play</button>'
            '<label for="wa-scrub">Time in the hour</label>'
            f'<input type="range" id="wa-scrub" min="{data["t0"]:g}" max="{data["t1"]:g}" step="0.5" value="{data["t1"]:g}">'
            f'<output id="wa-time" for="wa-scrub">{data["t1"]:g} s</output></div>'
            '<noscript><p>The animation needs JavaScript. Figure 1 below shows its last frame.</p></noscript></figure>'
            f'<script type="application/json" id="wind-anim-data">{payload}</script>')


ANIMATION_CSS = """
.anim{border:1px solid var(--line);background:#fbfcfd;padding:0 0 8px}
.anim .wa-peak,.anim .wa-label,.anim .wa-ratio{transition:opacity .6s ease}
.anim .off{opacity:0}
.anim-controls{display:flex;gap:12px;align-items:center;flex-wrap:wrap;padding:6px 15px;font-size:.92rem}
.anim-controls button{font:inherit;border:1px solid #5a5a5a;background:#fff;border-radius:4px;padding:4px 14px;cursor:pointer;min-width:5.5em}
.anim-controls button:focus-visible,.anim-controls input:focus-visible{outline:3px solid #0b4f8a;outline-offset:2px}
.anim-controls input{flex:1;min-width:200px;accent-color:#0072B2}.anim-controls output{font-variant-numeric:tabular-nums;min-width:5em}
@media (prefers-reduced-motion: reduce){.anim .wa-peak,.anim .wa-label,.anim .wa-ratio{transition:none}}
@media print{.anim-controls{display:none}.anim .off{opacity:1}}
"""

ANIMATION_JS = """
(function(){var root=document.getElementById('wind-anim'),src=document.getElementById('wind-anim-data');if(!root||!src)return;
var D=JSON.parse(src.textContent),t0=D.t0,t1=D.t1,L=%(al)s,R=%(ar)s,DUR=%(dur)s;
function sx(t){return L+(t-t0)*(R-L)/(t1-t0);}
var clip=root.querySelector('#wa-clip-rect'),cursor=root.querySelector('#wa-cursor'),nowt=root.querySelector('#wa-now'),
play=root.querySelector('#wa-play'),scrub=root.querySelector('#wa-scrub'),out=root.querySelector('#wa-time');
var ev=D.periods.filter(function(p){return p.end>t0&&p.end<=t1&&p.seconds<600;}).sort(function(a,b){return a.end-b.end;});
function marks(key){return root.querySelectorAll('[data-key="'+key+'"].wa-peak,[data-key="'+key+'"].wa-label,[data-key="'+key+'"].wa-ratio');}
function draw(t){t=Math.max(t0,Math.min(t1,t));var x=sx(t).toFixed(1);
clip.setAttribute('width',(x-L+2).toFixed(1));cursor.setAttribute('x1',x);cursor.setAttribute('x2',x);
var said='Watch for the largest 1 min, 30 s and 3 s means of the hour.';
ev.forEach(function(p){var on=t>=p.end;marks(p.key).forEach(function(m){m.classList.toggle('off',!on);});
if(on)said='Largest '+p.key+' mean of the hour: '+p.peak.toFixed(2)+' m/s, '+p.start+' to '+p.end+' s.';});
if(t>=t1)said='All three largest short means of the hour are marked.';
nowt.textContent=said;scrub.value=t;out.textContent=Math.round(t)+' s';cur=t;}
var cur=t1,playing=false,last=0,raf=0,rate=(t1-t0)/(DUR*1000);
function stop(){playing=false;play.textContent='Play';play.setAttribute('aria-pressed','false');cancelAnimationFrame(raf);}
function tick(ts){if(!playing)return;var d=last?ts-last:0;last=ts;var t=cur+d*rate;if(t>=t1){draw(t1);stop();return;}draw(t);raf=requestAnimationFrame(tick);}
function start(){if(cur>=t1)cur=t0;playing=true;last=0;play.textContent='Pause';play.setAttribute('aria-pressed','true');raf=requestAnimationFrame(tick);}
play.addEventListener('click',function(){playing?stop():start();});
scrub.addEventListener('input',function(){stop();draw(+scrub.value);});
addEventListener('beforeprint',function(){stop();draw(t1);});
draw(t1);
var calm=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches;
if(!calm&&'IntersectionObserver' in window){var seen=false,io=new IntersectionObserver(function(es){es.forEach(function(e){if(e.isIntersecting&&!seen){seen=true;io.disconnect();cur=t0;start();}});},{threshold:0.5});io.observe(root);}
})();
""" % dict(al=A["left"], ar=A["right"], dur=f"{SECONDS_PER_PLAY:g}")
