"""Animation of one hour of wind and its averaging periods, for the HTML edition.

The record is the one in Figure 1 (seed 0 of the spectrum study). It draws
itself over the hour while the trailing mean on each averaging period sweeps
along it; the window of the largest mean so far on each period is marked, and
a side panel turns the largest speeds into forces (force follows the speed
squared). The last frame is the state of Figure 1 and Table 1.

Everything is inline: an SVG skeleton, the record as JSON, and a small script.
No external request. With reduced motion asked for, the page shows the last
frame and plays only on request. Output depends only on the register and the
seed, so two builds give the same text.
"""
from __future__ import annotations

import json
from html import escape

from digitalmodel.wind.mooring import averaging_trace
from digitalmodel.wind.mooring_figures import _STYLE, GRID, INK, PERIOD_COLOURS, RECORD, _scale, _text, _tint

WIDTH, HEIGHT = 1160, 640
A = dict(left=60, right=820, top=74, bottom=262)      # the whole hour
B = dict(left=60, right=820, top=318, bottom=528)     # lens: the last LENS seconds
C = dict(left=930, right=1140, top=318, bottom=528)   # largest so far over hourly mean
LO, HI = 10.0, 38.0
LENS = 240.0
DIGITS = 4
ORDER = ("1 h", "10 min", "1 min", "30 s", "3 s")


def animation_data(seed: int = 0, dt: float = 0.5) -> dict:
    """The record (m/s, rounded to DIGITS) and the periods, as embedded in the page."""
    speed, rows = averaging_trace(seed, dt)
    u0 = rows[0]["formula_m_s"]
    return dict(dt=dt, u0=round(u0, 6), lens=LENS, lo=LO, hi=HI,
                speed=[round(float(v), DIGITS) for v in speed],
                periods=[dict(key=r["period"], seconds=r["seconds"], colour=PERIOD_COLOURS[r["period"]],
                              formula=round(r["formula_m_s"], 6)) for r in rows])


def final_peaks(data: dict) -> dict[str, tuple[float, float, float]]:
    """Largest complete mean per period from the embedded record, as the script computes it.

    Returns ``(value, start_s, end_s)``. The hour is the mean of the whole record.
    First window wins a tie, as in ``numpy.argmax``.
    """
    speed, dt = data["speed"], data["dt"]
    prefix = [0.0]
    for v in speed:
        prefix.append(prefix[-1] + v)
    out = {}
    for p in data["periods"]:
        n = int(round(p["seconds"]/dt))
        best, at = -1.0, 0
        for j in range(len(speed) - n + 1):
            m = (prefix[j+n] - prefix[j])/n
            if m > best:
                best, at = m, j
        out[p["key"]] = (best, at*dt, (at+n)*dt)
    return out


def _axes(box, t0, t1):
    """Speed grid of one panel; the time grid is drawn by the caller (the lens moves)."""
    sx, sy = _scale(t0, t1, box["left"], box["right"]), _scale(LO, HI, box["bottom"], box["top"])
    parts = []
    for u in range(10, 40, 5):
        parts.append(f'<line x1="{box["left"]}" x2="{box["right"]}" y1="{sy(u):.1f}" y2="{sy(u):.1f}" stroke="{GRID}"/>')
        parts.append(_text(box["left"]-8, sy(u)+4, f"{u}", "s", "end"))
    return sx, sy, parts


def svg(data: dict) -> str:
    """Skeleton: axes, labels and empty marks that the script fills."""
    u0 = data["u0"]
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" id="wind-anim-svg" width="{WIDTH}" height="{HEIGHT}" '
           f'viewBox="0 0 {WIDTH} {HEIGHT}" role="img" aria-labelledby="wind-anim-title wind-anim-desc">',
           '<title id="wind-anim-title">Animation: one hour of wind and its averaging periods, at 10 m</title>',
           '<desc id="wind-anim-desc">The wind speed record of Figure 1 draws itself over one hour. Bars show the '
           'trailing mean on each averaging period; thick bars mark the window of the largest mean so far. The '
           'right panel divides the largest speeds by the hourly mean and squares them to give the force ratio. '
           'The last frame matches Figure 1 and Table 1.</desc>',
           '<rect width="100%" height="100%" fill="#fbfcfd"/>', _STYLE,
           _text(15, 26, "One hour of wind: the running means and the largest mean on each period (m/s at 10 m)", "t"),
           _text(15, 46, f"Same synthetic record as Figure 1: NPD (Froya) spectrum about the hourly mean of {u0:.3f} m/s, "
                 "seed 0, 0.5 s steps. Simulated, not measured.", "s")]
    # Panel A: the whole hour.
    sx, sy, parts = _axes(A, 0, 3600)
    out += parts
    for t in range(0, 3601, 600):
        out.append(f'<line x1="{sx(t):.1f}" x2="{sx(t):.1f}" y1="{A["top"]}" y2="{A["bottom"]}" stroke="{GRID}"/>')
        out.append(_text(sx(t), A["bottom"]+16, f"{t} s", "s", "middle"))
    points = " ".join(f"{sx(k*data['dt']):.1f},{sy(v):.1f}" for k, v in enumerate(data["speed"]))
    out.append(f'<clipPath id="wa-clip"><rect id="wa-clip-rect" x="{A["left"]}" y="{A["top"]-4}" '
               f'width="{A["right"]-A["left"]}" height="{A["bottom"]-A["top"]+8}"/></clipPath>')
    out.append(f'<polyline clip-path="url(#wa-clip)" points="{points}" fill="none" stroke="{_tint(RECORD, 0.8)}" '
               'stroke-width="0.7"/>')
    out.append(f'<rect id="wa-lens" y="{A["top"]}" height="{A["bottom"]-A["top"]}" x="{A["left"]}" width="0" '
               f'fill="none" stroke="{INK}" stroke-width="1" stroke-dasharray="4 3"/>')
    out.append(f'<line id="wa-cursor" x1="{A["left"]}" x2="{A["left"]}" y1="{A["top"]}" y2="{A["bottom"]}" '
               f'stroke="{INK}" stroke-width="1.2"/>')
    for p in data["periods"]:
        c, key = p["colour"], p["key"]
        fy = sy(p["formula"])
        out.append(f'<path d="M{A["right"]} {fy:.1f} l9 -5 v10 z" fill="{c}" stroke="{INK}" stroke-width="0.5">'
                   f'<title>Formula {escape(key)}: {p["formula"]:.2f} m/s</title></path>')
        out.append(f'<line class="wa-now-a" data-key="{key}" stroke="{c}" stroke-width="3" stroke-opacity="0.75"/>')
        out.append(f'<g class="wa-peak" data-key="{key}"><rect height="7" fill="{c}" stroke="{INK}" stroke-width="0.6"/>'
                   f'<title></title></g>')
        out.append(f'<text class="wa-peak-label b" data-key="{key}" x="{A["right"]+16}" fill="{c}"></text>')
    out.append(_text(A["right"]+16, A["top"]-6, "Largest mean so far", "s b"))
    # Panel B: the lens.
    out += _axes(B, 0, LENS)[2]
    out.append('<g id="wa-lens-ticks"></g>')
    out.append(f'<polyline id="wa-lens-trace" fill="none" stroke="{RECORD}" stroke-width="1.3"/>')
    for p in data["periods"]:
        out.append(f'<g class="wa-now-b" data-key="{p["key"]}"><line stroke="{p["colour"]}" stroke-width="5"/>'
                   f'<line class="e0" stroke="{p["colour"]}" stroke-width="2"/><line class="e1" stroke="{p["colour"]}" stroke-width="2"/></g>')
    out.append(_text(B["left"], B["top"]-8, f"Zoom: the last {LENS:g} s. Each bar spans the trailing window of its period, "
                     "at its mean; the hour bar is the mean so far.", "s"))
    out.append(f'<text id="wa-now" x="{B["left"]}" y="{B["bottom"]+38}" class="b"></text>')
    # Panel C: speed and force over the hourly mean.
    out.append(_text(C["left"]-10, C["top"]-26, "Largest so far over the hourly mean", "b"))
    out.append(_text(C["left"]-10, C["top"]-10, "pale: speed V/V1h; solid: force (V/V1h)\u00b2", "s"))
    sc = _scale(0, 2.4, C["left"], C["right"])
    for v in (0, 1, 2):
        dash = ' stroke-dasharray="5 3"' if v == 1 else ""
        out.append(f'<line x1="{sc(v):.1f}" x2="{sc(v):.1f}" y1="{C["top"]}" y2="{C["bottom"]}" '
                   f'stroke="{INK if v == 1 else GRID}"{dash}/>')
        out.append(_text(sc(v), C["bottom"]+14, f"{v}", "s", "middle"))
    rowh = (C["bottom"]-C["top"])/len(ORDER)
    for k, p in enumerate(data["periods"]):
        y = C["top"] + k*rowh + 6
        c = p["colour"]
        g2 = (p["formula"]/u0)**2
        out.append(_text(C["left"]-10, y+11, p["key"], "b", "end"))
        out.append(f'<g class="wa-ratio" data-key="{p["key"]}"><rect class="v" x="{C["left"]}" y="{y:.1f}" height="12" width="0" '
                   f'fill="{_tint(c, 0.35)}" stroke="{c}" stroke-width="0.6"/><rect class="f" x="{C["left"]}" y="{y+14:.1f}" '
                   f'height="12" width="0" fill="{c}" stroke="{INK}" stroke-width="0.6"/>'
                   f'<text class="n s" x="{C["left"]-10}" y="{y+26:.1f}" text-anchor="end"></text></g>')
        out.append(f'<line x1="{sc(g2):.1f}" x2="{sc(g2):.1f}" y1="{y+12:.1f}" y2="{y+28:.1f}" stroke="{INK}" stroke-width="2">'
                   f'<title>Formula {escape(p["key"])}: force ratio {g2:.2f}</title></line>')
    out.append(_text(C["left"]-10, C["bottom"]+30, "Left: speed \u2192 force. Tick: formula G(t)\u00b2.", "s"))
    out.append(_text(15, HEIGHT-30, "Triangle at the right edge of the hour: conversion formula. Thick bar: window of the largest "
                     "mean so far on that period, at its level (drawn at least 4 px wide).", "s"))
    out.append(_text(15, HEIGHT-14, "Force follows the speed squared: a gust 40 % above the hourly mean pushes about twice as hard.", "s"))
    out.append('<text x="18" y="168" class="s" transform="rotate(-90 18 168)" text-anchor="middle">Wind speed (m/s)</text>')
    out.append('<text x="18" y="423" class="s" transform="rotate(-90 18 423)" text-anchor="middle">Wind speed (m/s)</text>')
    out.append("</svg>")
    return "\n".join(out)


def widget(number: int = 1, data: dict | None = None) -> str:
    """The animation block: figure, controls and the embedded record."""
    data = animation_data() if data is None else data
    payload = json.dumps(data, separators=(",", ":"), sort_keys=True)
    return (f'<figure class="anim" id="wind-anim" aria-label="Animation {number}">{svg(data)}'
            '<div class="anim-controls"><button type="button" id="wa-play" aria-pressed="false">Play</button>'
            '<label for="wa-scrub">Time in the hour</label>'
            f'<input type="range" id="wa-scrub" min="0" max="{len(data["speed"])-1}" step="1" value="{len(data["speed"])-1}">'
            '<output id="wa-time" for="wa-scrub">3600 s</output></div>'
            '<noscript><p>The animation needs JavaScript. Figure 1 below shows its last frame.</p></noscript></figure>'
            f'<script type="application/json" id="wind-anim-data">{payload}</script>')


ANIMATION_CSS = """
.anim{border:1px solid var(--line);background:#fbfcfd;padding:0 0 8px}
.anim-controls{display:flex;gap:12px;align-items:center;flex-wrap:wrap;padding:6px 15px;font-size:.92rem}
.anim-controls button{font:inherit;border:1px solid #5a5a5a;background:#fff;border-radius:4px;padding:4px 14px;cursor:pointer;min-width:5.5em}
.anim-controls button:focus-visible,.anim-controls input:focus-visible{outline:3px solid #0b4f8a;outline-offset:2px}
.anim-controls input{flex:1;min-width:200px;accent-color:#0072B2}.anim-controls output{font-variant-numeric:tabular-nums;min-width:5em}
@media print{.anim-controls{display:none}}
"""

ANIMATION_JS = """
(function(){var root=document.getElementById('wind-anim'),src=document.getElementById('wind-anim-data');if(!root||!src)return;
var D=JSON.parse(src.textContent),V=D.speed,N=V.length,dt=D.dt,u0=D.u0,NS='http://www.w3.org/2000/svg';
var A={l:%(al)s,r:%(ar)s,t:%(at)s,b:%(ab)s},B={l:%(bl)s,r:%(br)s,t:%(bt)s,b:%(bb)s},C={l:%(cl)s,r:%(cr)s};
function lin(d0,d1,r0,r1){return function(v){return r0+(v-d0)*(r1-r0)/(d1-d0);};}
var sy=lin(D.lo,D.hi,A.b,A.t),ly=lin(D.lo,D.hi,B.b,B.t),sx=lin(0,3600,A.l,A.r),sc=lin(0,2.4,C.l,C.r);
var P=new Float64Array(N+1);for(var k=0;k<N;k++)P[k+1]=P[k]+V[k];
var per=D.periods.map(function(p){var n=Math.round(p.seconds/dt),hour=n>=N,bv=new Float64Array(N),bj=new Int32Array(N),best=-1,at=-1;
for(var i=0;i<N;i++){if(!hour&&i+1>=n){var j=i+1-n,m=(P[i+1]-P[j])/n;if(m>best){best=m;at=j;}}bv[i]=best;bj[i]=at;}
return {key:p.key,n:n,hour:hour,bv:bv,bj:bj,colour:p.colour};});
function q(sel,key){return root.querySelector(sel+'[data-key="'+key+'"]');}
function set(el,a){for(var k in a)el.setAttribute(k,a[k]);}
function now(p,i){if(p.hour)return {m:P[i+1]/(i+1),j:0};if(i+1<p.n)return null;var j=i+1-p.n;return {m:(P[i+1]-P[j])/p.n,j:j};}
function best(p,i){if(p.hour)return {m:P[i+1]/(i+1),j:0,w:(i+1)};if(p.bj[i]<0)return null;return {m:p.bv[i],j:p.bj[i],w:p.n};}
var clip=root.querySelector('#wa-clip-rect'),cursor=root.querySelector('#wa-cursor'),lens=root.querySelector('#wa-lens'),
trace=root.querySelector('#wa-lens-trace'),ticks=root.querySelector('#wa-lens-ticks'),nowt=root.querySelector('#wa-now'),
play=root.querySelector('#wa-play'),scrub=root.querySelector('#wa-scrub'),out=root.querySelector('#wa-time');
function f1(v){return v.toFixed(1);}
function draw(i){i=Math.max(0,Math.min(N-1,Math.round(i)));var t=(i+1)*dt,L0=Math.max(0,t-D.lens),L1=L0+D.lens,lx=lin(L0,L1,B.l,B.r);
set(clip,{width:f1(sx(t)-A.l)});set(cursor,{x1:f1(sx(t)),x2:f1(sx(t))});set(lens,{x:f1(sx(L0)),width:f1(sx(Math.min(L1,3600))-sx(L0))});
var pts=[];for(var k=Math.floor(L0/dt);k<=i;k++)pts.push(f1(lx(k*dt))+','+f1(ly(V[k])));set(trace,{points:pts.join(' ')});
var tk='';for(var s=Math.ceil(L0/30)*30;s<=L1;s+=30){var x=f1(lx(s));tk+='<line x1="'+x+'" x2="'+x+'" y1="'+B.t+'" y2="'+B.b+'" stroke="#d9dee5"/>'+
'<text x="'+x+'" y="'+(B.b+16)+'" class="s" text-anchor="middle">'+s+' s</text>';}ticks.innerHTML=tk;
var labels=[],parts=[];
per.forEach(function(p){var c=now(p,i),na=q('.wa-now-a',p.key),nb=q('.wa-now-b',p.key),ls=nb.querySelectorAll('line');
if(c){var x0=p.hour?0:c.j*dt,y=f1(sy(c.m)),yb=ly(c.m);if(p.n>=120)set(na,{x1:f1(sx(x0)),x2:f1(sx(t)),y1:y,y2:y,display:'inline'});else set(na,{display:'none'});
var a=lx(Math.max(L0,x0)),b=lx(t);set(ls[0],{x1:f1(a),x2:f1(b),y1:f1(yb),y2:f1(yb)});
var e=p.n<=120;set(ls[1],{x1:f1(a),x2:f1(a),y1:f1(yb-7),y2:f1(yb+7),visibility:e?'visible':'hidden'});set(ls[2],{x1:f1(b),x2:f1(b),y1:f1(yb-7),y2:f1(yb+7),visibility:e?'visible':'hidden'});
nb.setAttribute('display','inline');parts.push([p.key,c.m,p.colour]);}else{na.setAttribute('display','none');nb.setAttribute('display','none');}
var g=q('.wa-peak',p.key),r=g.querySelector('rect'),lab=q('.wa-peak-label',p.key),pk=best(p,i),rat=q('.wa-ratio',p.key);
if(pk){var s0=pk.j*dt,s1=s0+pk.w*dt,x=sx(s0),w=Math.max(4,sx(s1)-x);if(w===4)x=sx((s0+s1)/2)-2;
set(r,{x:f1(x),width:f1(w),y:f1(sy(pk.m)-3.5)});g.querySelector('title').textContent='Largest '+p.key+(p.hour?' mean so far: ':' mean so far: ')+pk.m.toFixed(2)+' m/s, '+s0+' to '+s1+' s';
g.setAttribute('display','inline');labels.push([lab,sy(pk.m),p.key+': '+pk.m.toFixed(2)+(p.hour?' (mean so far)':', '+s0+' to '+s1+' s')]);
var G=pk.m/u0;set(rat.querySelector('.v'),{width:f1(sc(G)-C.l)});set(rat.querySelector('.f'),{width:f1(sc(G*G)-C.l)});
rat.querySelector('.n').textContent=G.toFixed(2)+' \\u2192 '+(G*G).toFixed(2);rat.setAttribute('display','inline');}
else{g.setAttribute('display','none');lab.textContent='';rat.setAttribute('display','none');}});
labels.sort(function(a,b){return a[1]-b[1];});var last=-1e9;labels.forEach(function(L){var y=Math.max(L[1]+4,last+15);last=y;L[0].setAttribute('y',f1(y));L[0].textContent=L[2];});
nowt.innerHTML='';var head=document.createElementNS(NS,'tspan');head.textContent='Trailing mean now: ';nowt.appendChild(head);
parts.forEach(function(x){var s=document.createElementNS(NS,'tspan');s.setAttribute('fill',x[2]);s.textContent=x[0]+' '+x[1].toFixed(2)+'   ';nowt.appendChild(s);});
scrub.value=i;out.textContent=Math.round(t)+' s';cur=i;}
var cur=N-1,playing=false,last=0,rate=N/45000,raf=0;
function stop(){playing=false;play.textContent='Play';play.setAttribute('aria-pressed','false');cancelAnimationFrame(raf);}
function tick(ts){if(!playing)return;var d=last?ts-last:0;last=ts;var i=cur+d*rate;if(i>=N-1){draw(N-1);stop();return;}draw(i);cur=i;raf=requestAnimationFrame(tick);}
function start(){if(cur>=N-1)cur=0;playing=true;last=0;play.textContent='Pause';play.setAttribute('aria-pressed','true');raf=requestAnimationFrame(tick);}
play.addEventListener('click',function(){playing?stop():start();});
scrub.addEventListener('input',function(){stop();draw(+scrub.value);});
addEventListener('beforeprint',function(){stop();draw(N-1);});
draw(N-1);
var calm=window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches;
if(!calm&&'IntersectionObserver' in window){var seen=false,io=new IntersectionObserver(function(es){es.forEach(function(e){if(e.isIntersecting&&!seen){seen=true;io.disconnect();cur=0;start();}});},{threshold:0.5});io.observe(root);}
})();
""" % dict(al=A["left"], ar=A["right"], at=A["top"], ab=A["bottom"], bl=B["left"], br=B["right"], bt=B["top"], bb=B["bottom"],
           cl=C["left"], cr=C["right"])
