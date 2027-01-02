"""Engineering presentation of an unchanged partial structure-demand snapshot."""
from html import escape
import json
import math
import re

import numpy as np

from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.common.validate import finite, finite_values, in_range, positive
from digitalmodel.workflows.installation_event_audit import audit_binding_errors
from digitalmodel.workflows.installation_partial_report import STYLE, _table, _grid, _envelope_table, _case_details
from digitalmodel.workflows.installation_report_paths import display_cases
from digitalmodel.workflows.installation_report_layout import report_cover, appendix_labels


def _section(number,title,content):
    return f'<section id="section-{number}"><h2>{number} {title}</h2>{content}</section>'


def _metadata(config,key):
    items=config.get(key,[])
    if not isinstance(items,list) or any(not isinstance(item,str) for item in items):
        raise ValueError('Report contextual metadata requires lists of plain strings')
    return ''.join('<p>'+escape(item)+'</p>' for item in items)


_COVERAGE_CLAIMS=((r'\b(\d+)\s+of\s+\d+\s+baseline\s+cases\s+verified','VERIFIED'),
    (r'\b(\d+)\s+numerical\s+failures?','FAILED'),(r'\b(\d+)\s+missing\s+cells?','MISSING'))


def _coverage_status_errors(status,counts):
    """Return why a configured coverage status contradicts the source counts (empty when it agrees or makes no claim)."""
    errors=[]
    for planned in re.finditer(r'\b\d+\s+of\s+(\d+)\s+baseline\s+cases\s+verified',status,re.IGNORECASE):
        if int(planned.group(1))!=sum(counts.values()):
            errors.append(f'{planned.group(1)} planned cases stated, source lists {sum(counts.values())}')
    for pattern,key in _COVERAGE_CLAIMS:
        for match in re.finditer(pattern,status,re.IGNORECASE):
            if int(match.group(1))!=counts.get(key,0):
                errors.append(f'{match.group(1)} {key} stated, source counts {counts.get(key,0)}')
    return errors


def _design(summary,config):
    keys=('parameter','value','unit','source','status','effect_if_changed')
    rows=config.get('design_data')
    if rows is None:
        rows=[dict(parameter=k,value=v,source='Retained source snapshot',status='Recorded basis')
              for k,v in summary['design_basis'].items()]
    else:
        if not isinstance(rows,list) or any(not isinstance(row,dict) or not set(keys)<=set(row) for row in rows):
            raise ValueError('Design data requires dictionaries with six required fields')
        for row in rows:
            if 'basis_key' in row:
                key=row['basis_key']
                if key not in summary['design_basis'] or str(row['value'])!=str(summary['design_basis'][key]):
                    raise ValueError('Configured design value differs from linked source basis')
            errors=_coverage_status_errors(str(row['status']),summary['counts'])
            if errors:raise ValueError('Configured coverage status differs from source counts: '+'; '.join(errors))
    table=_table(['Parameter','Value','Unit','Source','Status','Effect if changed'],
        [[escape(str(row.get(k,'Not recorded'))) for k in keys] for row in rows])
    return _section(3,'Design data and assumed criteria',table+
        '<p class="caption">Table 3-1. Recorded design basis; missing fields remain explicit.</p>'
        '<p>Source-linked values are checked against the retained design basis. Other entries are report-author interpretations; '
        'their sources and qualification status are shown in the table.</p>'
        '<p>Approved capacities and slack/re-tension/interference criteria are not established by this snapshot. '
        'No implicit allowable-compression criterion is introduced.</p>')


def _intro_summary(summary,config):
    counts=', '.join(f'{key}: {value}' for key,value in summary['counts'].items())
    intro='<p>The assessment addresses vessel-specific installation demand for structures of varying sizes. '
    intro+='This partial issue presents the retained baseline deep-submerged irregular-wave responses. '
    intro+='Execution coverage is separate from engineering acceptance.</p>'
    findings='<p>'+escape(counts)+'</p><p class="notice"><strong>No operating window has been established.</strong> '
    findings+='Load and low-tension maxima govern only verified sampled cases. Component capacities, geometric clearance '
    findings+='and slack/re-tension criteria remain unresolved.</p><p>Negative signed tension can reflect the model line '
    findings+='properties during unloading. It is not a physically sustainable sling compression load. '
    findings+='Tension ≤0 is a diagnostic, not evidence of an allowable physical slack distance.</p>'
    findings+=_metadata(config,'summary_findings')
    return _section(1,'Introduction',intro)+_section(2,'Summary and conclusions',findings)


def event_audit_coverage_errors(summary):
    """Return why the event audits do not give exactly one bound VERIFIED audit per VERIFIED case (empty when complete)."""
    verified=[row for row in summary.get('cases',[]) if row.get('status')=='VERIFIED']
    audits=summary.get('event_audits') or []
    errors=[]
    if not verified:errors.append('no VERIFIED case is available to bind an event audit')
    declared=summary.get('counts',{}).get('VERIFIED',len(verified))
    if declared!=len(verified):errors.append(f'counts declare {declared} VERIFIED cases but {len(verified)} are listed')
    for row in verified:
        matches=[a for a in audits if isinstance(a,dict) and a.get('index')==row.get('index')]
        if len(matches)!=1:
            errors.append(f"case {row.get('index')} has {len(matches)} event audits; exactly one is required");continue
        errors+=[f"case {row.get('index')} event audit {error}" for error in audit_binding_errors(matches[0],row)]
    return errors


def _method(summary):
    diagram=_workflow()
    covered=bool(summary.get('event_audits')) and not event_audit_coverage_errors(summary)
    audit=('The source audit records completed generation, model, simulation and trace checks and recomputed tension-event durations. '
        if covered else 'Verification by a source event audit is not established in the supplied snapshot. ')
    bound={row.get('index') for row in summary.get('cases',[]) if row.get('status')=='VERIFIED'}
    count_only=sum(1 for a in summary.get('event_audits') or []
                   if isinstance(a,dict) and a.get('index') in bound and a.get('audited_channels') is None)
    if covered and count_only:
        audit+=(f'For {count_only} retained audit{"s" if count_only>1 else ""} the audited channel identities are not recorded '
                '(channel identities are not recorded in audits that do not record audited_channels); the verified channel count '
                'equals the number of effective-tension channels in the result row, which establishes the count, not the identities. ')
    return _section(4,'Analysis methodology','<p>The retained source report contains the campaign snapshot and numerical demand. '+audit+
        'This presentation reuses that snapshot and does not repeat the audit or invoke a solver.</p>'+diagram+
        '<p class="caption">Figure 4-1. Evidence workflow; qualification remains separate from recorded demand.</p>'
        '<p>The imported vessel RAO condition, heading and one wave seed define the represented scope. '
        'The source records wave components below the shortest displacement-RAO period; extrapolation requires assessment. '
        'Numerical convergence and repeated-seed evidence remain qualification requirements.</p>')


def _workflow():
    steps=[('Pinned inputs','Master + sea states'),('Native responses','Simulation + receipts'),
           ('Verified demand','Traces + components'),('Qualification pending','Criteria + model checks')]
    nodes=[]
    for index,(title,label) in enumerate(steps):
        x=10+index*250
        nodes.append(f'<rect x="{x}" y="20" width="225" height="85" rx="8" fill="#edf4f8" stroke="#536c7e"/>'
            f'<text x="{x+112}" y="50" text-anchor="middle" style="font-size:15px">{escape(title)}</text>'
            f'<text x="{x+112}" y="78" text-anchor="middle" style="font-size:13px">{escape(label)}</text>')
        if index<3:nodes.append(f'<path d="M{x+225} 63h23l-6 -5m6 5l-6 5" fill="none" stroke="#536c7e"/>')
    return '<svg viewBox="0 0 1000 125" role="img" aria-label="Pinned inputs to pending engineering qualification" style="width:100%;max-width:none;height:auto">'+''.join(nodes)+'</svg>'


_PRODUCER_STATUS={'WITHIN_ASSUMPTIONS':'PASS','EXCEEDS_ASSUMPTIONS':'FAIL','NOT_EVALUATED':'NOT_EVALUATED'}
_BOUNDARY_KEYS=('highest_contiguous_pass_hs_m','first_nonpass_hs_m','first_nonpass_status',
                'upper_edge_censored','contiguous_upper_edge_censored','nonmonotonic_observed')


def _boundaries(cases):
    """Sampled per-Tp boundaries recomputed with the producer's rule; no interpolation."""
    from digitalmodel.workflows.installation_assumed_envelope import _boundary
    cells=[dict(tp_s=case['tp_s'],hs_m=case['hs_m'],status=_PRODUCER_STATUS[case['status']]) for case in cases]
    return [_boundary(period,cells) for period in sorted({cell['tp_s'] for cell in cells})]

def _finite(value):
    return isinstance(value,(int,float)) and not isinstance(value,bool) and math.isfinite(value)


def _bind_forecast(screened,screening):
    for scenario in screening['demo']['scenarios']:
        case=screened.get(scenario['case_index'])
        if case is None or case['status']=='NOT_EVALUATED' or any(case[k]!=scenario[k] for k in ('hs_m','tp_s')):
            raise ValueError('Forecast scenario must reference a verified screened case')
        for frame in scenario['frames']:
            now,horizon=frame['now_s'],frame.get('forecast_horizon_s')
            if horizon!=120:raise ValueError('Forecast horizon must be 120 s')
            for channel in frame['channels']:
                if any(t>now for t in channel.get('history',{}).get('times',[])):
                    raise ValueError('History samples after NOW')
                times=channel.get('forecast',{}).get('times',[])
                metrics=channel.get('metrics')
                if (times or metrics is not None) and (not times or not _finite(channel.get('training_end_s'))
                        or channel['training_end_s']>now or any(not now<t<=now+horizon for t in times)):
                    raise ValueError('Forecast is not causal within the 120 s horizon')
                if metrics is not None and not all(_finite(metrics.get(k,{}).get('rmse'))
                        for k in ('autoregression','persistence','history_mean')):
                    raise ValueError('Forecast metrics require finite RMSE for all comparators')
                if channel.get('exceedance') is not None:
                    _bind_alert(channel,now,horizon)


_OUTCOMES={(True,True):'hit',(False,True):'miss',(True,False):'false_alarm',(False,False):'correct_negative'}


def _bind_alert(channel, now, horizon):
    """Check a monitoring channel's alert against its withheld loads.

    NOW is finite and the horizon positive, both in seconds. A calibrated
    record needs matching finite limits, probability in [0, 1], cutoff in
    (0, 1], boolean decisions and the corresponding outcome label. Finite
    loads must cover the same nonempty time grid as the forecast in
    (NOW, NOW + horizon]. Uncalibrated records have no alert decision.
    """
    now = finite('now_s', now)
    horizon = positive('forecast_horizon_s', horizon)
    if not isinstance(channel, dict) or not isinstance(channel.get('exceedance'), dict):
        raise ValueError('Expected a monitoring channel with an exceedance record')
    alert = channel['exceedance']
    status = alert.get('status')
    if not isinstance(status, str) or status not in ('calibrated', 'insufficient_calibration'):
        raise ValueError('Unknown alert calibration status')
    if status == 'insufficient_calibration':
        if alert.get('alert') is not None:
            raise ValueError('Uncalibrated alert cannot be scored')
        return
    probability = in_range('window_probability', alert.get('window_probability'), 0, 1)
    threshold = in_range('alert_probability', alert.get('alert_probability'), 0, 1, low_inclusive=False)
    limit = finite('limit', alert.get('limit'))
    if limit != finite('assumed_limit', channel.get('assumed_limit')):
        raise ValueError('Alert limit must match the channel criterion')
    expected_alert = within_limit(threshold, probability)
    if alert.get('alert') is not expected_alert:
        raise ValueError('Alert decision must follow its declared probability threshold')

    truth, forecast = channel.get('truth'), channel.get('forecast')
    if not isinstance(truth, dict) or not isinstance(forecast, dict):
        raise ValueError('Alert scoring requires withheld truth and a forecast')
    times = finite_values('truth.times', truth.get('times'))
    values = finite_values('truth.values', truth.get('values'))
    grid = finite_values('forecast.times', forecast.get('times'))
    if (values.ndim != 1 or not values.size or times.shape != values.shape
            or not np.array_equal(times, grid) or np.any(times <= now) or np.any(times > now + horizon)):
        raise ValueError('Alert scoring requires withheld truth on the full forecast grid')
    observed = not within_limit(values.max(), limit)
    outcome = alert.get('outcome')
    if (alert.get('observed_exceedance') is not observed or not isinstance(outcome, str)
            or outcome != _OUTCOMES[(expected_alert, observed)]):
        raise ValueError('Stored alert outcome differs from withheld truth')


WAVE_PREVIEW_UNSUPPORTED=('Wave-preview forecast mode is not supported until preview timing checks exist; '
                          'screening forecast must be causal history-only')


_PREVIEW_KEYS=('wave_preview','wave_preview_metrics')


def _carries_preview(value):
    if isinstance(value,dict):
        return any(key in value for key in _PREVIEW_KEYS) or any(_carries_preview(v) for v in value.values())
    if isinstance(value,list):
        return any(_carries_preview(v) for v in value)
    return False


def reject_wave_preview(screening):
    """Reject any preview-bearing payload, whatever its default_mode and wherever the preview keys sit.

    _bind_forecast does not yet check preview timing against NOW and the horizon, so preview data
    must not reach either edition, not even under a history_only default.
    """
    if screening.get('demo',{}).get('default_mode')=='wave_preview' or _carries_preview(screening):
        raise ValueError(WAVE_PREVIEW_UNSUPPORTED)


def bind_screening(summary,screening):
    """Reject screening evidence that is not case-for-case bound to the source snapshot.

    Both issued editions call this binder. Preview-bearing payloads are rejected (reject_wave_preview).
    """
    if screening.get('engineering_acceptance')!='NOT EVALUATED':
        raise ValueError('Screening payload must retain engineering acceptance NOT EVALUATED')
    reject_wave_preview(screening)
    if screening.get('demo',{}).get('default_mode')!='history_only':
        raise ValueError('Screening forecast must be causal history-only')
    source={row['index']:row for row in summary['cases']};screened={row['index']:row for row in screening['cases']}
    if len(source)!=len(summary['cases']) or len(screened)!=len(screening['cases']) or not source or set(source)!=set(screened):
        raise ValueError('Screening and source case coverage differ')
    for index,case in screened.items():
        if any(case[key]!=source[index][key] for key in ('hs_m','tp_s')):
            raise ValueError('Screening and source case coordinates differ')
        if case['status']!='NOT_EVALUATED' and source[index]['status']!='VERIFIED':
            raise ValueError('Screened classification requires a verified source case')
    cases=[screened[index] for index in sorted(screened)]
    recomputed={row['tp_s']:row for row in _boundaries(cases)}
    for row in screening.get('boundaries',[]):
        expected=recomputed.get(row['tp_s'])
        if expected is None or any(row.get(k,expected[k])!=expected[k] for k in _BOUNDARY_KEYS):
            raise ValueError('Screening boundary differs from bound case classifications')
    _bind_forecast(screened,screening)
    return cases


def _screening_envelope(cases,screening):
    counts={}
    for case in cases:counts[case['status']]=counts.get(case['status'],0)+1
    text='<p><strong>Provisional screen only; not an approved operating limit.</strong> Each verified case is compared with '
    text+='project assumption endpoint limits. Engineering acceptance: NOT EVALUATED. Numerical failures and unrun cases are NOT_EVALUATED, not exceedances.</p>'
    text+='<p>'+escape(', '.join(f'{key}: {value}' for key,value in sorted(counts.items())))+'</p>'
    text+=_table(['Criterion','Limit','Units','Status'],[[escape(str(c.get('label',c['id']))),escape(str(c['limit'])),
        escape(str(c['units'])),'project assumption'] for c in screening['criteria']])
    text+='<p class="caption">Table 5-5. Provisional endpoint criteria from the recorded project assumption basis.</p>'
    rows=[]
    for case in cases:
        if case['status']!='EXCEEDS_ASSUMPTIONS':continue
        for check in case['checks']:
            if check.get('status')=='FAIL':
                rows.append([f"{case['index']:03d}",f"{case['hs_m']:g}",f"{case['tp_s']:g}",escape(str(check['id'])),
                             _util_text(check['utilization']),escape(str(check.get('governing_channel','Not recorded')))])
    text+=_table(['Case','Hs (m)','Tp (s)','Assumed criterion','Utilization (-)','Governing channel'],rows or [['none']*6])
    text+='<p class="caption">Table 5-6. Cases exceeding a provisional criterion; unity is the screening threshold.</p>'
    fmt=lambda value:'none' if value is None else f'{value:g}'  # no such sampled Hs (PRO-122), as in Figure 5-1
    label={value:key for key,value in _PRODUCER_STATUS.items()}
    text+=_table(['Tp (s)','Highest contiguous pass Hs (m)','First non-pass Hs (m)','First non-pass state','Highest sampled Hs passes','Pass above observed exceedance'],
        [[fmt(b['tp_s']),fmt(b['highest_contiguous_pass_hs_m']),fmt(b['first_nonpass_hs_m']),
          escape(label.get(b['first_nonpass_status'],'none')),'yes' if b['upper_edge_censored'] else 'no',
          'yes' if b['nonmonotonic_observed'] else 'no'] for b in _boundaries(cases)])
    text+='<p class="caption">Table 5-7. Sampled boundary per Tp, recomputed with the screening rule from the bound case classifications. A NOT_EVALUATED first non-pass state is a coverage gap, not a limit; '
    text+='a column whose highest sampled Hs passes is censored by the study range; "none" means no sampled Hs of that kind. No interpolation or extrapolation is applied.</p>'
    return text


_COLOURS={'WITHIN_ASSUMPTIONS':'#b7d6eb','EXCEEDS_ASSUMPTIONS':'#edbd8c','NOT_EVALUATED':'#d9dfe5'}


def _criterion_status(case,criterion):
    # Each criterion stands on its own checks; a combined NOT_EVALUATED must not hide a criterion that was evaluated.
    checks=[c for c in case['checks'] if c['id']==criterion and c.get('status') in ('PASS','FAIL')]
    if not checks:return 'NOT_EVALUATED'
    return 'EXCEEDS_ASSUMPTIONS' if any(c['status']=='FAIL' for c in checks) else 'WITHIN_ASSUMPTIONS'


def _criterion_boundaries(cases,criterion):
    return _boundaries([dict(c,status=_criterion_status(c,criterion)) for c in cases])


def _envelope_svg(cases):
    periods=sorted({c['tp_s'] for c in cases});heights=sorted({c['hs_m'] for c in cases})
    cw,ch,left,top=52,26,58,14;width,height=left+cw*len(periods)+12,top+ch*len(heights)+52
    y=lambda hs:top+(len(heights)-1-heights.index(hs))*ch
    parts=[f'<rect x="{left+periods.index(c["tp_s"])*cw}" y="{y(c["hs_m"])}" width="{cw-2}" height="{ch-2}" fill="{_COLOURS[c["status"]]}"/>' for c in cases]
    line=[]
    for i,b in enumerate(_boundaries(cases)):
        edge=top+len(heights)*ch if b['highest_contiguous_pass_hs_m'] is None else y(b['highest_contiguous_pass_hs_m'])
        line+= [f'{left+i*cw},{edge}',f'{left+(i+1)*cw-2},{edge}']
    parts.append(f'<polyline points="{" ".join(line)}" fill="none" stroke="#17384d" stroke-width="3"/>')
    parts+= [f'<text x="{left+i*cw+cw/2-1}" y="{top+len(heights)*ch+16}" text-anchor="middle" style="font-size:12px">{p:g}</text>' for i,p in enumerate(periods)]
    parts+= [f'<text x="{left-8}" y="{y(h)+ch/2+3}" text-anchor="end" style="font-size:12px">{h:g}</text>' for h in heights]
    parts.append(f'<text x="{left+cw*len(periods)/2}" y="{height-10}" text-anchor="middle" style="font-size:13px">Peak period Tp (s)</text>')
    parts.append(f'<text x="14" y="{top+len(heights)*ch/2}" transform="rotate(-90 14 {top+len(heights)*ch/2})" text-anchor="middle" style="font-size:13px">Hs (m)</text>')
    return (f'<svg viewBox="0 0 {width} {height}" role="img" aria-label="Hs–Tp operating envelope against combined provisional criteria" '
            f'style="width:100%;max-width:{width*1.4:.0f}px;height:auto">'+''.join(parts)+'</svg>')


def allowable_rows(cases,criteria):
    """Plain-text allowable Hs per Tp, combined then per criterion; shared by the HTML and PDF renderers."""
    periods=sorted({c['tp_s'] for c in cases})
    def cells(boundaries):
        by={b['tp_s']:b for b in boundaries}
        out=[]
        for p in periods:
            b=by[p];hs=b['highest_contiguous_pass_hs_m']
            out.append('none' if hs is None else (f'≥ {hs:g}' if b['contiguous_upper_edge_censored'] else f'{hs:g}'))
        return out
    return ([['Combined provisional criteria']+cells(_boundaries(cases))]
            +[[str(c.get('label',c['id']))]+cells(_criterion_boundaries(cases,c['id'])) for c in criteria])


def _allowable_table(cases,screening):
    periods=sorted({c['tp_s'] for c in cases})
    rows=[[escape(v) for v in row] for row in allowable_rows(cases,screening['criteria'])]
    return _table(['Allowable Hs (m) by Tp (s)']+[f'{p:g}' for p in periods],rows)


def _operating_envelope(cases,screening):
    text='<h4>Operating envelope (conditional)</h4><p>The figure and table give the highest sampled Hs at each Tp below which every sampled cell satisfies the '
    text+='provisional project-assumption criteria. The envelope is conditional on confirmation of component capacities and the criteria basis; it is not an approved operating limit.</p>'
    text+=_envelope_svg(cases)
    text+='<p class="caption">Figure 5-1. Hs–Tp operating envelope against the combined provisional criteria. Blue: within; orange: exceeds; grey: not evaluated '
    text+='(numerical failure or no result). The dark line follows the highest contiguous passing Hs per Tp; it is not interpolated.</p>'
    text+=_allowable_table(cases,screening)
    return text+('<p class="caption">Table 5-4a. Allowable Hs (m) by Tp (s), combined and per criterion. "≥" marks a column that passes to the top of the '
                 'sampled range; "none" means the lowest sampled Hs does not pass or is not evaluated.</p>')


def _step_flags(summary):
    """Cells solved at a time step other than the campaign default, keyed by index."""
    return {row['index']:row['solved_time_step_s'] for row in summary['cases'] if 'solved_time_step_s' in row}


def _flag_note(flags):
    if not flags:return ''
    items=', '.join(f'case {i:03d} solved at {step:g} s' for i,step in sorted(flags.items()))
    return ('<p class="caption">Cells solved at a different time step from the campaign default: '+escape(items)+
            '. The substitution is recorded in the composite summary.</p>')


def validate_trace(trace,stop=None):
    """A mechanism figure must show real, aligned, finite samples in time order."""
    times,master,sling=trace.get('time',[]),trace.get('master_link_kN',[]),trace.get('sling3_end_b_kN',[])
    if len(times)<2 or not len(times)==len(master)==len(sling):
        raise ValueError('Mechanism trace needs at least two aligned samples per channel')
    if not all(_finite(v) for v in [*times,*master,*sling]):
        raise ValueError('Mechanism trace contains non-finite values')
    if any(b<=a for a,b in zip(times,times[1:])):
        raise ValueError('Mechanism trace times must increase')
    if stop is not None and abs(times[-1]-stop)>2*(times[1]-times[0]):
        raise ValueError('Mechanism trace does not end at the declared stop time')
    return times,master,sling


def _trace_svg(trace,limit,stop):
    times,master,sling=validate_trace(trace,stop)
    w,h,l,t0=860,240,56,12;x0,x1=times[0],times[-1];top=max(max(master),limit)*1.05
    x=lambda v:l+(v-x0)/(x1-x0 or 1)*(w-l-12);y=lambda v:t0+(1-v/top)*(h-t0-34)
    path=lambda vs,colour:f'<polyline fill="none" stroke="{colour}" stroke-width="1.6" points="'+' '.join(f'{x(a):.1f},{y(b):.1f}' for a,b in zip(times,vs))+'"/>'
    parts=[f'<line x1="{l}" x2="{w-12}" y1="{y(limit):.1f}" y2="{y(limit):.1f}" stroke="#b5462f" stroke-dasharray="6 4"/>',
           f'<text x="{w-14}" y="{y(limit)-4:.1f}" text-anchor="end" style="font-size:11px">provisional master-link limit {limit:.1f} kN</text>',
           path(master,'#17384d'),path(sling,'#c47f1a'),
           f'<line x1="{l}" x2="{l}" y1="{t0}" y2="{h-34}" stroke="#536c7e"/><line x1="{l}" x2="{w-12}" y1="{h-34}" y2="{h-34}" stroke="#536c7e"/>',
           f'<text x="{l}" y="{h-16}" style="font-size:11px">{x0:g} s</text><text x="{w-12}" y="{h-16}" text-anchor="end" style="font-size:11px">{x1:g} s (stop)</text>',
           f'<text x="{l-6}" y="{t0+10}" text-anchor="end" style="font-size:11px">{top:.0f}</text><text x="{l-6}" y="{h-34}" text-anchor="end" style="font-size:11px">0</text>',
           f'<text x="{l+8}" y="{t0+12}" style="font-size:11px;fill:#17384d">master-link proxy (kN)</text>',
           f'<text x="{l+8}" y="{t0+26}" style="font-size:11px;fill:#c47f1a">Sling#3 End B (kN)</text>']
    return (f'<svg viewBox="0 0 {w} {h}" role="img" aria-label="Case 135 line-end tension before the instability" '
            f'style="width:100%;max-width:{w*1.3:.0f}px;height:auto">'+''.join(parts)+'</svg>')


def _sensitivity_appendix(sensitivity):
    case=sensitivity['case_135']
    if case.get('verdict')!='not_implausible':
        raise ValueError('A mechanism without a not_implausible verdict belongs on a human review page, not in the report')
    fmt=lambda v:f'{v:.3f}'
    text='<section id="appendix-d"><h2>Appendix D Time-step and seed sensitivity</h2>'
    text+='<p>'+escape(str(sensitivity.get('judgement','')))+' Engineering acceptance: NOT EVALUATED.</p>'
    rows=[[escape(str(k)),f"{v['hs_m']:g}",f"{v['tp_s']:g}",fmt(v['master_link_utilization']['0.05']),fmt(v['master_link_utilization']['0.025']),
           f"{v['sling3_end_b_peak_kN']['0.05']:.1f}",f"{v['sling3_end_b_peak_kN']['0.025']:.1f}"] for k,v in sensitivity['time_step'].items()]
    text+=_table(['Case','Hs (m)','Tp (s)','Master-link utilization, 0.05 s (-)','0.025 s (-)','Sling#3 End B peak, 0.05 s (kN)','0.025 s (kN)'],rows)
    text+='<p class="caption">Table D-1. Same model and seed; only the implicit time step differs. Short re-tension peaks are the most sensitive.</p>'
    seeds=sorted({s for v in sensitivity['seeds'].values() for s in v['seed_utilization_0_025']})
    rows=[[escape(str(k)),f"{v['hs_m']:g}",f"{v['tp_s']:g}",fmt(v['baseline_utilization_0_05'])]+
          [fmt(v['seed_utilization_0_025'][s]) if s in v['seed_utilization_0_025'] else 'not evaluated' for s in seeds]+[fmt(v['minimum']),fmt(v['maximum'])]
          for k,v in sensitivity['seeds'].items()]
    text+=_table(['Case','Hs (m)','Tp (s)','Baseline seed, 0.05 s (-)']+[f'Seed {escape(s)} (-)' for s in seeds]+['Minimum (-)','Maximum (-)'],rows)
    text+='<p class="caption">Table D-2. Master-link proxy utilization at 0.025 s for additional wave seeds. Unity is the provisional threshold.</p>'
    text+='<h3>D.3 Case 135: slack and snap re-tension</h3>'
    text+=(f"<p>Case 135 (Hs {case['hs_m']:g} m, Tp {case['tp_s']:g} s) stops with an unstable solver state at {case['stop_time_s']:.3f} s at "
           f"{case['time_step_s']:g} s and completes at {case['completes_at_time_step_s']:g} s. The master-link proxy mean is "
           f"{case['master_link_mean_kN']:.1f} kN against a payload submerged weight of {case['payload_submerged_weight_kN']:.1f} kN; "
           f"it is below 10 kN for {100*case['slack_fraction_master_link_below_10kN']:.0f} % of the analysis interval.</p>")
    text+=_trace_svg(case['trace'],sensitivity['master_link_limit_kN'],case['stop_time_s'])
    span=case['trace']['time']
    text+=(f'<p class="caption">Figure D-1. Line-end tension from {span[0]:g} s to {span[-1]:g} s, ending at the instability: '
           'the rigging goes slack and snaps taut on each wave.</p>')
    text+=_table(['Physical expectation','Comparator class','Verdict','Basis'],[[escape(case['physical_expectation']),escape(case['comparator_class']),
          escape(case['verdict']),escape(case['verdict_basis'])]])
    return text+'<p class="caption">Table D-3. Realism verdict for the indicated mechanism.</p></section>'


def _util_text(util):
    """Utilization to 0.001; above unity it never reads "1.000" (#5438)."""
    places=3
    shown=display_round(util,places,1.0)
    while places<12 and round(util,places)!=shown:places+=1
    return f'{shown:.{places}f}'


def _verdict_appendix(cases,screening,flags=None):
    criteria=screening['criteria'];rows=[]
    for case in cases:
        cells=[]
        for c in criteria:
            status=_criterion_status(case,c['id']);label=escape(str(c.get('label',c['id'])))
            util=max((x['utilization'] for x in case['checks'] if x['id']==c['id'] and _finite(x.get('utilization'))),default=None)
            text={'WITHIN_ASSUMPTIONS':f'Within provisional {label}','EXCEEDS_ASSUMPTIONS':f'Exceeds provisional {label}',
                  'NOT_EVALUATED':'Not evaluated'}[status]
            cells.append(text+(f' ({_util_text(util)})' if util is not None else ''))
        label=f"{case['index']:03d}"+(f" (solved at {flags[case['index']]:g} s)" if flags and case['index'] in flags else '')
        rows.append([label,f"{case['hs_m']:g}",f"{case['tp_s']:g}"]+cells)
    text='<section id="appendix-c"><h2>Appendix C Per-cell verdicts against provisional criteria</h2>'
    text+='<p>Each verdict is conditional on confirmation of component capacities, their load-path mapping and the criteria basis. '
    text+='Utilization is shown in brackets; unity is the threshold. Numerical failures are Not evaluated.</p>'
    text+=_table(['Case','Hs (m)','Tp (s)']+[escape(str(c.get('label',c['id']))) for c in criteria],rows)
    return text+'<p class="caption">Table C-1. Conditional per-cell verdicts for every planned cell.</p></section>'


def _screening_forecast(screening):
    rows,better,total,undefined=[],0,0,0
    for scenario in screening['demo']['scenarios']:
        for frame in scenario['frames']:
            for channel in frame['channels']:
                m=channel.get('metrics')
                if not m:continue
                ar,pers,mean=(m[k]['rmse'] for k in ('autoregression','persistence','history_mean'))
                ratio='undefined (zero baseline)' if mean==0 else f'{ar/mean:.3f}'
                if channel['id']!='wave_elevation':
                    if mean==0:undefined+=1
                    else:total+=1;better+=ar<mean
                rows.append([f"{scenario['case_index']:03d}",f"{frame['now_s']:g}",escape(str(channel.get('label',channel['id']))),
                             escape(str(channel['units'])),f'{ar:.3f}',f'{pers:.3f}',f'{mean:.3f}',ratio])
    names='; '.join(f"case {s['case_index']:03d} (Hs {s['hs_m']:g} m, Tp {s['tp_s']:g} s)"
                    +(f" — {escape(str(s['selection_basis']))}" if s.get('selection_basis') else '')
                    for s in screening['demo']['scenarios'])
    text=f"<p>The causal demonstration replays SIMULATED cases: {names}. "
    text+='At each origin a history-only autoregression predicts the next 120 s using samples at or before NOW; withheld samples are used only for scoring. '
    text+=f'For load channels, autoregression RMSE is lower than the history-mean baseline in {better} of {total} channel-origin pairs'
    text+=f' ({undefined} pairs with a zero baseline error are undefined). ' if undefined else '. '
    text+='Forecast skill over naive baselines is therefore reported as measured, not assumed. Offshore forecast validation is not established.</p>'
    text+=_table(['Case','NOW (s)','Channel','Units','Autoregression RMSE','Persistence RMSE','History-mean RMSE','RMSE ratio to history mean (-)'],rows)
    text+='<p class="caption">Table 5-8. Held-out 120 s forecast errors at the preselected origins. A ratio below 1.000 indicates lower error than the history-mean baseline.</p>'
    text+=_alerts(screening)
    text+=''.join('<p>'+escape(str(item))+'</p>' for item in screening.get('limitations',[]))
    return text


def _alerts(screening):
    """Render the alert records from a screening dictionary checked by bind_screening."""
    rows,counts=[],{key:0 for key in _OUTCOMES.values()}
    for scenario in screening['demo']['scenarios']:
        for frame in scenario['frames']:
            for channel in frame['channels']:
                alert=channel.get('exceedance')
                if alert is None:continue
                calibrated=alert['status']=='calibrated'
                if calibrated:counts[alert['outcome']]+=1
                # An uncalibrated alert or an unscored window reads "not evaluated",
                # never a dash or "no" (#5438).
                observed=alert.get('observed_exceedance')
                rows.append([f"{scenario['case_index']:03d}",f"{frame['now_s']:g}",escape(str(channel.get('label',channel['id']))),
                    f"{alert['limit']:.3f}",f"{alert['window_probability']:.3f}" if calibrated else 'not calibrated',
                    ('yes' if alert['alert'] else 'no') if calibrated else 'not evaluated',
                    'not evaluated' if observed is None else ('yes' if observed else 'no'),
                    escape(alert.get('outcome','not_scored').replace('_',' '))])
    if not rows:return ''
    text='<h4>Causal exceedance alerts</h4><p>Back-tests use earlier origins whose full 120 s window ends at or before NOW. '
    text+='The window probability is the fraction of back-test error trajectories that lift the current forecast above the provisional limit. '
    text+='Within roundoff, a load at the limit counts as no exceedance and a probability at the declared threshold triggers an alert. '
    text+=f"Scored against withheld truth: hits {counts['hit']}, misses {counts['miss']}, false alarms {counts['false_alarm']}, correct negatives {counts['correct_negative']}. "
    text+='Back-test windows overlap and are not independent trials; the traces are sampled at the monitoring interval, so short peaks between samples are not seen.</p>'
    text+=_table(['Case','NOW (s)','Channel','Provisional limit (kN)','Window probability (-)','Alert','Observed exceedance','Outcome'],rows)
    return text+'<p class="caption">Table 5-9. Causal probability-of-exceedance alerts over the next 120 s, scored post hoc.</p>'


def _results(summary,screening=None):
    from digitalmodel.workflows.vessel_capability_report import _critical_table
    text='<h3>5.1 Execution coverage and sampled periods</h3>'+_grid(summary['cases'])
    text+='<p class="caption">Table 5-1. Coverage at the source snapshot: ● verified, ◐ running, — missing, ! other state. No acceptance verdict is implied.</p>'
    text+=_critical_table(summary['critical_periods'])
    text+='<p class="caption">Table 5-2. Governing sampled periods. Duration is accumulated tension ≤0 time over the recorded analysis interval, '
    text+='not the longest continuous event. Different components can govern duration and load; incomplete rows cannot establish a full-range critical period.</p>'
    text+='<h3>5.2 Component and body response</h3>'+_envelope_table(summary['envelopes'],True)
    text+='<p class="caption">Table 5-3. Signed line-end extrema and maximum accumulated tension ≤0 duration per component, with governing cases.</p>'
    text+=_envelope_table(summary['envelopes'],False)
    text+='<p class="caption">Table 5-4. Native body and winch quantities. Body reference-point Z is not clearance of the lowest rotated point.</p>'
    text+='<h3>5.3 Unloading and re-tension diagnostics</h3><p>Accumulated duration and longest continuous events are distinct quantities. '
    text+='Endpoint chord deficit is unstretched length minus endpoint separation; sag and extension contribute, so it is not physical slack. '
    text+='Post-exit tension peaks do not alone establish physical snap loads or an allowable slack distance.</p>'
    if screening is not None:
        cases=bind_screening(summary,screening)
        text+=('<h3>5.4 Provisional installation envelope</h3>'+_screening_envelope(cases,screening)
               +_operating_envelope(cases,screening)+_flag_note(_step_flags(summary)))
        text+='<h3>5.5 Two-minute forecasting</h3>'+_screening_forecast(screening)
        return _section(5,'Results — conditional screening',text)
    text+='<h3>5.4 Provisional installation envelope</h3><p><strong>Not established.</strong> A future Hs–Tp envelope requires declared criteria, '
    text+='matched component checks, numerical/model qualification and documented boundaries. No boundary is inferred from execution coverage.</p>'
    text+='<h3>5.5 Two-minute forecasting</h3><p>Mudmat forecast validation remains pending. The intended 120 s demonstration will separate '
    text+='history from prediction with a clear NOW line and quantify held-out performance against naive baselines. '
    text+='A causal prediction uses history available at the forecast origin; supplied future-wave input, if used, will be labelled conditional.</p>'
    return _section(5,'Results — conditional screening',text)


def _validation_conclusions(summary,config,screened=False):
    from digitalmodel.workflows.vessel_capability_report import _pending
    text=_pending(summary['design_basis'],summary.get('campaign_snapshot'),summary.get('sensitivity_campaign_snapshot'),screened)
    text+='<p class="caption">Table 6-1. Evidence status at the retained source snapshot.</p>'
    notes=_metadata(config,'decisions')+_metadata(config,'supplements')
    if notes:text+='<h3>6.1 Subsequent review context</h3><p>The supplied notes do not update source coverage or constitute completed qualification.</p>'+notes
    conclusions='<p>The retained cases support component-demand screening for the recorded arrangement. '
    conclusions+='They do not establish an approved installation envelope. Completion of source-supported size selection, '
    conclusions+='hydrodynamic/numerical checks, RAO assessment, capacity/clearance criteria and statistical coverage is recommended '
    conclusions+='before operating-window qualification. Mudmat forecasting requires a separate validated demonstration.</p>'
    conclusions+=_metadata(config,'recommendations')
    return _section(6,'Validation status',text)+_section(7,'Conclusions and recommendations',conclusions)


def _appendices(summary,base,config):
    revision=_table(['Revision','Description'],[[escape(str(config.get('revision','Not recorded'))),
        escape(str(config.get('revision_description','Presentation of retained source snapshot'))) ]])
    text=_section(8,'References and revision history',_metadata(config,'references')+revision+
        '<p class="caption">Table 8-1. Current issue; no external approval history is inferred.</p>')
    details=[]
    for case in display_cases(summary, config, base):
        if case['status']!='VERIFIED':continue
        detail=_case_details([case],base)
        if detail.count('</table>')!=1:raise ValueError('One detailed channel table required per verified case')
        detail=detail.replace('</table>',f'</table><p class="caption">Table A-{case["index"]+1:03d}. Detailed native channel results.</p>',1)
        details.append(detail)
    text+='<section id="appendix-a"><h2>Appendix A Detailed results</h2>'
    text+=f'<p>{len(details)} verified cases; {len(summary["cases"])-len(details)} excluded cases. Only VERIFIED cases receive detailed tables; excluded states remain in execution coverage.</p>'
    text+=''.join(details)+'</section>'
    provenance={k:summary[k] for k in ('created_utc','matrix_sha256','campaign_sha256','design_basis')}
    text+='<section id="appendix-b"><h2>Appendix B Provenance and unresolved checks</h2><p>This raw basis is frozen historical source context, not current status. The pinned source JSON retains numerical results and '
    text+='original basis. A presentation rerender does not extend source verification or update campaign status.</p><pre>'
    return text+escape(json.dumps(provenance,indent=2,allow_nan=False))+'</pre></section>'


def render_layout(summary,base,config,screening=None,sensitivity=None):
    config=dict(config)
    config.setdefault('title','Vessel capability for mudmat installation')
    config.setdefault('document_id','Structure installation engineering assessment')
    config.setdefault('revision','Not recorded')
    config.setdefault('subtitle','Retained simulated irregular-wave demand; qualification and forecasting pending')
    created=config.get('rendered_utc',summary['created_utc'])
    cover=(report_cover(config,created,appendices=appendix_labels(screening,sensitivity))+'<section><p>Source snapshot UTC: '+escape(summary['created_utc'])+
        '</p><p>Presentation generated UTC: '+escape(str(created))+'</p></section>')
    content=cover+_intro_summary(summary,config)+_design(summary,config)+_method(summary)+_results(summary,screening)
    content+=_validation_conclusions(summary,config,screening is not None)+_appendices(summary,base,config)
    if screening is not None:
        content+=_verdict_appendix(bind_screening(summary,screening),screening,_step_flags(summary))
    if sensitivity is not None:
        content+=_sensitivity_appendix(sensitivity)
    text='<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">'
    text+='<title>'+escape(config['title'])+'</title><style>'+STYLE
    text+='pre{white-space:pre-wrap;overflow-wrap:anywhere}p,td,a{overflow-wrap:anywhere}</style></head><body><main>'+content
    text+='<footer>Private engineering review record. Operational acceptance: NOT EVALUATED.</footer></main></body></html>'
    ids=re.findall(r'\bid="([^"]+)"',text)
    if len(ids)!=len(set(ids)):raise ValueError('Duplicate HTML element IDs')
    return text
