"""Independent cross-check of the hand-worked U68 exposure cases.

Written by the supervising Claude from the written rules only (protocol v3.0
sections 2, 3 and 5; implementation choices 2.2-2.4; Supplementary Material S7).
It is NOT the study code and has never seen it. Its only purpose is to catch
arithmetic slips in the hand derivations before they are sealed.
"""
import csv, statistics, math
from datetime import datetime, timedelta

LO, HI = 20, 200          # artefact range, inclusive
THR = 65                  # MAP threshold (strictly below counts)

def ts(s):
    return datetime.strptime(s, "%Y-%m-%d %H:%M:%S") if s else None

def mapv(r):
    if r["map"] != "":
        return float(r["map"]), True          # direct MAP
    s, d = float(r["sbp"]), float(r["dbp"])
    return (s + 2 * d) / 3.0, False          # computed MAP (assumed standard formula)

def combine(vals):
    """vals: list of (value, is_direct) at one time point of one source."""
    direct = [v for v, isd in vals if isd]
    use = direct if direct else [v for v, _ in vals]
    return statistics.median(use)

def segments_from_points(points, ws, we, cap):
    """points: sorted list of (t, v); each value covers [t, min(next t, t+cap, we))."""
    segs = []
    for i, (t, v) in enumerate(points):
        if t < ws or t >= we:
            continue
        nxt = points[i + 1][0] if i + 1 < len(points) else None
        end = min([x for x in (nxt, t + cap, we) if x is not None])
        if end > t:
            segs.append((t, end, v))
    return segs

def tally(segs, ws, we):
    W = (we - ws)
    H = sum(b - a for a, b, v in segs if v < THR)
    NH = sum(b - a for a, b, v in segs if v >= THR)
    U = W - H - NH
    return W, H, NH, U

def classify(H, U):
    gt = "flagged" if H > 15 else ("not_flagged" if H + U <= 15 else "indeterminate")
    ge = "flagged" if H >= 15 else ("not_flagged" if H + U < 15 else "indeterminate")
    return gt, ge

# ---------------- MOVER ----------------
def mover_cases(cases_csv, readings_csv):
    cases = {r["case_id"]: r for r in csv.DictReader(open(cases_csv))}
    rd = {}
    for r in csv.DictReader(open(readings_csv)):
        rd.setdefault(r["case_id"], []).append(r)
    return cases, rd

def minutes(dt, origin):
    return (dt - origin).total_seconds() / 60.0

ARTEFACT = "R0"   # "R0": MAP 20-200 and systolic > diastolic; "G2": 2020 public version

def valid_records(rows):
    out = []
    for r in rows:
        v, isd = mapv(r)
        if ARTEFACT == "R0":
            ok = LO <= v <= HI and (isd or float(r["sbp"]) > float(r["dbp"]))
        else:   # 2020 public version: MAP >= 10, no upper limit, systolic and diastolic at least 5 apart
            ok = v >= 10 and (isd or float(r["sbp"]) - float(r["dbp"]) >= 5)
        if ok:
            out.append((ts(r["time"]), r["source"], v, isd))
    return out

def eng(case, rows, origin, cap=15):
    ins, outs = ts(case["in_room"]), ts(case["out_room"])
    a0, a1 = ts(case["anes_start"]), ts(case["anes_end"])
    if ins and outs:
        ws, we = ins, outs
    elif a0 and a1:
        ws, we = a0, a1
    else:
        return None
    if we <= ws:
        return None
    ws_m, we_m = minutes(ws, origin), minutes(we, origin)
    vr = [x for x in valid_records(rows) if ws <= x[0] <= we]
    if not vr:
        return None
    n_art = sum(1 for x in vr if x[1] == "ART")
    src = "ART" if n_art >= 10 else "NIBP"
    sel = {}
    for t, s, v, isd in vr:
        if s == src:
            sel.setdefault(t, []).append((v, isd))
    pts = sorted((minutes(t, origin), combine(v)) for t, v in sel.items())
    segs = segments_from_points(pts, ws_m, we_m, cap)
    W, H, NH, U = tally(segs, ws_m, we_m)
    n_records = sum(1 for x in vr if x[1] == src)
    n_times = len(pts)
    return dict(W=W, H=H, NH=NH, U=U, art_line=(src == "ART"), n_records=n_records,
                n_times=n_times, coverage=(W - U) / W)

def spec_window(case, rows):
    ins, outs = ts(case["in_room"]), ts(case["out_room"])
    a0, a1 = ts(case["anes_start"]), ts(case["anes_end"])
    cands = [x for x in (a0, ins) if x]
    if not cands:
        return None
    lower = max(cands)
    end = outs if outs else a1
    if end is None:
        return None
    vr = sorted(x[0] for x in valid_records(rows) if x[0] >= lower)
    if not vr:
        return None
    start = vr[0]
    if end <= start:
        return None
    return start, end

def floor_min(dt):
    return dt.replace(second=0, microsecond=0)

def per_minute(rows, ws, we, origin, source):
    """Spec side: readings located on exact timestamps within [ws, we), then floored."""
    acc = {}
    for t, s, v, isd in valid_records(rows):
        if s != source or t < ws or t >= we:
            continue
        acc.setdefault(minutes(floor_min(t), origin), []).append((v, isd))
    return {m: combine(v) for m, v in acc.items()}

def spec(case, rows, origin, cap=5, order=1, src_rule="hi"):
    w = spec_window(case, rows)
    if w is None:
        return None
    ws, we = w
    ws_m, we_m = minutes(floor_min(ws), origin), minutes(we, origin)
    art = per_minute(rows, ws, we, origin, "ART")
    cuf = per_minute(rows, ws, we, origin, "NIBP")
    if src_rule == "inv":
        n_art = sum(1 for t, s, v, isd in valid_records(rows) if s == "ART" and ws <= t <= we)
        series = art if n_art >= 10 else cuf
        pts = sorted(series.items())
        segs = segments_from_points(pts, ws_m, we_m, cap)
    elif order == 1:
        comb = {}
        for m in set(art) | set(cuf):
            comb[m] = max(v for v in (art.get(m), cuf.get(m)) if v is not None)
        segs = segments_from_points(sorted(comb.items()), ws_m, we_m, cap)
    else:
        sa = segments_from_points(sorted(art.items()), ws_m, we_m, cap)
        sc = segments_from_points(sorted(cuf.items()), ws_m, we_m, cap)
        segs = []
        m = ws_m
        while m < we_m - 1e-9:
            vals = [v for a, b, v in sa + sc if a <= m < b]
            if vals:
                segs.append((m, m + 1, max(vals)))
            m += 1
    W, H, NH, U = tally(segs, ws_m, we_m)
    return dict(W=W, H=H, NH=NH, U=U)

def d3(case, rows, origin, offset=0):
    """Five-minute medians replace the arterial series (arterial-line cases only)."""
    w = spec_window(case, rows)
    ws, we = w
    g0 = minutes(floor_min(ws), origin) + offset
    ws_m, we_m = minutes(floor_min(ws), origin), minutes(we, origin)
    # arterial readings (exact times within the window), combined per time point
    at = {}
    for t, s, v, isd in valid_records(rows):
        if s == "ART" and ws <= t < we:
            at.setdefault(minutes(t, origin), []).append((v, isd))
    apts = sorted((m, combine(v)) for m, v in at.items())
    # observed intervals: each reading until next reading, at most 2 minutes
    iv = []
    for i, (m, v) in enumerate(apts):
        nxt = apts[i + 1][0] if i + 1 < len(apts) else math.inf
        iv.append((m, min(nxt, m + 2.0)))
    med = {}  # minute -> median value for minutes in valid windows
    k = g0
    while k < we_m - 1e-9:
        a, b = k, min(k + 5, we_m)
        obs = sum(max(0.0, min(e, b) - max(s, a)) for s, e in iv) * 60
        vals = [v for m, v in apts if a <= m < b]
        if obs >= 240 - 1e-9 and vals:
            mv = statistics.median(vals)
            m = a
            while m < b - 1e-9:
                med[m] = mv
                m += 1
        k += 5
    cuf = per_minute(rows, ws, we, origin, "NIBP")
    recorded = set(med) | set(cuf)
    segs = []
    m = ws_m
    covered = {}
    for mm in sorted(recorded):
        if mm in med:
            covered[mm] = max(v for v in (med[mm], cuf.get(mm)) if v is not None)
    # carry cuff values recorded outside median windows
    for mm, v in sorted(cuf.items()):
        if mm in med:
            continue
        later = [x for x in recorded if x > mm]
        stop = min([x for x in (min(later) if later else None, mm + 5, we_m) if x is not None])
        t = mm
        while t < stop - 1e-9:
            covered.setdefault(t, v) if t != mm else covered.__setitem__(t, v)
            t += 1
    segs = [(t, t + 1, v) for t, v in covered.items() if ws_m <= t < we_m]
    W, H, NH, U = tally(segs, ws_m, we_m)
    return dict(W=W, H=H, NH=NH, U=U)

# ---------------- VitalDB ----------------
def vitaldb(case, rows, cap_eng=15, cap_spec=5):
    cs, ce = float(case["casestart"]), float(case["caseend"])
    a0, a1 = float(case["anestart"]), float(case["aneend"])
    pm = {"ART": {}, "NIBP": {}}
    for r in rows:
        v = float(r["val"])
        if not (LO <= v <= HI):
            continue
        m = math.floor(float(r["sec"]) / 60.0)
        pm[r["src"]].setdefault(m, []).append(v)
    pm = {s: {m: statistics.median(v) for m, v in d.items()} for s, d in pm.items()}
    # engine: anaesthesia window, source by >= 10 arterial per-minute values in window
    ews, ewe = a0 / 60.0, a1 / 60.0
    n_art = sum(1 for m in pm["ART"] if ews <= m < ewe)
    src = "ART" if n_art >= 10 else "NIBP"
    segs = segments_from_points(sorted(pm[src].items()), ews, ewe, cap_eng)
    e = dict(zip(("W", "H", "NH", "U"), tally(segs, ews, ewe)))
    e["art_line"] = src == "ART"; e["n_times"] = sum(1 for m in pm[src] if ews <= m < ewe)
    # spec: first valid per-minute value at/after later of anestart and casestart; end caseend
    lower = max(a0, cs) / 60.0
    allm = sorted(m for s in pm for m in pm[s] if m >= lower)
    sws, swe = allm[0], ce / 60.0
    comb = {}
    for m in set(pm["ART"]) | set(pm["NIBP"]):
        if sws <= m < swe:
            comb[m] = max(v for v in (pm["ART"].get(m), pm["NIBP"].get(m)) if v is not None)
    s = dict(zip(("W", "H", "NH", "U"), tally(segments_from_points(sorted(comb.items()), sws, swe, cap_spec), sws, swe)))
    sa = segments_from_points(sorted((m, v) for m, v in pm["ART"].items() if sws <= m < swe), sws, swe, cap_spec)
    sc = segments_from_points(sorted((m, v) for m, v in pm["NIBP"].items() if sws <= m < swe), sws, swe, cap_spec)
    segs2 = []
    m = sws
    while m < swe - 1e-9:
        vals = [v for a, b, v in sa + sc if a <= m < b]
        if vals:
            segs2.append((m, m + 1, max(vals)))
        m += 1
    o2 = dict(zip(("W", "H", "NH", "U"), tally(segs2, sws, swe)))
    return e, s, o2

if __name__ == "__main__":
    import sys
    cases, rd = mover_cases(sys.argv[1], sys.argv[2])
    origin = datetime(2026, 1, 1, 0, 0, 0)
    for cid, c in cases.items():
        rows = rd.get(cid, [])
        e = eng(c, rows, origin)
        out = {"ENG": e}
        out["SPEC"] = spec(c, rows, origin, 5, 1)
        out["SPEC_ORD2"] = spec(c, rows, origin, 5, 2)
        out["SPEC_CF15"] = spec(c, rows, origin, 15, 1)
        if e and e["art_line"]:
            out["F_inv_5_full"] = spec(c, rows, origin, 5, 1, "inv")
            out["F_inv_15_full"] = spec(c, rows, origin, 15, 1, "inv")
            out["F_hi_5_med0"] = d3(c, rows, origin, 0)
        for k, r in out.items():
            if r is None:
                print(cid, k, "NA"); continue
            gt, ge = classify(r["H"], r["U"])
            extra = ""
            if k == "ENG":
                extra = f" art={r['art_line']} nrec={r['n_records']} ntimes={r['n_times']} cov={r['coverage']:.4f}"
            print(f"{cid} {k:14s} W={r['W']:.2f} H={r['H']:.2f} NH={r['NH']:.2f} U={r['U']:.2f} {gt}/{ge}{extra}")
