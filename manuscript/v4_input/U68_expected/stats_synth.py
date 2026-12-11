"""U68 Part C: synthetic analysis dataset and independent expected results.

Written by the supervising Claude in Python (numpy only), from the written rules
of protocol v3.0 sections 4 and 6 and implementation choices 3 and 4. It does
not use and has never seen the study's R code. No real data are involved.
"""
import numpy as np, csv, math, json
from scipy import stats

rng = np.random.default_rng(20261107)
N = 1500
G8 = ["colorectal", "upper_gi", "hpb", "cystectomy", "nephrectomy", "prostatectomy",
      "hysterectomy", "exenteration"]
G8P = np.array([413, 45, 119, 57, 341, 79, 413, 223], float); G8P /= G8P.sum()
G4 = {"colorectal": "gi", "upper_gi": "gi", "hpb": "gi", "cystectomy": "uro",
      "nephrectomy": "uro", "prostatectomy": "uro", "hysterectomy": "hyst",
      "exenteration": "exen"}

def gen():
    age = np.clip(np.round(rng.normal(62, 12, N)), 18, 95)
    female = rng.binomial(1, 0.5, N)
    asa = rng.choice(["1-2", "3", "4-5"], N, p=[0.35, 0.5, 0.15])
    g8 = rng.choice(G8, N, p=G8P)
    mis = rng.binomial(1, 0.4, N)
    case_min = np.round(np.exp(rng.normal(np.log(240), 0.4, N)))
    htn = rng.binomial(1, 0.45, N); dm = rng.binomial(1, 0.2, N)
    ckd = rng.binomial(1, 0.1, N); anemia = rng.binomial(1, 0.15, N)
    malig = rng.binomial(1, 0.5, N); nonel = rng.binomial(1, 0.05, N)
    z = rng.random(N)
    mins = np.where(z < 0.3, 0.0, np.round(rng.gamma(0.9, 14, N) * (case_min / 240) ** 0.5, 2))
    mins[rng.choice(N, 30, replace=False)] = 15.0          # exact boundary values (>=15 vs >15)
    # specification minutes: correlated with engine minutes, so that flags disagree in some cases
    spec_min = np.round(np.maximum(0, mins * rng.lognormal(0, 0.35, N) + rng.normal(0, 2, N)), 2)
    lin = (-1.9 + 0.012 * (age - 62) + 0.15 * female + np.select([asa == "3", asa == "4-5"], [0.3, 0.7], 0)
           + 0.3 * (np.log(case_min) - np.log(240)) - 0.2 * mis + 0.2 * htn + 0.15 * dm + 0.25 * ckd
           + 0.2 * anemia + 0.1 * malig + 0.4 * nonel + np.log(1.20) * mins / 10)
    lin += np.array([{"colorectal": 0.1, "upper_gi": 0.3, "hpb": 0.4, "cystectomy": 0.5,
                      "nephrectomy": -0.2, "prostatectomy": -0.5, "hysterectomy": -0.3,
                      "exenteration": 0.6}[g] for g in g8])
    # outcome quantities: a long stay (200-420 h) with probability from the model, otherwise 24-160 h
    long_ = rng.random(N) < 1 / (1 + np.exp(-lin))
    stay_h = np.where(long_, np.round(rng.uniform(200, 420, N), 1), np.round(rng.uniform(24, 160, N), 1))
    death = rng.binomial(1, 0.004, N)
    lin2 = -3.3 + 0.03 * (age - 62) + np.select([asa == "3", asa == "4-5"], [0.3, 0.8], 0) + np.log(1.15) * mins / 10
    nonhome = rng.binomial(1, 1 / (1 + np.exp(-lin2)))
    disp = np.where(death == 1, "Expired", np.where(nonhome == 1, "Skilled Nursing Facility", "Home Routine"))
    miss_disp = rng.random(N) < 0.01
    disp = np.where(miss_disp & (death == 0), "", disp)
    lin3 = -4.0 + np.log(1.08) * mins / 10
    o3 = rng.binomial(1, 1 / (1 + np.exp(-lin3)))
    miss_stay = rng.random(N) < 0.004
    stay_h = np.where(miss_stay, np.nan, stay_h)
    o3 = np.where(miss_stay, -1, o3)              # -1 = missing
    in_n4 = np.zeros(N, int); in_n4[rng.choice(N, 33, replace=False)] = 1
    return dict(id=np.arange(1, N + 1), age=age, female=female, asa=asa, g8=g8, mis=mis,
                case_min=case_min, htn=htn, dm=dm, ckd=ckd, anemia=anemia, malig=malig,
                nonelective=nonel, minutes=mins, spec_minutes=spec_min, stay_h=stay_h,
                disch_disp=disp, o3=o3, in_n4=in_n4)

def q7(x, p):
    x = np.sort(x); n = len(x); h = (n - 1) * p
    lo = int(math.floor(h)); hi = min(lo + 1, n - 1)
    return x[lo] + (h - lo) * (x[hi] - x[lo])

def outcomes(d):
    n = len(d["id"])
    death = (d["disch_disp"] == "Expired").astype(int)
    stay = d["stay_h"]
    comp = ~np.isnan(stay)
    p75 = {}
    for g in G8:
        m = (d["g8"] == g) & comp
        p75[g] = q7(stay[m], 0.75)
    o1 = np.full(n, np.nan)
    for i in range(n):
        if death[i] == 1:
            o1[i] = 1
        elif comp[i]:
            o1[i] = 1.0 if stay[i] > p75[d["g8"][i]] else 0.0
    o2 = np.where((death == 0) & (d["disch_disp"] != ""),
                  (~np.char.startswith(d["disch_disp"].astype(str), "Home")).astype(float), np.nan)
    o3 = np.where(d["o3"] < 0, np.nan, d["o3"].astype(float))
    o4 = np.full(n, np.nan)
    for i in range(n):
        comps = [float(death[i]), o2[i], o3[i]]
        if any(c == 1 for c in comps if not np.isnan(c)):
            o4[i] = 1
        elif all((not np.isnan(c)) and c == 0 for c in comps):
            o4[i] = 0
    return death, o1, o2, o3, o4, p75

def design(d, rows, cov, terms):
    cols, names = [np.ones(rows.sum())], ["(Intercept)"]
    def add(v, nm): cols.append(v[rows].astype(float)); names.append(nm)
    for t in terms:
        if t == "min10": add(d["minutes"] / 10, "min10")
        elif t == "spec10": add(d["spec_minutes"] / 10, "spec10")
        elif t == "ge15": add((d["minutes"] >= 15).astype(int), "ge15")
        elif t == "gt15": add((d["minutes"] > 15).astype(int), "gt15")
        elif t.startswith("col:"): add(d[t[4:]], t[4:])
    add(d["age"], "age")
    if cov == "full": add(d["female"], "female")
    for lv in ["3", "4-5"]: add((d["asa"] == lv).astype(int), "asa" + lv)
    if cov == "full":
        for g in G8[1:]: add((d["g8"] == g).astype(int), "g8_" + g)
    else:
        for g in ["uro", "hyst", "exen"]:
            add(np.array([G4[x] == g for x in d["g8"]]).astype(int), "g4_" + g)
    add(d["mis"], "mis"); add(np.log(d["case_min"]), "log_dur")
    if cov == "full":
        for k in ["htn", "dm", "ckd", "anemia", "malig", "nonelective"]: add(d[k], k)
    return np.column_stack(cols), names

def logit_fit(X, y, firth=False, tol=1e-12, maxit=200):
    b = np.zeros(X.shape[1])
    for _ in range(maxit):
        eta = X @ b; p = 1 / (1 + np.exp(-eta)); w = p * (1 - p)
        I = X.T @ (X * w[:, None])
        if firth:
            Iinv = np.linalg.inv(I)
            h = np.einsum("ij,jk,ik->i", X * np.sqrt(w)[:, None], Iinv, X * np.sqrt(w)[:, None])
            U = X.T @ (y - p + h * (0.5 - p))
        else:
            U = X.T @ (y - p)
        step = np.linalg.solve(I, U)
        # step-halving on the (penalised) log-likelihood
        def ll(bb):
            e = X @ bb; pp = 1 / (1 + np.exp(-e))
            val = np.sum(y * e - np.log1p(np.exp(e)))
            if firth:
                ww = pp * (1 - pp); val += 0.5 * np.linalg.slogdet(X.T @ (X * ww[:, None]))[1]
            return val
        l0 = ll(b); t = 1.0
        while ll(b + t * step) < l0 - 1e-12 and t > 1e-8: t /= 2
        b = b + t * step
        if np.max(np.abs(t * step)) < tol: break
    eta = X @ b; p = 1 / (1 + np.exp(-eta)); w = p * (1 - p)
    I = X.T @ (X * w[:, None]); V = np.linalg.inv(I)
    loglik = float(np.sum(y * eta - np.log1p(np.exp(eta))))
    return b, np.sqrt(np.diag(V)), loglik

def wald(b, se, j):
    z = b[j] / se[j]
    return dict(beta=b[j], se=se[j], OR=math.exp(b[j]), lo=math.exp(b[j] - 1.959963984540054 * se[j]),
                hi=math.exp(b[j] + 1.959963984540054 * se[j]), p=2 * stats.norm.sf(abs(z)))

def evalue(OR, lo, common):
    def ev(rr):
        if rr < 1: rr = 1 / rr
        return rr + math.sqrt(rr * (rr - 1))
    rr, rrlo = (math.sqrt(OR), math.sqrt(lo)) if common else (OR, lo)
    return ev(rr), (1.0 if rrlo <= 1 else ev(rrlo))

def run(d, label):
    death, o1, o2, o3, o4, p75 = outcomes(d)
    res = {"label": label, "n": int(len(d["id"])), "p75_hours": {g: round(float(v), 6) for g, v in p75.items()}}
    ev = {k: (int(np.nansum(v)), int(np.sum(~np.isnan(v)))) for k, v in (("O1", o1), ("O2", o2), ("O3", o3), ("O4", o4))}
    res["events"] = {k: {"events": a, "denominator": b} for k, (a, b) in ev.items()}
    res["deaths"] = int(death.sum())
    def aset(k):
        e = ev[k][0]
        return "full" if e >= 200 else ("core" if e >= 45 else "skip")
    res["adjustment_sets"] = {"O1": "full", "O2": aset("O2"), "O3": aset("O3"), "O4": aset("O4")}
    m1 = ~np.isnan(o1)
    X, nm = design(d, m1, "full", ["min10"]); b, se, ll_lin = logit_fit(X, o1[m1])
    res["CH1"] = wald(b, se, nm.index("min10")); res["CH1"]["df_model"] = len(nm) - 1
    k_lin = len(nm)
    Xa, nma = design(d, m1, "full", ["ge15"]); ba, sea, lla = logit_fit(Xa, o1[m1])
    Xb, nmb = design(d, m1, "full", ["ge15", "min10"]); bb, seb, llb = logit_fit(Xb, o1[m1])
    lr = 2 * (llb - lla)
    res["CH2"] = wald(bb, seb, nmb.index("min10")); res["CH2"]["LR"] = lr; res["CH2"]["p"] = float(stats.chi2.sf(lr, 1))
    res["CH2"]["ge15_beta_model_b"] = bb[nmb.index("ge15")]
    Xg, nmg = design(d, m1, "full", ["gt15"]); bg, seg, llg = logit_fit(Xg, o1[m1])
    res["AIC"] = {"AIC_linear": 2 * k_lin - 2 * ll_lin, "AIC_ge15": 2 * len(nma) - 2 * lla, "AIC_gt15": 2 * len(nmg) - 2 * llg}
    res["AIC"]["dAIC_ge15_minus_linear"] = res["AIC"]["AIC_ge15"] - res["AIC"]["AIC_linear"]
    res["AIC"]["dAIC_gt15_minus_linear"] = res["AIC"]["AIC_gt15"] - res["AIC"]["AIC_linear"]
    out = {}
    for k, y in (("O2", o2), ("O3", o3), ("O4", o4)):
        s = res["adjustment_sets"][k]; m = ~np.isnan(y)
        Xk, nmk = design(d, m, "core" if s == "skip" else s, ["min10"])
        bk, sek, _ = logit_fit(Xk, y[m], firth=(s == "skip"))
        r = wald(bk, sek, nmk.index("min10")); r["set"] = s; r["firth"] = (s == "skip")
        if s == "skip": r["p"] = None   # penalised LR test is not reproduced here
        out[k] = r
    res["CH3a"] = out["O2"]; res["CH3b_exploratory"] = out["O3"]; res["O4"] = out["O4"]
    # Holm (CH1 gatekeeper; skipped hypotheses removed from the family)
    confirmed = {"CH1": res["CH1"]["p"] < 0.05 and res["CH1"]["OR"] > 1}
    fam = [("CH2", res["CH2"]["p"], res["CH2"]["beta"] > 0), ("CH3a", res["CH3a"]["p"], res["CH3a"]["OR"] > 1)]
    if res["adjustment_sets"]["O3"] != "skip":
        fam.append(("CH3b", None, None))
    holm = []
    if confirmed["CH1"]:
        fam_sorted = sorted([f for f in fam if f[1] is not None], key=lambda f: f[1]); k = len(fam_sorted); stop = False
        for j, (h, p, dirok) in enumerate(fam_sorted, start=1):
            thr = 0.05 / (k - j + 1); rej = (not stop) and p < thr
            if not rej: stop = True
            holm.append({"hypothesis": h, "p": p, "threshold": thr, "rejected": rej, "confirmed": bool(rej and dirok)})
    res["Holm"] = holm
    common = {k: ev[k][0] / ev[k][1] >= 0.15 for k in ev}
    res["E_values"] = {}
    for k, r in (("O1", res["CH1"]), ("O2", res["CH3a"]), ("O4", res["O4"])):
        e, elo = evalue(r["OR"], r["lo"], k == "O1" or common[k])
        res["E_values"][k] = {"E": e, "E_lower_limit": elo, "sqrt_transform": bool(k == "O1" or common[k])}
    # secondary analysis 5: specification minutes in place of engine minutes (CH1 model)
    Xs, nms = design(d, m1, "full", ["spec10"]); bs, ses, _ = logit_fit(Xs, o1[m1])
    res["SA5_CH1_spec_minutes"] = wald(bs, ses, nms.index("spec10"))
    # Module L: four concordance groups (engine >15 vs specification >15), core set
    ref = d["minutes"] > 15; cmp_ = d["spec_minutes"] > 15
    grp = np.where(~ref & ~cmp_, "conc_not", np.where(ref & cmp_, "conc_flag", np.where(ref, "ref_only", "cmp_only")))
    res["L_groups"] = {g: {"n": int(np.sum((grp == g) & m1)), "events": int(np.nansum(o1[(grp == g) & m1]))}
                       for g in ["conc_not", "conc_flag", "ref_only", "cmp_only"]}
    dd = dict(d);
    def L_design(gv):
        cols = [np.ones(m1.sum())]
        for g in ["conc_flag", "ref_only", "cmp_only"]: cols.append((gv[m1] == g).astype(float))
        Xc, _ = design(d, m1, "core", [])
        return np.column_stack(cols + [Xc[:, 1:]])
    XL = L_design(grp); bL, seL, _ = logit_fit(XL, o1[m1])
    std = {}
    for g in ["conc_not", "conc_flag", "ref_only", "cmp_only"]:
        Xg_ = L_design(np.full(N, g)); std[g] = float(np.mean(1 / (1 + np.exp(-(Xg_ @ bL)))))
    res["L_standardised_risk"] = std
    res["L_reportable"] = {g: (v["n"] >= 40 and v["events"] >= 10) for g, v in res["L_groups"].items()}
    flag_or = {}
    for nmf, fv in (("ref", ref), ("cmp", cmp_)):
        Xc0, _ = design(d, m1, "core", [])
        Xf = np.column_stack([Xc0[:, :1], fv[m1].astype(float), Xc0[:, 1:]])
        bf, sef, _ = logit_fit(Xf, o1[m1]); flag_or[nmf] = math.exp(bf[1])
    res["L_flag_OR"] = {"ref_engine_gt15": flag_or["ref"], "cmp_spec_gt15": flag_or["cmp"],
                        "ratio_cmp_over_ref": flag_or["cmp"] / flag_or["ref"]}
    # secondary analysis 7: exclude in_n4 == 1, same adjustment sets, outcome values as derived in the full cohort
    keep = (d["in_n4"] == 0)
    m7 = m1 & keep
    X7, nm7 = design(d, m7, "full", ["min10"]); b7, se7, _ = logit_fit(X7, o1[m7])
    res["SA7_CH1"] = wald(b7, se7, nm7.index("min10"))
    Xa7, _ = design(d, m7, "full", ["ge15"]); _, _, lla7 = logit_fit(Xa7, o1[m7])
    Xb7, nmb7 = design(d, m7, "full", ["ge15", "min10"]); bb7, seb7, llb7 = logit_fit(Xb7, o1[m7])
    res["SA7_CH2"] = wald(bb7, seb7, nmb7.index("min10")); res["SA7_CH2"]["LR"] = 2 * (llb7 - lla7)
    res["SA7_CH2"]["p"] = float(stats.chi2.sf(2 * (llb7 - lla7), 1))
    m27 = (~np.isnan(o2)) & keep
    s2 = res["adjustment_sets"]["O2"]
    X27, nm27 = design(d, m27, s2, ["min10"]); b27, se27, _ = logit_fit(X27, o2[m27])
    res["SA7_CH3a"] = wald(b27, se27, nm27.index("min10")); res["SA7_CH3a"]["set"] = s2
    return res, (death, o1, o2, o3, o4, grp)

if __name__ == "__main__":
    d = gen()
    res, (death, o1, o2, o3, o4, grp) = run(d, "U68 synthetic")
    with open("synthetic_stats_input.csv", "w", newline="") as f:
        w = csv.writer(f)
        keys = ["id", "age", "female", "asa", "g8", "mis", "case_min", "htn", "dm", "ckd", "anemia",
                "malig", "nonelective", "minutes", "spec_minutes", "stay_h", "disch_disp", "o3", "in_n4"]
        w.writerow(keys)
        for i in range(N):
            row = []
            for k in keys:
                v = d[k][i]
                if k == "stay_h": row.append("" if np.isnan(v) else f"{v:.1f}")
                elif k == "o3": row.append("" if v < 0 else int(v))
                elif k in ("minutes", "spec_minutes"): row.append(f"{v:.2f}")
                elif k in ("age", "case_min"): row.append(int(v))
                else: row.append(v if isinstance(v, str) else (int(v) if float(v).is_integer() else v))
            w.writerow(row)
    def conv(o):
        if isinstance(o, (np.floating, float)): return float(o)
        if isinstance(o, (np.integer,)): return int(o)
        if isinstance(o, (np.bool_,)): return bool(o)
        return o
    json.dump(res, open("synthetic_stats_expected.json", "w"), indent=1, default=conv)
    print(json.dumps(res, indent=1, default=conv)[:6000])
