"""Independent FDA RSABE computation (Appendix G, May 2026) for section RSA.

Written apart from R/be_scaled.R, in csv/numpy/scipy (no pandas, no lm()):
the two regressions I ~ Sequence and D ~ Sequence are solved with lstsq on
explicit cell-means design matrices. Reads rsabe_datasets.csv and writes
rsabe_reference.csv. Run:
    python3 validation/fixtures/make_rsabe_reference.py
Following FDA Progesterone SAS PROC GLM code:
  - ilat (I): subjects with non-missing values in every period of the design
  - dlat (D = R1 - R2): all subjects with both Reference administrations
  - datasets missing contrast observations in any planned sequence (e.g. rds30)
    are non-estimable and omitted.
"""
import csv, os, sys
from collections import OrderedDict
import numpy as np, scipy
from scipy import stats

here = os.path.dirname(os.path.abspath(__file__))
theta = (np.log(1.25) / 0.25) ** 2

by_ds = OrderedDict()
with open(os.path.join(here, "rsabe_datasets.csv"), newline="") as fh:
    for row in csv.DictReader(fh):
        by_ds.setdefault(row["dataset"], []).append(row)


def ols_resid_ss(y, X):
    beta, *_ = np.linalg.lstsq(X, y, rcond=None)
    r = y - X @ beta
    return beta, float(r @ r)


def design_seqs(name):
    return 3 if name in ("rds02", "rds04", "rds07", "rds30") else 2


rows = []
for name, recs in by_ds.items():
    by_subj = OrderedDict()
    all_seqs = set()
    for r in recs:
        sq = r["sequence"].strip()
        if sq:
            all_seqs.add(sq)
        by_subj.setdefault(r["subject"], []).append(r)

    n_per = 3 if name in ("rds02", "rds04", "rds07", "rds30") else 4
    exp_seqs = max(design_seqs(name), len(all_seqs))

    subj_i = []
    subj_d = []
    for sid, srows in by_subj.items():
        srows = sorted(srows, key=lambda z: float(z["period"]))
        sq = srows[0]["sequence"].strip()
        if not sq:
            continue
        # Valid positive PK rows
        valid_r = []
        valid_all = []
        periods_all = []
        periods_r = []
        for z in srows:
            p = float(z["period"])
            periods_all.append(p)
            raw_pk = z["pk"].strip()
            if raw_pk in ("", "NA", "NaN"):
                valid_all.append(None)
                continue
            val = float(raw_pk)
            if not np.isfinite(val) or val <= 0:
                valid_all.append(None)
                continue
            ly = float(np.log(val))
            valid_all.append((z["treatment"].strip(), ly))
            if z["treatment"].strip() == "R":
                valid_r.append(ly)
                periods_r.append(p)

        if len(valid_r) == 2 and len(set(periods_r)) == 2:
            subj_d.append((sid, sq, valid_r[0] - valid_r[1]))

        if (len(srows) == n_per and len(set(periods_all)) == n_per
                and all(v is not None for v in valid_all)):
            r_vals = [ly for trt, ly in valid_all if trt == "R"]
            t_vals = [ly for trt, ly in valid_all if trt == "T"]
            if len(r_vals) == 2 and len(t_vals) == n_per - 2:
                subj_i.append((sid, sq, float(np.mean(t_vals) - np.mean(r_vals))))

    seqs_i = sorted({sq for _, sq, _ in subj_i})
    seqs_d = sorted({sq for _, sq, _ in subj_d})
    ni, nd = len(subj_i), len(subj_d)
    if (ni < 3 or nd < 3 or len(seqs_i) < exp_seqs or len(seqs_d) < exp_seqs
            or ni - len(seqs_i) < 2 or nd - len(seqs_d) < 2):
        continue

    m = len(seqs_i)
    Xi = np.column_stack([[1.0 if sq == s else 0.0 for _, sq, _ in subj_i] for s in seqs_i])
    yi = np.array([v for _, _, v in subj_i], dtype=float)
    beta_i, ss_i = ols_resid_ss(yi, Xi)
    nk = Xi.sum(axis=0)
    w = np.full(m, 1.0 / m)
    dfi = ni - m
    est = float(w @ beta_i)
    se = float(np.sqrt(ss_i / dfi * np.sum(w ** 2 / nk)))
    q = stats.t.ppf(0.95, dfi)
    lcl, ucl = est - q * se, est + q * se
    x = est ** 2 - se ** 2
    boundx = max(abs(lcl), abs(ucl)) ** 2

    md = len(seqs_d)
    Xd = np.column_stack([[1.0 if sq == s else 0.0 for _, sq, _ in subj_d] for s in seqs_d])
    yd = np.array([v for _, _, v in subj_d], dtype=float)
    _, ss_d = ols_resid_ss(yd, Xd)
    dfd = nd - md
    s2wr = ss_d / dfd / 2.0
    y = -theta * s2wr
    boundy = float(y * dfd / stats.chi2.ppf(0.95, dfd))
    crit = float((x + y) + np.sqrt((boundx - x) ** 2 + (boundy - y) ** 2))

    rows.append(OrderedDict([
        ("dataset", name), ("n", ni), ("nd", nd), ("m", m),
        ("pe", 100.0 * np.exp(est)), ("lcl", 100.0 * np.exp(lcl)), ("ucl", 100.0 * np.exp(ucl)),
        ("swr", float(np.sqrt(s2wr))), ("dfd", dfd),
        ("x", x), ("boundx", boundx), ("y", y), ("boundy", boundy), ("critbound", crit),
        ("tool", f"python {sys.version.split()[0]}; numpy {np.__version__}; scipy {scipy.__version__}"),
    ]))

out_path = os.path.join(here, "rsabe_reference.csv")
with open(out_path, "w", newline="") as fh:
    writer = csv.DictWriter(fh, fieldnames=list(rows[0].keys()))
    writer.writeheader()
    for r in rows:
        fmt_row = {
            k: (f"{v:.12g}" if isinstance(v, float) else v)
            for k, v in r.items()
        }
        writer.writerow(fmt_row)

print(f"Wrote {len(rows)} estimable datasets to {out_path}")
for r in rows:
    print(f"  {r['dataset']:6s} n={r['n']:3d} nd={r['nd']:3d} m={r['m']} pe={r['pe']:.6f} swr={r['swr']:.6f} dfd={r['dfd']:3d} crit={r['critbound']:.6g}")
