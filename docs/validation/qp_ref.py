"""Reference QUEST+ (Python `questplus` package, logistic psychometric function patched in).

Modes
  replay  <in.csv> <out.csv>
      in.csv columns: run,trial,level,correct,guess,lo,hi,lapse
      Feeds the SAME responses to the reference, writes for every trial:
      ref_next (level the reference would choose BEFORE this trial), ref_mean, ref_sd (AFTER the trial).
  closed  <out.csv> n_runs n_trials true_thr slope lapse_true guess lapse_engine lo hi seed
      Closed-loop runs with a numpy observer, writes run,trial,level,correct,ref_mean,ref_sd.
"""
import sys
import numpy as np
import pandas as pd
import xarray as xr
import questplus as qp
from questplus import psychometric_function as pf


def logistic_pf(*, intensity, mean, sd, lower_asymptote=0.5, lapse_rate=0.02, scale="linear"):
    x = xr.DataArray(np.atleast_1d(intensity), dims=["intensity"], coords=dict(intensity=np.atleast_1d(intensity)))
    mu = xr.DataArray(np.atleast_1d(mean), dims=["mean"], coords=dict(mean=np.atleast_1d(mean)))
    k = xr.DataArray(np.atleast_1d(sd), dims=["sd"], coords=dict(sd=np.atleast_1d(sd)))
    g = xr.DataArray(np.atleast_1d(lower_asymptote), dims=["lower_asymptote"],
                     coords=dict(lower_asymptote=np.atleast_1d(lower_asymptote)))
    d = xr.DataArray(np.atleast_1d(lapse_rate), dims=["lapse_rate"],
                     coords=dict(lapse_rate=np.atleast_1d(lapse_rate)))
    return g + (1 - g - d) / (1 + np.exp(-k * (x - mu)))


pf.norm_cdf = logistic_pf

SLOPES = [0.2, 0.35, 0.5, 0.75, 1.0]
_cache = {}


def make_qp(guess, lo, hi, lapse):
    key = (round(guess, 12), lo, hi, lapse)
    if key not in _cache:
        levels = np.arange(lo, hi + 1, 1.0)
        thresholds = np.arange(lo, 20 + 1, 1.0)
        q = qp.QuestPlus(
            stim_domain=dict(intensity=levels),
            param_domain=dict(mean=thresholds, sd=SLOPES,
                              lower_asymptote=guess, lapse_rate=lapse),
            outcome_domain=dict(response=["Correct", "Incorrect"]),
            func="norm_cdf", stim_scale="linear",
            stim_selection_method="min_entropy", param_estimation_method="mean")
        _cache[key] = (q, q.prior.copy(deep=True))
    q, prior = _cache[key]
    q.posterior = prior.copy(deep=True)
    q.resp_history = []
    q.stim_history = []
    return q


def post_mean_sd(q):
    m = q.posterior.sum(dim=["sd", "lower_asymptote", "lapse_rate"])
    t = m["mean"].values
    w = m.values.ravel()
    w = w / w.sum()
    mu = float((t * w).sum())
    return mu, float(np.sqrt((w * (t - mu) ** 2).sum()))


def replay(inp, out):
    df = pd.read_csv(inp)
    rows = []
    for run, d in df.groupby("run", sort=True):
        d = d.sort_values("trial")
        r0 = d.iloc[0]
        q = make_qp(float(r0.guess), float(r0.lo), float(r0.hi), float(r0.lapse))
        for _, r in d.iterrows():
            nxt = q.next_stim["intensity"]
            q.update(stim=dict(intensity=float(r.level)),
                     outcome=dict(response="Correct" if int(r.correct) else "Incorrect"))
            mu, sd = post_mean_sd(q)
            rows.append((int(run), int(r.trial), nxt, mu, sd))
    pd.DataFrame(rows, columns=["run", "trial", "ref_next", "ref_mean", "ref_sd"]).to_csv(out, index=False)


def closed(out, n_runs, n_trials, true_thr, slope, lapse_true, guess, lapse_eng, lo, hi, seed):
    rng = np.random.default_rng(seed)
    rows = []
    for run in range(1, n_runs + 1):
        q = make_qp(guess, lo, hi, lapse_eng)
        for t in range(1, n_trials + 1):
            lev = q.next_stim["intensity"]
            p = guess + (1 - guess - lapse_true) / (1 + np.exp(-slope * (lev - true_thr)))
            ok = rng.random() < p
            q.update(stim=dict(intensity=float(lev)), outcome=dict(response="Correct" if ok else "Incorrect"))
            mu, sd = post_mean_sd(q)
            rows.append((run, t, lev, int(ok), mu, sd))
    pd.DataFrame(rows, columns=["run", "trial", "level", "correct", "ref_mean", "ref_sd"]).to_csv(out, index=False)


if __name__ == "__main__":
    mode = sys.argv[1]
    if mode == "replay":
        replay(sys.argv[2], sys.argv[3])
    elif mode == "closed":
        a = sys.argv[3:]
        closed(sys.argv[2], int(a[0]), int(a[1]), float(a[2]), float(a[3]), float(a[4]),
               float(a[5]), float(a[6]), float(a[7]), float(a[8]), int(a[9]))
