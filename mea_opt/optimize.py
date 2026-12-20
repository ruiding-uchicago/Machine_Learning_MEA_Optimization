"""Model-guided recipe search: genetic algorithm and 1-D/2-D parameter sweeps.

Candidates start from config.REFERENCE_RECIPE (reference recipe + test protocol) and override only
the searched variables. The GA searches config.GA_SPACE (DC, FP, SM, SC, AL, CL, FR); an optional
"solvent" gene (config.SOLVENT_GENE) takes the place of DC and FP and picks from
config.CANDIDATE_SOLVENTS. Every candidate is scored with TunedModel.predict.
"""
from __future__ import annotations

import itertools

import numpy as np
import pandas as pd

from . import config, data

_SOLVENT_NAMES = config.CANDIDATE_SOLVENTS


def candidates(rows: list[dict] | pd.DataFrame, base: dict | None = None) -> pd.DataFrame:
    """Full input rows: base recipe (default REFERENCE_RECIPE) with the values of each row on top.
    A 'solvent' entry sets DC/FP; explicit DC/FP override it."""
    base = {**config.REFERENCE_RECIPE, **(base or {})}
    rows = rows.to_dict("records") if isinstance(rows, pd.DataFrame) else rows
    out = []
    for r in rows:
        c = {**base, **r}
        dc, fp = config.SOLVENTS[c["solvent"]] if c["solvent"] in config.SOLVENTS else (c["DC"], c["FP"])
        c["DC"], c["FP"] = r.get("DC", dc), r.get("FP", fp)
        c["solvent"] = data.solvent_name(c["DC"], c["FP"])
        out.append(c)
    df = pd.DataFrame(out)
    return df[["solvent"] + config.FEATURES_FULL]


def score(model, df: pd.DataFrame) -> pd.DataFrame:
    out = df.copy()
    out[f"pred_{model.target}"] = model.predict(df)
    return out


def _values(spec) -> list:
    if isinstance(spec, tuple):
        start, stop, step = spec
        return list(np.round(np.arange(start, stop - step / 2, step), 6))
    return list(spec)


def sweep(model, variables: dict | str, base: dict | None = None) -> pd.DataFrame:
    """Predict over the full grid of `variables` ({name: values or (start, stop, step)} or the
    name of a config.SWEEPS entry), other inputs from the base recipe."""
    variables = config.SWEEPS[variables] if isinstance(variables, str) else variables
    names = list(variables)
    grid = [dict(zip(names, combo)) for combo in itertools.product(*(_values(variables[n]) for n in names))]
    return score(model, candidates(grid, base))


def sweep_models(fitted: dict, variables: dict | str, base: dict | None = None) -> pd.DataFrame:
    """sweep() for several surrogates ({label: TunedModel}, see regression.fit_many), stacked with
    a `model` column; the prediction column is `pred_<target>`."""
    parts = [sweep(tm, variables, base).assign(model=label) for label, tm in fitted.items()]
    out = pd.concat(parts, ignore_index=True)
    return out[["model"] + [c for c in out.columns if c != "model"]]


def _import_sko():
    import multiprocessing as mp
    orig = mp.set_start_method
    mp.set_start_method = lambda *a, **k: None
    try:
        from sko.GA import GA
        from sko.tools import set_run_mode
    finally:
        mp.set_start_method = orig
    return GA, set_run_mode


def decode(G: np.ndarray, space: dict) -> pd.DataFrame:
    """Genomes -> recipes: solvent index floored, SM rounded to 0/1, other genes rounded to their precision."""
    rows = []
    for g in np.atleast_2d(G):
        r = {}
        for (name, (_, _, prec)), v in zip(space.items(), g):
            if name == "solvent":
                r[name] = _SOLVENT_NAMES[min(int(np.floor(v)), len(_SOLVENT_NAMES) - 1)]
            elif name == "SM":
                r[name] = int(np.clip(np.rint(v), 0, 1))
            else:
                r[name] = round(round(float(v) / prec) * prec, 6)
        rows.append(r)
    return pd.DataFrame(rows)


def ga(model, profile: str = "paper", space: dict | None = None, base: dict | None = None,
       n: int = config.GA["n_best"]) -> pd.DataFrame:
    """scikit-opt GA over `space` (default config.GA_SPACE). Minimizes Pt utilization or
    maximizes power density, depending on model.target. Returns the n best distinct recipes
    from all generation bests and final populations, with the nearest named solvent."""
    GA, set_run_mode = _import_sko()
    space = space or config.GA_SPACE
    s = config.GA_QUICK if profile == "quick" else config.GA
    genes = list(space)
    sign = 1.0 if config.TARGETS[model.target][1] == "min" else -1.0

    def f(P):
        return sign * model.predict(candidates(decode(P, space), base))

    set_run_mode(f, "vectorization")
    pool = []
    for _ in range(s["runs"]):
        opt = GA(func=f, n_dim=len(genes), size_pop=s["size_pop"], max_iter=s["max_iter"],
                 prob_mut=s["prob_mut"], lb=[space[g][0] for g in genes], ub=[space[g][1] for g in genes],
                 precision=[space[g][2] for g in genes])
        opt.run()
        pool += [np.asarray(opt.generation_best_X, float), np.asarray(opt.X, float)]
    rec = decode(np.vstack(pool), space).drop_duplicates(ignore_index=True)
    out = score(model, candidates(rec, base))
    out.insert(1, "nearest_solvent", [data.nearest_solvent(d, f) for d, f in zip(out.DC, out.FP)])
    col = f"pred_{model.target}"
    return out.sort_values(col, ascending=sign > 0).head(n).reset_index(drop=True)
