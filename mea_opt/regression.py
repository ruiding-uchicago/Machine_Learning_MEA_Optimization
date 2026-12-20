"""Grid-searched regression of power density and Pt utilization.

tune: GridSearchCV with 5-fold CV on the rows it is given, refit of the setting with the lowest
mean CV MSE, per-fold CV metrics (MSE, RMSE, MAE, R2) of that setting.
evaluate: tune every model on one part of the records and report metrics on the other part.
fit: tune one model on all records (surrogate for search and sweeps).
"""
from __future__ import annotations

import pickle
import warnings
from dataclasses import dataclass, field

import numpy as np
import pandas as pd
from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.model_selection import GridSearchCV, GroupKFold, KFold

from . import config, data, models

_SCORING = {"mse": "neg_mean_squared_error", "mae": "neg_mean_absolute_error", "r2": "r2"}


def metrics(y_true, y_pred) -> dict:
    y_true, y_pred = np.asarray(y_true, float), np.asarray(y_pred, float)
    mse = mean_squared_error(y_true, y_pred)
    return {"r2": r2_score(y_true, y_pred), "rmse": float(np.sqrt(mse)), "mse": mse,
            "mae": mean_absolute_error(y_true, y_pred), "r": float(np.corrcoef(y_true, y_pred)[0, 1])}


@dataclass
class TunedModel:
    """A fitted pipeline with the CV evidence that selected it."""
    name: str
    target: str
    features: list
    estimator: object
    params: dict
    cv: dict                              # mean/std of per-fold metrics for the chosen setting
    reduce: int | None = None
    n_rows: int = 0
    extra: dict = field(default_factory=dict)

    def predict(self, X: pd.DataFrame) -> np.ndarray:
        return np.ravel(self.estimator.predict(X[self.features]))

    def save(self, path):
        with open(path, "wb") as f:
            pickle.dump(self, f)

    @staticmethod
    def load(path) -> "TunedModel":
        models.preload_boosters()
        with open(path, "rb") as f:
            return pickle.load(f)


def _cv_summary(gs: GridSearchCV) -> dict:
    i, k = gs.best_index_, gs.n_splits_
    r = gs.cv_results_
    fold = {"mse": np.array([-r[f"split{s}_test_mse"][i] for s in range(k)]),
            "mae": np.array([-r[f"split{s}_test_mae"][i] for s in range(k)]),
            "r2": np.array([r[f"split{s}_test_r2"][i] for s in range(k)])}
    fold["rmse"] = np.sqrt(fold["mse"])
    out = {}
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        for m, v in fold.items():
            out[f"cv_{m}"], out[f"cv_{m}_std"] = float(np.nanmean(v)), float(np.nanstd(v))
    return out


def tune(name: str, X: pd.DataFrame, y: pd.Series, target: str, feature_set="full",
         profile: str = "paper", reduce: int | None = None, folds: int = config.CV_FOLDS,
         groups=config.GROUPS) -> TunedModel | None:
    """GridSearchCV on (X, y), refit on all of (X, y) with the lowest mean CV MSE.

    feature_set: a named set or the list of columns of X (selects the published setting under
    profile='paper', see models.grid). Folds: shuffled KFold, or GroupKFold when `groups` is a
    record-table column or a Series indexed by record id. Returns None when the model's optional
    package is not installed."""
    pipe = models.pipeline(name, reduce)
    if pipe is None:
        return None
    g = data.group_labels(X.index, groups)
    cv = KFold(folds, shuffle=True) if g is None else GroupKFold(folds, shuffle=True)
    gs = GridSearchCV(pipe, models.grid(name, target, feature_set, profile, reduce),
                      scoring=_SCORING, refit=config.REFIT_METRIC, cv=cv,
                      n_jobs=1 if name == "ANN" else config.N_JOBS)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        gs.fit(X, y, groups=g)
    params = {k.removeprefix("model__"): v for k, v in gs.best_params_.items()}
    return TunedModel(name, target, list(X.columns), gs.best_estimator_, params, _cv_summary(gs),
                      reduce, len(X))


def _ordered(names):
    return sorted(names or config.MODELS, key=lambda n: n == "ANN")   # torch last


def evaluate(target: str = "pt_util", feature_set="full", model_names=None, profile: str = "paper",
             reduce: int | None = None, split=None, groups=config.GROUPS, path=None):
    """Tune each model on one part of the records and predict the other part.

    Returns (table, tuned, split): table has one row per model with cv_*, test_* and params
    (skipped models keep empty metrics), tuned maps model name -> TunedModel, split =
    (fit_ids, eval_ids). `split` accepts a (fit_ids, eval_ids) pair."""
    X, y = data.xy(target, feature_set, path)
    groups = data.group_series(groups, path)
    a, b = split if split is not None else data.split(X.index, groups=groups)
    rows, tuned = [], {}
    for name in _ordered(model_names):
        tm = tune(name, X.loc[a], y.loc[a], target, feature_set, profile, reduce, groups=groups)
        if tm is None:
            rows.append({"model": name, "params": f"skipped: needs {config.OPTIONAL_MODELS.get(name, 'an optional package')}"})
            continue
        tuned[name] = tm
        test_m = metrics(y.loc[b], tm.predict(X.loc[b]))
        rows.append({"model": name, **tm.cv, **{f"test_{k}": v for k, v in test_m.items()},
                     "params": tm.params})
    if not tuned:
        raise RuntimeError("no model could be fitted")
    table = pd.DataFrame(rows).set_index("model")
    table = table[[c for c in table.columns if c != "params"] + ["params"]]
    return table, tuned, (a, b)


def fit(target: str = config.GA_SURROGATE["target"], feature_set=config.GA_SURROGATE["feature_set"],
        name: str = config.GA_SURROGATE["model"], profile: str = "paper", reduce: int | None = None,
        groups=config.GROUPS, path=None) -> TunedModel:
    """Surrogate for search and sweeps: CV-tuned and refit on every record.
    Defaults: config.GA_SURROGATE (ANN, pt_util, 13 inputs)."""
    X, y = data.xy(target, feature_set, path)
    tm = tune(name, X, y, target, feature_set, profile, reduce, groups=data.group_series(groups, path))
    if tm is None:
        raise RuntimeError(f"no model could be fitted (skipped: {name})")
    return tm


def fit_many(target: str, specs, profile: str = "paper", path=None) -> tuple[dict, list]:
    """Fit several (feature_set, model) surrogates on all records.
    Returns ({'MODEL/feature_set': TunedModel}, skipped labels)."""
    fitted, skipped = {}, []
    for fs, name in sorted(specs, key=lambda s: s[1] == "ANN"):
        X, y = data.xy(target, fs, path)
        tm = tune(name, X, y, target, fs, profile)
        label = f"{name}/{fs if isinstance(fs, str) else 'custom'}"
        if tm is None:
            skipped.append(label)
        else:
            fitted[label] = tm
    if not fitted:
        raise RuntimeError(f"no model could be fitted (skipped: {skipped})")
    return fitted, skipped
