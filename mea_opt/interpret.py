"""Feature importance, ranking, SHAP, partial dependence, interactions and tree structure.

Model weights are the CV R2 of each TunedModel (members with CV R2 <= 0 get weight 0).
"""
from __future__ import annotations

import warnings

import numpy as np
import pandas as pd

from . import config


def top_models(tuned: dict, k: int = config.INTERPRET["top_k"]) -> list:
    """Model names ranked by CV R2 (best first)."""
    return sorted(tuned, key=lambda n: np.nan_to_num(tuned[n].cv["cv_r2"], nan=-np.inf), reverse=True)[:k]


def _predict_fn(tm):
    return lambda A: tm.estimator.predict(pd.DataFrame(np.asarray(A), columns=tm.features))


def shap_values(tm, X: pd.DataFrame, background: int = config.INTERPRET["shap_background"]) -> np.ndarray:
    """SHAP values (rows x features) in input units. TreeSHAP for tree models, permutation
    SHAP on the whole pipeline for config.INTERPRET['kernel_shap_models'] and PCA pipelines."""
    import shap
    X = X[tm.features]
    if tm.name not in config.INTERPRET["kernel_shap_models"] and not tm.reduce:
        try:
            return np.asarray(shap.TreeExplainer(tm.estimator[-1]).shap_values(X, check_additivity=False))
        except Exception:  # tree structure not readable by TreeSHAP -> model-agnostic path below
            pass
    masker = shap.maskers.Independent(X, max_samples=min(background, len(X)))
    ex = shap.PermutationExplainer(_predict_fn(tm), masker)
    evals = max(config.INTERPRET["shap_max_evals"], 2 * X.shape[1] + 1)
    return ex(X.values, max_evals=evals, silent=True).values


def _has_shap() -> bool:
    try:
        import shap  # noqa: F401
        return True
    except ImportError:
        warnings.warn("skipping SHAP importance: needs `pip install 'mea-opt[interpret]'`")
        return False


def importance(tm, X: pd.DataFrame, y: pd.Series, use_shap: bool = True) -> pd.DataFrame:
    """Normalized importance per feature: 'builtin' (model attribute, or permutation importance
    for the ANN) and 'shap' (mean |SHAP|, when use_shap). Each column sums to 1."""
    from sklearn.inspection import permutation_importance
    X = X[tm.features]
    final = tm.estimator[-1]
    if hasattr(final, "feature_importances_") and not tm.reduce:
        builtin = np.asarray(final.feature_importances_, float)
    else:
        pi = permutation_importance(tm.estimator, X, y, scoring="neg_mean_squared_error",
                                    n_repeats=config.INTERPRET["perm_repeats"])
        builtin = np.clip(pi.importances_mean, 0, None)
    out = pd.DataFrame({"builtin": builtin}, index=tm.features)
    if use_shap:
        out["shap"] = np.abs(shap_values(tm, X)).mean(0)
    return out / out.sum().replace(0, 1)


def rank_features(tuned: dict, X: pd.DataFrame, y: pd.Series) -> pd.DataFrame:
    """CV-R2-weighted importance and rank of every feature across models and both methods.

    weighted importance = normalized importance x CV R2; weighted rank = rank / CV R2.
    Returns one row per feature sorted by mean weighted importance (higher = more important).
    """
    parts, use_shap = [], _has_shap()
    for name, tm in tuned.items():
        w = tm.cv["cv_r2"]
        if not w > 0:
            continue
        imp = importance(tm, X, y, use_shap)
        for method in imp:
            parts.append(pd.DataFrame({"model": name, "method": method, "feature": imp.index,
                                       "importance": imp[method].values * w,
                                       "rank": imp[method].rank(ascending=False).values / w}))
    if not parts:
        raise RuntimeError("no model has a positive CV R2")
    long = pd.concat(parts, ignore_index=True)
    summ = long.groupby("feature").agg(importance=("importance", "mean"), importance_std=("importance", "std"),
                                       rank=("rank", "median"))
    summ["models"] = " ".join(long.model.unique())
    return summ.sort_values("importance", ascending=False)


def rank(target: str = "pt_util", feature_set="full", model_names=None, profile: str = "paper",
         groups=config.GROUPS, path=None) -> pd.DataFrame:
    """Tune every model (regression.tune) and rank the features with rank_features.
    The `models` column lists the models that contributed."""
    from . import data
    from .regression import _ordered, tune
    X, y = data.xy(target, feature_set, path)
    groups = data.group_series(groups, path)
    ids, _ = data.split(X.index, groups=groups)
    Xt, yt = X.loc[ids], y.loc[ids]
    tuned = {n: tune(n, Xt, yt, target, feature_set, profile, groups=groups) for n in _ordered(model_names)}
    tuned = {n: tm for n, tm in tuned.items() if tm is not None}
    if not tuned:
        raise RuntimeError("no model could be fitted")
    return rank_features(tuned, Xt, yt)


def pdp(tm, X: pd.DataFrame, features, grid: int = config.INTERPRET["pdp_grid"]) -> pd.DataFrame:
    """1-D or 2-D partial dependence of the model prediction (average over the rows of X)."""
    from sklearn.inspection import partial_dependence
    features = [features] if isinstance(features, str) else list(features)
    pd_ = partial_dependence(tm.estimator, X[tm.features], features, grid_resolution=grid,
                             percentiles=config.INTERPRET["pdp_percentiles"], kind="average")
    axes = pd_["grid_values"]
    mesh = np.meshgrid(*axes, indexing="ij")
    out = pd.DataFrame({f: m.ravel() for f, m in zip(features, mesh)})
    out["prediction"] = pd_["average"][0].ravel()
    return out


def interactions(tm, X: pd.DataFrame) -> pd.DataFrame:
    """Mean |SHAP interaction value| for every feature pair of a tree model, strongest first."""
    X = X[tm.features]
    final = tm.estimator[-1]
    if tm.name == "CAT":
        from catboost import Pool
        iv = final.get_feature_importance(Pool(X), type="ShapInteractionValues")[:, :-1, :-1]
    else:
        import shap
        iv = shap.TreeExplainer(final).shap_interaction_values(X)
    m = np.abs(np.asarray(iv)).mean(0)
    f = tm.features
    rows = [(f[i], f[j], 2 * m[i, j]) for i in range(len(f)) for j in range(i + 1, len(f))]
    return pd.DataFrame(rows, columns=["feature_1", "feature_2", "interaction"]) \
             .sort_values("interaction", ascending=False, ignore_index=True)


def _depth_table(trees: list[pd.DataFrame], features: list) -> pd.DataFrame:
    """trees: per tree a frame (feature, depth) of split nodes; root depth = 0."""
    roots = pd.Series(0, index=features)
    mins = {f: [] for f in features}
    for t in trees:
        if t.empty:
            continue
        root = t.loc[t.depth.idxmin(), "feature"]
        roots[root] += 1
        for f, d in t.groupby("feature").depth.min().items():
            mins[f].append(d)
    return pd.DataFrame({"root_count": roots,
                         "trees_used": {f: len(v) for f, v in mins.items()},
                         "mean_min_depth": {f: np.mean(v) if v else np.nan for f, v in mins.items()}}) \
             .sort_values(["root_count", "mean_min_depth"], ascending=[False, True])


def tree_structure(tm) -> pd.DataFrame:
    """How often each feature is the root split and its mean minimal depth across the trees
    of a tree or tree-ensemble model (LGBM, XGB, RF, GB, ADA, DT, ET)."""
    final, f = tm.estimator[-1], tm.features
    trees = []
    if tm.name == "LGBM":
        df = final.booster_.trees_to_dataframe().dropna(subset=["split_feature"])
        for _, t in df.groupby("tree_index"):
            trees.append(pd.DataFrame({"feature": t.split_feature.values, "depth": t.node_depth.values - 1}))
    elif tm.name == "XGB":
        df = final.get_booster().trees_to_dataframe()
        for _, t in df.groupby("Tree"):
            kids = {r.ID: (r.Yes, r.No) for r in t.itertuples() if r.Feature != "Leaf"}
            feat = dict(zip(t.ID, t.Feature))
            stack, rows = [(t.ID.iloc[0], 0)], []
            while stack:
                node, d = stack.pop()
                if node in kids:
                    rows.append((feat[node], d))
                    stack += [(kids[node][0], d + 1), (kids[node][1], d + 1)]
            trees.append(pd.DataFrame(rows, columns=["feature", "depth"]))
    elif hasattr(final, "estimators_") or hasattr(final, "tree_"):
        for est in (np.ravel(final.estimators_) if hasattr(final, "estimators_") else [final]):
            tr = est.tree_
            stack, rows = [(0, 0)], []
            while stack:
                node, d = stack.pop()
                if tr.children_left[node] != -1:
                    rows.append((f[tr.feature[node]], d))
                    stack += [(tr.children_left[node], d + 1), (tr.children_right[node], d + 1)]
            trees.append(pd.DataFrame(rows, columns=["feature", "depth"]))
    else:
        raise ValueError("tree_structure supports LGBM, XGB and sklearn trees/ensembles")
    return _depth_table(trees, f)


def tree_structures(target: str = config.TREE_STRUCTURE_MODELS["target"],
                    feature_set=config.TREE_STRUCTURE_MODELS["feature_set"],
                    model_names=None, profile: str = "paper", path=None) -> pd.DataFrame:
    """tree_structure of each model refit on all records, stacked with a `model` column.
    Defaults: config.TREE_STRUCTURE_MODELS (LGBM, XGB, RF on the 13 inputs, pt_util)."""
    from .regression import fit_many
    names = model_names or config.TREE_STRUCTURE_MODELS["models"]
    fitted, _ = fit_many(target, [(feature_set, n) for n in names], profile, path)
    parts = [tree_structure(tm).rename_axis("feature").reset_index().assign(model=tm.name)
             for tm in fitted.values()]
    out = pd.concat(parts, ignore_index=True)
    return out[["model", "feature", "root_count", "trees_used", "mean_min_depth"]]
