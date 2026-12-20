"""Estimator factories, preprocessing pipelines and search grids.

Every model is a scikit-learn Pipeline: [StandardScaler] -> [PCA] -> estimator.
Grids and published settings live in config.py.
"""
from __future__ import annotations

import warnings

from sklearn import ensemble, tree
from sklearn.decomposition import PCA
from sklearn.pipeline import Pipeline
from sklearn.preprocessing import StandardScaler

from . import config

PROFILES = ["paper", "full", "quick"]


def _lgbm():
    import lightgbm
    return lightgbm.LGBMRegressor(verbose=-1)


def _xgb():
    import xgboost
    return xgboost.XGBRegressor(objective="reg:squarederror", booster="gbtree", verbosity=0)


def _cat():
    import catboost
    return catboost.CatBoostRegressor(verbose=0, allow_writing_files=False)


def preload_boosters():
    """Load LightGBM and XGBoost ahead of torch."""
    for mod in ("lightgbm", "xgboost"):
        try:
            __import__(mod)
        except ImportError:
            pass


def _ann():
    preload_boosters()
    try:
        import torch  # noqa: F401
        from .ann import TorchMLP
    except ImportError as e:
        raise ImportError("the ANN needs `pip install 'mea-opt[ann]'` (PyTorch)") from e
    return TorchMLP()


REGRESSORS = {
    "LGBM": _lgbm, "XGB": _xgb, "CAT": _cat,
    "GB": ensemble.GradientBoostingRegressor,
    "RF": ensemble.RandomForestRegressor,
    "ET": tree.ExtraTreeRegressor,
    "DT": tree.DecisionTreeRegressor,
    "ADA": ensemble.AdaBoostRegressor,
    "ANN": _ann,
}


def make(name: str):
    """Unfitted estimator, or None (with a warning) when its optional package is not installed."""
    if name not in REGRESSORS:
        raise ValueError(f"model must be one of {list(REGRESSORS)}")
    try:
        return REGRESSORS[name]()
    except ImportError as e:
        warnings.warn(f"skipping {name}: {e}")
        return None


def pipeline(name: str, reduce: int | None = None) -> Pipeline | None:
    """[StandardScaler] -> [PCA(reduce)] -> model. The ANN and PCA get the scaler."""
    est = make(name)
    if est is None:
        return None
    steps = []
    if name == "ANN" or reduce:
        steps.append(("scale", StandardScaler()))
    if reduce:
        steps.append(("reduce", PCA(n_components=reduce)))
    steps.append(("model", est))
    return Pipeline(steps)


def input_set(feature_set, reduce: int | None = None) -> str:
    """Key of config.PAPER_SETTINGS for a feature set: full | selected | pca2 | pca3."""
    if reduce:
        return f"pca{reduce}"
    return feature_set if isinstance(feature_set, str) else config.PAPER_CUSTOM_SET


def grid(name: str, target: str, feature_set, profile: str = "paper", reduce: int | None = None) -> dict:
    """Search grid for GridSearchCV; keys carry the 'model__' pipeline-step prefix.

    profile 'paper' : the published setting config.PAPER_SETTINGS[(target, input set)]
    profile 'full'  : the study's search space, config.GRIDS_FULL for the 19 named inputs,
                      GRIDS_REDUCED for 13 inputs, custom lists and PCA
    profile 'quick' : config.QUICK_GRIDS
    """
    if profile == "paper":
        key = (target, input_set(feature_set, reduce))
        if key not in config.PAPER_SETTINGS:
            raise ValueError(f"no published setting for {key}; use profile='full' or 'quick'")
        g = {k: [v] for k, v in config.PAPER_SETTINGS[key][name].items()}
    elif profile == "full":
        named_full = feature_set == "full" and not reduce
        src = config.GRIDS_FULL if named_full else config.GRIDS_REDUCED
        g = {k: (v[target] if isinstance(v, dict) else v) for k, v in src[name].items()}
    elif profile == "quick":
        g = config.QUICK_GRIDS[name]
    else:
        raise ValueError(f"profile must be one of {PROFILES}")
    return {f"model__{k}": list(v) for k, v in g.items()}
