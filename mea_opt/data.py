"""Load the MEA record table and build model inputs.

data/mea_records.csv   126 single-cell records: 19 model inputs, cell constants, 2 targets with
                       class labels, OCV and the I-V curve. Column meanings: references/data.md.

`load(path)` reads this table or any CSV with the same columns. Source-style headers (for example
"Flow Rate (mL min-1)") are renamed to the canonical names through SOURCE_COLUMNS.
"""
from __future__ import annotations

import re
from pathlib import Path

import numpy as np
import pandas as pd

from . import config

_PKG = Path(__file__).resolve().parent
DATA_DIR = _PKG / "data" if (_PKG / "data").is_dir() else _PKG.parent / "data"  # installed | source tree
RECORDS_CSV = DATA_DIR / "mea_records.csv"
CURRENTS = config.CURVE_CURRENTS

# Source header (lower case, units in parentheses dropped) -> canonical column name.
SOURCE_COLUMNS = {
    "membrane ew": "membrane_EW",
    "membrane thickness": "MT",
    "gdl": "GDL",
    "gde": "GDE",
    "catalyst": "catalyst_Pt_frac",
    "dielectric constant": "DC",
    "flash point": "FP",
    "stirring method": "SM",
    "stirring temp": "ST",
    "flow rate": "FR",
    "water content": "WC",
    "nafion ew": "EW",
    "anodic platinum loading amount": "AL",
    "cathodic platinum loading amount": "CL",
    "drying temperature": "DT",
    "rh": "RH",
    "i/c": "IC",
    "cell temperature": "CT",
    "anode flow rate": "AFR",
    "cathode flow rate": "CFR",
    "backpressure": "BP",
    "active area": "AA",
    "solid content": "SC",
    "power density at 0.6v": "power_density",
    "pt consumption per kw@0.65v": "pt_util",
    "pd06_cl": "power_density_class",
    "ptutil_cl": "pt_util_class",
    "open circuit voltage": "ocv",
    **{f"voltage {j}ma.cm-2": f"V_{j}" for j in CURRENTS},
}


def _key(header: str) -> str:
    return re.sub(r"\s+", " ", re.sub(r"\(.*?\)", "", header)).strip().lower()


def _read(path) -> pd.DataFrame:
    try:
        return pd.read_csv(path)
    except UnicodeDecodeError:
        return pd.read_csv(path, encoding="gb18030")


def load(path=None) -> pd.DataFrame:
    """The record table indexed by record id (default: data/mea_records.csv).

    Headers are mapped to canonical names, records without an `id` are numbered from 1, and blank
    `pt_util` cells are filled with 1000 (AL + CL) / power_density."""
    df = _read(path or RECORDS_CSV)
    df = df.rename(columns={c: SOURCE_COLUMNS[_key(c)] for c in df.columns if _key(c) in SOURCE_COLUMNS})
    if "id" not in df.columns:
        df.insert(0, "id", np.arange(1, len(df) + 1))
    df = df.set_index("id")
    if {"AL", "CL", "power_density"} <= set(df.columns):
        pt = 1000 * (df["AL"] + df["CL"]) / df["power_density"]
        df["pt_util"] = df["pt_util"].fillna(pt) if "pt_util" in df.columns else pt
    return df


def features(name: str | list = "full") -> list:
    """Feature list for a named set ('full', 'selected') or a list of column names."""
    return list(config.FEATURE_SETS[name]) if isinstance(name, str) else list(name)


def xy(target: str = "pt_util", feature_set: str | list = "full", path=None):
    """(X, y) for one target; rows keep their record id as index. Rows without a target value are dropped."""
    if target not in config.TARGETS:
        raise ValueError(f"target must be one of {list(config.TARGETS)}")
    df = load(path).dropna(subset=[target])
    return df[features(feature_set)].astype(float), df[target].astype(float)


def group_series(groups, path=None):
    """Group labels indexed by record id: a column of the record table, a Series, or None."""
    if groups is None or isinstance(groups, pd.Series):
        return groups
    return load(path)[groups]


def group_labels(index, groups=None):
    """Group label per record id (array aligned with `index`), or None."""
    if groups is None:
        return None
    labels = group_series(groups)
    return labels.loc[np.asarray(index)].to_numpy()


def split(index, test_size: float = config.TEST_SIZE, groups=config.GROUPS):
    """(fit_ids, eval_ids) record-id partition used by regression.evaluate and interpret.rank."""
    from sklearn.model_selection import GroupShuffleSplit, train_test_split
    ids = np.asarray(index)
    g = group_labels(ids, groups)
    if g is None:
        a, b = train_test_split(ids, test_size=test_size)
    else:
        tr, te = next(GroupShuffleSplit(n_splits=1, test_size=test_size).split(ids, groups=g))
        a, b = ids[tr], ids[te]
    return np.sort(a), np.sort(b)


def solvent_name(dc: float, fp: float) -> str:
    for name, (d, f) in config.SOLVENTS.items():
        if np.isclose(d, dc) and np.isclose(f, fp):
            return name
    return f"DC{dc:g}/FP{fp:g}"


def nearest_solvent(dc: float, fp: float) -> str:
    """Named solvent closest to (DC, FP) in standardized units of the table's solvents."""
    pts = np.array(list(config.SOLVENTS.values()))
    d = ((pts - [dc, fp]) / pts.std(0)) ** 2
    return list(config.SOLVENTS)[int(d.sum(1).argmin())]


def curves(path=None) -> pd.DataFrame:
    """Polarization curves in long form: id, j (mA cm-2), V (V). Points not recorded are dropped."""
    df = load(path)
    cols = [f"V_{j}" for j in CURRENTS]
    long = df[cols].set_axis(CURRENTS, axis=1).reset_index().melt(id_vars="id", var_name="j", value_name="V")
    return long.dropna(subset=["V"]).astype({"j": int}).sort_values(["id", "j"], ignore_index=True)


def summary(path=None) -> dict:
    df = load(path)
    good = {t: int((df[t] >= v).sum() if op == ">=" else (df[t] <= v).sum())
            for t, (op, v) in config.CLASS_THRESHOLDS.items()}
    return {
        "records": len(df),
        "columns": len(df.columns) + 1,
        "features_full": " ".join(config.FEATURES_FULL),
        "features_selected": " ".join(config.FEATURES_SELECTED),
        "targets": {t: {"unit": u, "goal": g, "min": float(df[t].min()), "max": float(df[t].max()),
                        "median": float(df[t].median())} for t, (u, g) in config.TARGETS.items()},
        "good_records": {f"{t} {op} {v}": good[t] for t, (op, v) in config.CLASS_THRESHOLDS.items()},
        "solvents": df.apply(lambda r: solvent_name(r.DC, r.FP), axis=1).value_counts().to_dict(),
        "curve_points": int(df[[f"V_{j}" for j in CURRENTS if f"V_{j}" in df]].notna().sum().sum()),
    }
