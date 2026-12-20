"""Model-free views of the table: correlations, association rules and 2-D/3-D maps.

Association rules: every record becomes a transaction of discretized process items plus one
target item ("pt_util<=0.2" or its complement); Apriori with itemsets of length 2 gives the rules
item -> good target, ranked by lift. Maps: PCA or t-SNE of the standardized inputs, coloured by the
good/other label.
"""
from __future__ import annotations

import numpy as np
import pandas as pd

from . import config, data


def correlations(method: str = "spearman", feature_set="full", path=None) -> pd.DataFrame:
    """Correlation matrix of the inputs and both targets ('pearson', 'spearman', 'kendall')."""
    df = data.load(path)
    return df[data.features(feature_set) + list(config.TARGETS)].corr(method=method)


def _bin(name: str, s: pd.Series) -> pd.Series:
    edges = config.APRIORI_BINS[name]
    lab, lo = [], None
    for e in edges:
        lab.append(f"{name}<={e:g}" if lo is None else f"{lo:g}<{name}<={e:g}")
        lo = e
    lab.append(f"{name}>{lo:g}")
    return pd.cut(s, [-np.inf, *edges, np.inf], labels=lab).astype(str)


def _good_item(target: str, level: float) -> str:
    return f"{target}{'<=' if config.TARGETS[target][1] == 'min' else '>='}{level:g}"


def transactions(target: str = "pt_util", level: float | None = None, path=None) -> pd.DataFrame:
    """One row per record: item strings for config.APRIORI_ITEMS plus the target item."""
    df = data.load(path).dropna(subset=[target])
    level = config.APRIORI_LEVELS[target][0] if level is None else level
    out = pd.DataFrame(index=df.index)
    for col in config.APRIORI_ITEMS:
        if col == "solvent":
            out[col] = [data.solvent_name(d, f) for d, f in zip(df.DC, df.FP)]
        elif col in config.APRIORI_BINS:
            out[col] = _bin(col, df[col])
        elif col in config.APRIORI_LABELS:
            out[col] = df[col].map(config.APRIORI_LABELS[col])
        else:
            out[col] = [f"{col}={v:g}" for v in df[col]]
    good = df[target] <= level if config.TARGETS[target][1] == "min" else df[target] >= level
    item = _good_item(target, level)
    out[target] = np.where(good, item, f"not {item}")
    return out


def association_rules(target: str = "pt_util", level: float | None = None, path=None, **kw) -> pd.DataFrame:
    """Rules {process item} -> {good target item} from frequent 2-itemsets, ranked by lift.

    support = share of records with item and good target (>= min_support),
    confidence = support / support(item) (>= min_confidence), lift = confidence / support(good)."""
    p = {**config.APRIORI, **kw}
    level = config.APRIORI_LEVELS[target][0] if level is None else level
    tx = transactions(target, level, path)
    good_item = _good_item(target, level)
    good = (tx[target] == good_item).to_numpy()
    items = tx.drop(columns=target)
    n = len(tx)
    rows = []
    for col in items:
        for item, mask in items[col].groupby(items[col]).groups.items():
            has = items.index.isin(mask)
            both = int((has & good).sum())
            support, conf = both / n, both / has.sum()
            if support >= p["min_support"] and conf >= p["min_confidence"]:
                rows.append({"item": item, "target": good_item, "support": support, "confidence": conf,
                             "lift": conf / good.mean(), "count": both})
    out = pd.DataFrame(rows, columns=["item", "target", "support", "confidence", "lift", "count"])
    return out.sort_values(["lift", "count"], ascending=False, ignore_index=True)


def embed(method: str = "pca", dims: int = 2, feature_set="full", path=None) -> pd.DataFrame:
    """2-D/3-D map of the standardized inputs with good/other labels for both targets.
    PCA also returns explained variance in `attrs['explained_variance_ratio']`."""
    from sklearn.preprocessing import StandardScaler
    df = data.load(path)
    Z = StandardScaler().fit_transform(df[data.features(feature_set)])
    if method == "pca":
        from sklearn.decomposition import PCA
        model = PCA(n_components=dims)
    elif method == "tsne":
        from sklearn.manifold import TSNE
        model = TSNE(n_components=dims, **config.TSNE)
    else:
        raise ValueError("method must be 'pca' or 'tsne'")
    E = model.fit_transform(Z)
    out = pd.DataFrame(E, index=df.index, columns=[f"{method}{i + 1}" for i in range(dims)])
    for t, (op, v) in config.CLASS_THRESHOLDS.items():
        out[f"good_{t}"] = (df[t] >= v if op == ">=" else df[t] <= v).astype(int)
    if method == "pca":
        out.attrs["explained_variance_ratio"] = model.explained_variance_ratio_.tolist()
    return out
