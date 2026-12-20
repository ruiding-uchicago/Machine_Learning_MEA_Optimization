"""Command line: python -m mea_opt <command> [options]   (one JSON object or one CSV table on stdout)

  info                                                         data overview (JSON)
  evaluate   --target --features --models --profile --reduce    nine CV-tuned models with metrics (CSV)
  importance --target --features --models --profile             CV-R2-weighted feature ranking (CSV)
  fit        --target --features --model --profile --out        surrogate tuned and refit on all records (JSON)
  optimize   [--model PKL] --n --profile                        GA recipes; default surrogate config.GA_SURROGATE (CSV)
  sweep      [--model PKL] --name | --vars VAR=start:stop:step  1-D/2-D sweep; default config.SWEEP_MODELS (CSV)
  trees      --target --features --models --profile             root-split / minimal-depth table; default
                                                                config.TREE_STRUCTURE_MODELS (CSV)
  rules      --target --level                                   2-item association rules item -> good target (CSV)
  embed      --method --dims                                    PCA / t-SNE map of the inputs (CSV)

Every command takes --data PATH (a CSV with the columns of data/mea_records.csv). Profiles:
paper = published setting per model (default), full = the study's search grids, quick = smoke test.
"""
from __future__ import annotations

import argparse
import json
import signal
import sys

from . import config
from .models import PROFILES

_TARGETS = list(config.TARGETS)
_SETS = list(config.FEATURE_SETS)


def _var(spec: str):
    name, rng = spec.split("=")
    if ":" in rng:
        return name, tuple(float(x) for x in rng.split(":"))
    vals = [x for x in rng.split(",")]
    return name, [v if name == "solvent" else float(v) for v in vals]


def _csv(df, index=True):
    df.round(5).to_csv(sys.stdout, index=index)


def main(argv=None):
    if hasattr(signal, "SIGPIPE"):                 # quiet exit when piped into head
        signal.signal(signal.SIGPIPE, signal.SIG_DFL)
    common = argparse.ArgumentParser(add_help=False)
    common.add_argument("--data", metavar="PATH", default=None,
                        help="record table CSV (default: the packaged data/mea_records.csv)")
    p = argparse.ArgumentParser(prog="mea_opt", description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = p.add_subparsers(dest="cmd", required=True)
    sub.add_parser("info", parents=[common])

    def model_args(e, target="pt_util", features="full"):
        e.add_argument("--target", default=target, choices=_TARGETS)
        e.add_argument("--features", default=features, choices=_SETS)
        e.add_argument("--profile", default="paper", choices=PROFILES)

    for cmd in ("evaluate", "importance"):
        e = sub.add_parser(cmd, parents=[common])
        model_args(e)
        e.add_argument("--models", nargs="*", default=None, help=f"default: {' '.join(config.MODELS)}")
        e.add_argument("--groups", metavar="COLUMN", default=None, help="record-table column for grouped CV folds")
        if cmd == "evaluate":
            e.add_argument("--reduce", type=int, default=None, choices=[2, 3], help="PCA components")

    sur = config.GA_SURROGATE
    f = sub.add_parser("fit", parents=[common])
    model_args(f, sur["target"], sur["feature_set"])
    f.add_argument("--model", default=sur["model"], choices=config.MODELS)
    f.add_argument("--reduce", type=int, default=None, choices=[2, 3], help="PCA components")
    f.add_argument("--groups", metavar="COLUMN", default=None, help="record-table column for grouped CV folds")
    f.add_argument("--out", default="surrogate.pkl")

    o = sub.add_parser("optimize", parents=[common])
    o.add_argument("--model", default=None, help="saved surrogate (default: fit config.GA_SURROGATE)")
    o.add_argument("--n", type=int, default=config.GA["n_best"])
    o.add_argument("--profile", default="paper", choices=PROFILES)

    s = sub.add_parser("sweep", parents=[common])
    s.add_argument("--model", default=None, help="saved surrogate (default: fit config.SWEEP_MODELS)")
    s.add_argument("--target", default=config.SWEEP_MODELS["target"], choices=_TARGETS,
                   help="target of the default sweep models")
    s.add_argument("--name", choices=list(config.SWEEPS), help="named sweep from config.SWEEPS")
    s.add_argument("--vars", nargs="*", help="e.g. FR=0.1:1.01:0.1 or solvent=IPA,acetone")
    s.add_argument("--profile", default="paper", choices=PROFILES)

    t = sub.add_parser("trees", parents=[common])
    model_args(t, config.TREE_STRUCTURE_MODELS["target"], config.TREE_STRUCTURE_MODELS["feature_set"])
    t.add_argument("--models", nargs="*", default=None,
                   help=f"default: {' '.join(config.TREE_STRUCTURE_MODELS['models'])}")

    r = sub.add_parser("rules", parents=[common])
    r.add_argument("--target", default="pt_util", choices=_TARGETS)
    r.add_argument("--level", type=float, default=None, help="good-target threshold (config.APRIORI_LEVELS)")

    m = sub.add_parser("embed", parents=[common])
    m.add_argument("--method", default="pca", choices=["pca", "tsne"])
    m.add_argument("--dims", type=int, default=2, choices=[2, 3])
    a = p.parse_args(argv)

    if a.cmd == "info":
        from .data import summary
        print(json.dumps(summary(a.data), indent=1))
    elif a.cmd == "evaluate":
        from .regression import evaluate
        table, _, (fit_ids, eval_ids) = evaluate(a.target, a.features, a.models, a.profile, a.reduce,
                                                 groups=a.groups, path=a.data)
        table.insert(0, "n_test", len(eval_ids))
        table.insert(0, "n_train", len(fit_ids))
        _csv(table)
    elif a.cmd == "importance":
        from .interpret import rank
        _csv(rank(a.target, a.features, a.models, a.profile, groups=a.groups, path=a.data))
    elif a.cmd == "fit":
        from .regression import fit
        tm = fit(a.target, a.features, a.model, a.profile, a.reduce, groups=a.groups, path=a.data)
        tm.save(a.out)
        print(json.dumps({"saved": a.out, "model": tm.name, "target": tm.target, "rows": tm.n_rows,
                          "features": " ".join(tm.features), "reduce": tm.reduce, "params": tm.params,
                          **{k: round(v, 4) for k, v in tm.cv.items()}}, indent=1, default=str))
    elif a.cmd == "optimize":
        from .optimize import ga
        from .regression import TunedModel, fit
        tm = TunedModel.load(a.model) if a.model else fit(profile=a.profile, path=a.data)
        _csv(ga(tm, a.profile, n=a.n), index=False)
    elif a.cmd == "sweep":
        from .optimize import sweep, sweep_models
        from .regression import TunedModel, fit_many
        if not (a.name or a.vars):
            p.error("sweep needs --name or --vars")
        spec = a.name if a.name else dict(_var(v) for v in a.vars)
        if a.model:
            df = sweep(TunedModel.load(a.model), spec)
        else:
            fitted, _ = fit_many(a.target, config.SWEEP_MODELS["models"], a.profile, a.data)
            df = sweep_models(fitted, spec)
        _csv(df, index=False)
    elif a.cmd == "trees":
        from .interpret import tree_structures
        _csv(tree_structures(a.target, a.features, a.models, a.profile, a.data), index=False)
    elif a.cmd == "rules":
        from .mining import association_rules
        _csv(association_rules(a.target, a.level, a.data), index=False)
    elif a.cmd == "embed":
        from .mining import embed
        df = embed(a.method, a.dims, path=a.data)
        if "explained_variance_ratio" in df.attrs:
            print(json.dumps({"explained_variance_ratio": [round(v, 4) for v in df.attrs["explained_variance_ratio"]]}),
                  file=sys.stderr)
        _csv(df)


if __name__ == "__main__":
    main()
