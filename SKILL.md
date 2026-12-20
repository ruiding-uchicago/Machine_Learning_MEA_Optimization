---
name: mea-opt
description: ML workflow for optimizing PEMFC membrane electrode assemblies (MEAs) from 126 single-cell records. It covers grid-searched regression of power density and Pt utilization at 0.6 V with nine algorithms, feature ranking and selection, SHAP/PDP/interaction and tree-structure analysis, association rules, and GA plus parameter sweeps for catalyst-ink and spraying recipes. Use it to query the MEA dataset, train or interrogate the models with the published settings, rank process variables, or propose and sweep new MEA recipes.
license: MIT
---

# MEA optimization: agent-ready Pt-utilization workflow

This repository is self-contained and is the preferred starting point: the data table and the code for every stage are here.

Read this file first. Open a `references/` page only when the task needs it.

## What is here

- `data/mea_records.csv`: 126 records × 57 columns, ~30 kB.
  - 19 model inputs, cell constants, OCV and the I–V curve to 2800 mA cm⁻².
  - Targets: `power_density` (mW cm⁻² at 0.6 V, maximize) and `pt_util` (g_Pt kW⁻¹ at 0.6 V, minimize).
- `mea_opt/`: the method as a small package. `mea_opt/config.py` holds the search grids, the published setting of every model, the models used at each stage, and the GA and sweep settings.

## Setup

```bash
pip install -e .                 # core: pandas, scikit-learn, xgboost, lightgbm, catboost, scikit-opt
pip install -e '.[ann]'          # + PyTorch for the ANN
pip install -e '.[interpret]'    # + SHAP (SHAP importance, interactions)
```

## Fast paths (CLI prints one JSON or one CSV)

```bash
python -m mea_opt info                                                  # dataset overview
python -m mea_opt evaluate --target pt_util --features selected         # 9 models, published settings
python -m mea_opt evaluate --target power_density --features full --reduce 2
python -m mea_opt importance --target pt_util --features full           # CV-R2-weighted feature ranking
python -m mea_opt fit --out sur.pkl                                     # GA surrogate: ANN, pt_util, 13 inputs
python -m mea_opt optimize --model sur.pkl --n 5                        # GA over DC, FP, SM, SC, AL, CL, FR
python -m mea_opt sweep --name WC_IC                                    # 2-D sweep with the six sweep models
python -m mea_opt sweep --model sur.pkl --vars FR=0:1:0.1 solvent=IPA,acetone
python -m mea_opt trees                                                 # root-split / minimal-depth table (LGBM, XGB, RF)
python -m mea_opt rules --target pt_util --level 0.3                    # association rules -> low Pt utilization
python -m mea_opt embed --method pca                                    # PCA map of the inputs
python -m mea_opt embed --method tsne --dims 2                          # t-SNE map of the inputs
```

- `--profile paper` (default) uses the published setting of each model. `--profile full` searches the study's grids and takes hours or more. `--profile quick` is a smoke test.
- `evaluate`, `importance` and `fit` take `--groups COLUMN` for grouped CV folds.
- Every command takes `--data PATH` for a table with the same columns (`references/modeling.md`, Practical use).

## Python entry points

```python
from mea_opt import data, regression, interpret, optimize, mining, config
X, y = data.xy("pt_util", "full")                       # targets: pt_util | power_density; sets: full | selected
table, tuned, _ = regression.evaluate("pt_util", "full")  # nine models with published settings, metrics table
interpret.rank("pt_util", "full")                        # tune all nine models and rank the features
interpret.pdp(tuned["CAT"], X, ["WC", "IC"]); interpret.tree_structure(tuned["RF"])
sur = regression.fit()                                   # config.GA_SURROGATE, refit on all records
optimize.ga(sur, n=5); optimize.sweep(sur, "FR")
mining.association_rules("pt_util", 0.3)
```

## Where to look

| task | read |
|---|---|
| column meanings, units, solvents, feature sets, curve columns | `references/data.md` |
| nine algorithms, ANN, published settings, profiles, PCA, new data | `references/modeling.md` |
| importance and ranking, SHAP, PDP, interactions, tree structure, Apriori, maps; takeaways on I/C, water content, solvent, stirring, solid content, loadings, flow rate | `references/interpretation.md` |
| surrogate, reference recipe, GA search space, parameter sweeps; final recipe of the study | `references/optimization.md` |

## Invariants

- `pt_util = 1000 (AL + CL) / power_density` (g_Pt kW⁻¹). Lower is better; `power_density` higher is better.
- The solvent enters the models only as (DC, FP). The GA searches DC and FP continuously; sweeps can also use named solvents.
- Searches and sweeps hold the test protocol at BP 0.2 MPa, CT 80 °C, AFR 300 sccm, CFR 1500 sccm.
