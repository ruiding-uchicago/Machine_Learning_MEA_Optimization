# Regression models (power density and Pt utilization at 0.6 V)

Code: `models.py`, `ann.py`, `regression.py`. Settings: `config.py` (`MODELS`, `CV_FOLDS`, `GRIDS_FULL`, `GRIDS_REDUCED`, `PAPER_SETTINGS`, `QUICK_GRIDS`, `GA_SURROGATE`, `SWEEP_MODELS`, `TREE_STRUCTURE_MODELS`, `ANN_TRAINING`).

## Nine algorithms

| key | model | notes |
|---|---|---|
| `LGBM` | LightGBM | |
| `XGB` | XGBoost | `reg:squarederror`, gbtree |
| `CAT` | CatBoost | |
| `GB` | sklearn GradientBoosting | |
| `RF` | sklearn RandomForest | |
| `ET` | sklearn ExtraTreeRegressor | a single extremely randomized tree |
| `DT` | sklearn DecisionTree | |
| `ADA` | sklearn AdaBoost | default depth-3 tree base learner |
| `ANN` | PyTorch MLP (`ann.TorchMLP`) | needs the `[ann]` extra |

Every model is a scikit-learn `Pipeline`. The ANN and any PCA step get a `StandardScaler`. A model whose optional package is missing is skipped with a warning; `evaluate` lists it with `params = skipped: ...`.

**ANN** (the study's network):
- Architecture: input → Dense(n, ReLU) → Dropout → Dense(n, ReLU) → Dropout → Dense(1), N(0, 0.05) initialization.
- Training: Adam with MSE loss plus L2 on the hidden weights. The target is standardized inside `fit`.
- Epochs: `epochs` is an upper bound. Training stops after 20 epochs without improvement on a 20 % validation fraction of the fit rows, and the best weights are kept.

## Tuning and metrics

- `regression.tune(name, X, y, target, feature_set, profile)` runs `GridSearchCV` with shuffled 5-fold CV and refits the setting with the lowest mean CV MSE. Per-fold MSE, RMSE, MAE and R² of that setting are reported as mean ± std (`cv_*`).
- `regression.evaluate(target, feature_set, models, profile, reduce)` tunes the nine models and returns one row per model with `cv_*`, `test_*` and `params`.
- `--groups COLUMN` (`groups=`) builds the CV folds with `GroupKFold` on that record-table column.
- Metrics (`regression.metrics`): `r2`, `rmse`, `mse`, `mae` and the Pearson correlation `r`.

## Profiles

| profile | grid | when |
|---|---|---|
| `paper` (CLI default) | `PAPER_SETTINGS[(target, input set)]`: the setting the study selected for each model | default; about 30 s for all nine models |
| `full` | the study's search space: `GRIDS_FULL` (SI Table S1) for the 19 inputs, `GRIDS_REDUCED` (Table S2) for 13 inputs, custom lists and PCA; XGB/CAT/ADA ranges in Table S1 differ per target | re-running the search; LightGBM alone has ~4 × 10⁵ settings and the ANN 24,192, so expect hours to days |
| `quick` | `QUICK_GRIDS`: 1–4 settings per model | smoke tests |

`PAPER_SETTINGS` covers both targets and four input sets:

| input set | power_density | pt_util |
|---|---|---|
| `full` (19 inputs) | Table S3 | Table S4 |
| `selected` (13 inputs) | Table S5 | Table S6 |
| `pca2` (19 inputs → PCA 2) | Table S7 | Table S9 |
| `pca3` (19 inputs → PCA 3) | Table S8 | Table S10 |

A custom feature list uses the `selected` setting under `paper` (`config.PAPER_CUSTOM_SET`).

## Models used at each stage

| stage (paper section) | config | models | command default |
|---|---|---|---|
| GA recipe search (6.2) | `GA_SURROGATE` | ANN, pt_util, 13 inputs | `fit`, `optimize` |
| interaction views (6.1–6.4) and parameter sweeps (7) | `SWEEP_MODELS` | ANN, CatBoost, GB, each on 19 and 13 inputs (6 models), pt_util | `sweep` |
| tree structure, TBRFA/EIX (6.5) | `TREE_STRUCTURE_MODELS` | LightGBM, XGBoost, RF, 13 inputs, pt_util | `trees` |

All stage models use the `paper` setting and are refit on all records (`regression.fit`, `regression.fit_many`).

## Feature engineering

- **Selected features**: the `selected` set (`data.md`). To derive a subset for new data, rank features with `interpret.rank` (`interpretation.md`).
- **PCA**: `reduce=2` or `3` adds StandardScaler + PCA inside the pipeline and selects the `pca2` / `pca3` settings.
- **t-SNE** has no transform for new rows, so it is used for maps (`mining.embed`).

## Surrogate for search

`regression.fit` builds the surrogate; see `optimization.md`.

## Practical use

- **New records.** Append rows with the same columns to a copy of `data/mea_records.csv` and pass it with `--data PATH` (CLI) or `path=` (`data.load`, `data.xy`, `regression.evaluate`, `regression.fit`, `interpret.rank`, `mining.*`). Fill `pt_util = 1000 (AL + CL) / power_density`; `data.load` computes it for blank cells.
- **Direct tuning.** `regression.tune(name, X, y, target, feature_set=[...])` tunes one model on any (X, y) with a custom column list.
- **New inputs.** Add the column to `config.FEATURES_FULL` (and to `FEATURES_SELECTED` if it belongs to the core set) and give it a value in `config.REFERENCE_RECIPE`; searches and sweeps take every input they do not vary from `REFERENCE_RECIPE`.
