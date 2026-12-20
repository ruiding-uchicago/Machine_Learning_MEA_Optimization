"""Every setting of the MEA optimization workflow, in one place.

Sections: features & targets | CV | search grids (the study's search space, SI Tables S1-S2) |
published settings per target, input set and model (SI Tables S3-S10) | models used per stage |
ANN | interpretation | association rules | maps | GA & parameter sweeps (SI Tables S15-S16).
"""

# ---------------------------------------------------------------- features & targets
FEATURES_FULL = ["MT", "GDE", "DC", "FP", "SM", "ST", "FR", "WC", "EW", "AL", "CL", "DT", "IC",
                 "CT", "AFR", "CFR", "AA", "SC", "BP"]                       # 15 preparation + 4 operating
FEATURES_SELECTED = ["DC", "FP", "SM", "FR", "WC", "AL", "CL", "IC", "CT", "AFR", "CFR", "SC", "BP"]
FEATURE_SETS = {"full": FEATURES_FULL, "selected": FEATURES_SELECTED}
OPERATING = ["CT", "AFR", "CFR", "BP"]                                       # cell test conditions

TARGETS = {  # column name -> (unit, direction)
    "power_density": ("mW cm-2 at 0.6 V", "max"),
    "pt_util": ("gPt kW-1 at 0.6 V = 1000 (AL + CL) / power_density", "min"),
}
CLASS_THRESHOLDS = {"power_density": (">=", 1000), "pt_util": ("<=", 0.25)}  # "good" label for maps
CURVE_CURRENTS = list(range(100, 2900, 100))                                 # mA cm-2 of the V_<j> columns

# Solvents in the table, identified by (dielectric constant DC, flash point FP in degC).
SOLVENTS = {
    "IPA": (18.3, 12.0), "acetone": (20.7, -20.0), "ethanol": (25.7, 12.0),
    "butanol": (17.8, 35.0), "butanol_dc17.1": (17.1, 35.0), "methanol": (32.6, 12.0),
    "acetonitrile": (38.8, 12.8), "ethylene_glycol": (41.2, 111.1), "water": (78.0, 100.0),
}
CANDIDATE_SOLVENTS = [  # organic solvents of the solvent sweep and the optional solvent gene
    "IPA", "acetone", "ethanol", "butanol", "methanol", "acetonitrile", "ethylene_glycol"]

# ---------------------------------------------------------------- cross-validation
TEST_SIZE = 0.15          # evaluation fraction used by regression.evaluate
CV_FOLDS = 5              # folds of the grid-search CV
GROUPS = None             # optional record-table column for grouped CV folds
REFIT_METRIC = "mse"      # GridSearchCV picks the setting with the lowest mean CV MSE
N_JOBS = -1               # parallel CV for tree models; ANN searches run in one process

MODELS = ["LGBM", "XGB", "CAT", "GB", "RF", "ET", "DT", "ADA", "ANN"]
# ET is a single extremely randomized tree (sklearn ExtraTreeRegressor).
OPTIONAL_MODELS = {"ANN": "torch"}  # model -> optional package (`pip install 'mea-opt[ann]'`)

# ---------------------------------------------------------------- search grids (profile="full")
# The search space of the study: SI Table S1 for the 19 inputs, Table S2 for 13 inputs and PCA.
_SS_FINE = [round(0.40 + 0.01 * i, 2) for i in range(21)]                    # 0.40 .. 0.60
_SS_COARSE = [0.4, 0.45, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75, 0.8, 0.85, 0.9, 0.95, 1]
_LR_COARSE = [0.001, 0.002, 0.004, 0.005, 0.006, 0.008, 0.01, 0.02, 0.04, 0.05, 0.06, 0.08,
              0.1, 0.12, 0.14, 0.15, 0.16, 0.18, 0.2, 0.4, 0.5, 0.6, 0.8, 1]
_LR_006_02 = [round(0.06 + 0.01 * i, 2) for i in range(15)]                  # 0.06 .. 0.20
_REG = [0, 0.001, 0.01, 0.0001, 0.00001]
_TREE = {"max_depth": [5, 6, 7, 8, 9, 10, 11, None], "max_features": [1.0, "sqrt", "log2"],
         "criterion": ["squared_error", "friedman_mse", "absolute_error"], "splitter": ["best", "random"]}
_GB_CRIT, _GB_LOSS = ["friedman_mse", "squared_error"], ["squared_error", "absolute_error", "huber", "quantile"]

ANN_GRID = {"batch_size": [16, 24, 32], "l2": [0, 0.0001, 0.001], "dropout": [0, 0.1, 0.2, 0.3, 0.4, 0.5],
            "neurons": list(range(200, 1000, 100)), "epochs": list(range(150, 850, 100)),
            "lr": [0.0005, 0.00075, 0.001, 0.0025, 0.005, 0.0075, 0.01, 0.02]}

GRIDS_FULL = {  # Table S1: 19 inputs; XGB/CAT/ADA ranges depend on the target
    "LGBM": {"boosting_type": ["gbdt", "rf"], "learning_rate": _LR_006_02, "subsample": _SS_FINE,
             "n_estimators": [50, 100, 200, 400], "max_depth": [5, 7, 9, 11, 13, -1],
             "reg_alpha": _REG, "reg_lambda": _REG},
    "XGB": {"learning_rate": {"power_density": [0.02, 0.025, 0.03, 0.035] + [round(0.04 + 0.001 * i, 3) for i in range(21)]
                              + [0.065, 0.07, 0.08, 0.09, 0.1], "pt_util": _LR_006_02},
            "subsample": {"power_density": _SS_FINE, "pt_util": [round(0.5 + 0.01 * i, 2) for i in range(21)]},
            "n_estimators": [50, 100, 200, 400], "max_depth": [5, 7, 9, 11, 13],
            "reg_alpha": _REG, "reg_lambda": _REG},
    "CAT": {"learning_rate": {"power_density": [round(0.002 + 0.001 * i, 3) for i in range(19)] + [0.03, 0.04, 0.05],
                              "pt_util": [round(0.11 + 0.01 * i, 2) for i in range(20)] + [0.35, 0.4, 0.45, 0.5]},
            "subsample": _SS_FINE, "n_estimators": [50, 100, 200, 400],
            "max_depth": {"power_density": [5, 7, 9, 11], "pt_util": [5, 7, 9, 11, 16]},
            "boosting_type": ["Plain"], "reg_lambda": _REG},
    "GB": {"learning_rate": _LR_006_02, "max_depth": [3, 5, 7, 9, 11, 16], "criterion": _GB_CRIT,
           "max_features": [1.0, "sqrt", "log2"], "loss": _GB_LOSS},
    "RF": {"criterion": ["squared_error", "absolute_error"], "max_features": [1.0, "sqrt", "log2"],
           "n_estimators": [10, 50, 100, 200, 400], "max_depth": [3, 5, 7, 9, 11, None]},
    "ET": _TREE, "DT": _TREE,
    "ADA": {"learning_rate": {"power_density": [round(0.01 + 0.001 * i, 3) for i in range(21)] + [0.04, 0.05],
                              "pt_util": [0.7, 0.8] + [round(0.82 + 0.02 * i, 2) for i in range(14)] + [1.1, 1.2, 1.3]},
            "n_estimators": [50, 100, 200, 400], "loss": ["linear", "square", "exponential"]},
    "ANN": ANN_GRID,
}
GRIDS_REDUCED = {  # Table S2: 13 inputs and PCA inputs, both targets
    "LGBM": {**GRIDS_FULL["LGBM"], "learning_rate": _LR_COARSE, "subsample": _SS_COARSE},
    "XGB": {"learning_rate": _LR_COARSE, "subsample": _SS_COARSE, "n_estimators": [50, 100, 200, 400],
            "max_depth": [5, 7, 9, 11, 13], "reg_alpha": _REG, "reg_lambda": _REG},
    "CAT": {"learning_rate": _LR_COARSE, "subsample": _SS_COARSE, "n_estimators": [50, 100, 200, 400],
            "max_depth": [5, 7, 9, 11], "boosting_type": ["Plain"], "reg_lambda": _REG},
    "GB": {**GRIDS_FULL["GB"], "learning_rate": _LR_COARSE},
    "RF": GRIDS_FULL["RF"], "ET": _TREE, "DT": _TREE,
    "ADA": {"learning_rate": _LR_COARSE, "n_estimators": [50, 100, 200, 400],
            "loss": ["linear", "square", "exponential"]},
    "ANN": ANN_GRID,
}

QUICK_GRIDS = {  # small grids for smoke tests (profile="quick")
    "LGBM": {"n_estimators": [100, 200], "learning_rate": [0.05, 0.1]},
    "XGB": {"n_estimators": [200], "learning_rate": [0.05, 0.1], "max_depth": [5]},
    "CAT": {"n_estimators": [200], "learning_rate": [0.05, 0.1], "max_depth": [5]},
    "GB": {"learning_rate": [0.05, 0.1], "max_depth": [3, 5]},
    "RF": {"n_estimators": [200], "max_features": ["sqrt", 1.0]},
    "ET": {"max_depth": [7, None]},
    "DT": {"max_depth": [5, 7]},
    "ADA": {"n_estimators": [100], "learning_rate": [0.1, 1.0]},
    "ANN": {"neurons": [300, 800], "lr": [0.001, 0.005], "epochs": [300], "batch_size": [16],
            "dropout": [0.1], "l2": [0.001]},
}

# ---------------------------------------------------------------- published settings (profile="paper")
# The setting the study selected for every target, input set and model.
# Input sets: "full" (19), "selected" (13), "pca2"/"pca3" (19 inputs -> StandardScaler -> PCA(k)).
# Sources: Table S3 (power_density, full), S4 (pt_util, full), S5 (power_density, selected),
# S6 (pt_util, selected), S7/S8 (power_density, PCA 2/3), S9/S10 (pt_util, PCA 2/3).
def _lgbm(lr, n, d, a, l, ss): return {"boosting_type": "gbdt", "learning_rate": lr, "n_estimators": n, "max_depth": d, "reg_alpha": a, "reg_lambda": l, "subsample": ss}
def _xgb(lr, n, d, ss, a, l): return {"learning_rate": lr, "n_estimators": n, "max_depth": d, "subsample": ss, "reg_alpha": a, "reg_lambda": l}
def _cat(lr, n, d, ss, l): return {"learning_rate": lr, "n_estimators": n, "max_depth": d, "subsample": ss, "reg_lambda": l}
def _gb(lr, crit, mf, loss, d): return {"learning_rate": lr, "criterion": crit, "max_features": mf, "loss": loss, "max_depth": d}
def _rf(crit, mf, n, d): return {"criterion": crit, "max_features": mf, "n_estimators": n, "max_depth": d}
def _tree(d, mf, crit, sp): return {"max_depth": d, "max_features": mf, "criterion": crit, "splitter": sp}
def _ada(lr, n, loss): return {"learning_rate": lr, "n_estimators": n, "loss": loss}
def _ann(neurons, dropout, l2, lr, epochs, batch): return {"neurons": neurons, "dropout": dropout, "l2": l2, "lr": lr, "epochs": epochs, "batch_size": batch}
def _both_trees(t): return {"ET": t, "DT": t}   # ET and DT shared one selected setting


SE, AE, FM = "squared_error", "absolute_error", "friedman_mse"
PAPER_SETTINGS = {
    ("power_density", "full"): {                                                     # Table S3
        "LGBM": _lgbm(0.17, 50, 5, 0.01, 0.001, 0.4), "XGB": _xgb(0.03, 100, 9, 0.43, 1e-4, 0),
        "CAT": _cat(0.03, 100, 7, 0.41, 0), "GB": _gb(0.11, FM, 1.0, AE, 3),
        "RF": _rf(AE, "sqrt", 10, None), **_both_trees(_tree(7, "sqrt", AE, "random")),
        "ADA": _ada(0.019, 50, "linear"), "ANN": _ann(300, 0.1, 0.001, 0.001, 650, 16)},
    ("pt_util", "full"): {                                                           # Table S4
        "LGBM": _lgbm(0.1, 100, 5, 0.01, 0.001, 0.4), "XGB": _xgb(0.2, 200, 5, 0.56, 1e-5, 0),
        "CAT": _cat(0.14, 400, 5, 0.52, 1e-4), "GB": _gb(0.09, SE, "sqrt", AE, 7),
        "RF": _rf(AE, "sqrt", 400, None), **_both_trees(_tree(7, 1.0, AE, "best")),
        "ADA": _ada(1.2, 100, "square"), "ANN": _ann(800, 0.1, 0.001, 0.005, 350, 16)},
    ("power_density", "selected"): {                                                 # Table S5
        "LGBM": _lgbm(0.15, 50, 5, 0.01, 0.001, 0.4), "XGB": _xgb(0.008, 400, 5, 0.4, 0.01, 0.01),
        "CAT": _cat(0.06, 50, 9, 0.65, 1e-4), "GB": _gb(0.06, FM, 1.0, AE, 3),
        "RF": _rf(AE, "sqrt", 400, 5), **_both_trees(_tree(11, "sqrt", AE, "random")),
        "ADA": _ada(0.002, 50, "linear"), "ANN": _ann(800, 0.0, 0.0001, 0.02, 350, 32)},
    ("pt_util", "selected"): {                                                       # Table S6
        "LGBM": _lgbm(0.1, 100, 5, 0.01, 0.001, 0.4), "XGB": _xgb(0.14, 200, 7, 0.4, 0, 1e-5),
        "CAT": _cat(0.16, 50, 5, 0.4, 1e-4), "GB": _gb(0.2, FM, "sqrt", SE, 3),
        "RF": _rf(SE, "sqrt", 10, None), **_both_trees(_tree(10, "sqrt", AE, "random")),
        "ADA": _ada(1.0, 400, "square"), "ANN": _ann(800, 0.4, 0.001, 0.0025, 150, 32)},
    ("power_density", "pca2"): {                                                     # Table S7
        "LGBM": _lgbm(0.008, 400, 5, 0, 0, 0.4), "XGB": _xgb(0.04, 100, 5, 0.4, 1e-4, 0.001),
        "CAT": _cat(0.04, 50, 9, 0.55, 0.01), "GB": _gb(0.02, FM, "sqrt", SE, 3),
        "RF": _rf(AE, "sqrt", 10, 7), **_both_trees(_tree(6, 1.0, AE, "random")),
        "ADA": _ada(0.008, 50, "square"), "ANN": _ann(700, 0.1, 0, 0.01, 750, 16)},
    ("power_density", "pca3"): {                                                     # Table S8
        "LGBM": _lgbm(0.04, 100, 5, 0.001, 0.01, 0.4), "XGB": _xgb(0.04, 100, 5, 0.4, 0.01, 0.01),
        "CAT": _cat(0.05, 50, 7, 0.4, 0.001), "GB": _gb(0.02, FM, "sqrt", SE, 3),
        "RF": _rf(AE, "sqrt", 400, 3), **_both_trees(_tree(6, "sqrt", SE, "random")),
        "ADA": _ada(0.004, 400, "exponential"), "ANN": _ann(800, 0.0, 0, 0.0075, 350, 32)},
    ("pt_util", "pca2"): {                                                           # Table S9
        "LGBM": _lgbm(0.18, 400, 5, 0.01, 0.001, 0.4), "XGB": _xgb(0.05, 50, 5, 0.45, 0.01, 0.001),
        "CAT": _cat(0.1, 50, 5, 0.65, 0.001), "GB": _gb(0.18, FM, 1.0, AE, 5),
        "RF": _rf(AE, 1.0, 400, 7), **_both_trees(_tree(9, 1.0, AE, "random")),
        "ADA": _ada(0.1, 100, "linear"), "ANN": _ann(700, 0.3, 0, 0.02, 150, 16)},
    ("pt_util", "pca3"): {                                                           # Table S10
        "LGBM": _lgbm(0.06, 200, 5, 0.01, 0, 0.4), "XGB": _xgb(0.04, 50, 5, 0.5, 1e-5, 1e-4),
        "CAT": _cat(0.06, 50, 7, 0.4, 0.001), "GB": _gb(0.12, FM, 1.0, AE, 5),
        "RF": _rf(AE, 1.0, 400, 5), **_both_trees(_tree(11, 1.0, FM, "random")),
        "ADA": _ada(0.16, 100, "linear"), "ANN": _ann(900, 0.2, 0.0001, 0.01, 650, 32)},
}
PAPER_CUSTOM_SET = "selected"   # published setting used for a custom feature list under profile="paper"

# ---------------------------------------------------------------- models used per stage (target pt_util)
GA_SURROGATE = {"target": "pt_util", "feature_set": "selected", "model": "ANN"}             # Section 6.2
SWEEP_MODELS = {"target": "pt_util",                                                         # Sections 6.1-6.4, 7
                "models": [(fs, m) for fs in ("full", "selected") for m in ("ANN", "CAT", "GB")]}
TREE_STRUCTURE_MODELS = {"target": "pt_util", "feature_set": "selected",                     # Section 6.5
                         "models": ["LGBM", "XGB", "RF"]}

# ---------------------------------------------------------------- ANN (PyTorch MLP, ann.py)
# input -> Dense(neurons, ReLU) -> Dropout -> Dense(neurons, ReLU) -> Dropout -> Dense(1); Adam, MSE,
# L2 on hidden weights, N(0, init_std) init, early stopping on a validation fraction of the fit rows.
ANN_TRAINING = {"patience": 20, "val_fraction": 0.2, "init_std": 0.05, "threads": 1}

# ---------------------------------------------------------------- interpretation (interpret.py)
INTERPRET = {
    "perm_repeats": 10,          # permutation importance for models without built-in importances
    "pdp_grid": 20,              # points per axis for 1-D/2-D partial dependence
    "pdp_percentiles": (0.0, 1.0),
    "top_k": 3,                  # models kept for PDP/SHAP views, ranked by CV R2
    "shap_background": 200,      # background rows for permutation SHAP
    "shap_max_evals": 500,       # permutation SHAP evaluations per row (at least 2 * n_features + 1)
    "kernel_shap_models": ["ANN", "ADA"],   # models explained with permutation SHAP on the pipeline
}

# ---------------------------------------------------------------- association rules (mining.py)
APRIORI = {"min_support": 0.03, "min_confidence": 0.2}     # 2-item rules {item} -> {good target}
APRIORI_LEVELS = {"pt_util": [0.2, 0.3, 0.4], "power_density": [900, 1000, 1100]}   # good: <= / >=
APRIORI_BINS = {"FR": [0.3, 0.6], "WC": [0.2, 0.4], "SC": [0.04, 0.045], "ST": [0]}  # right-closed edges
APRIORI_ITEMS = ["MT", "GDE", "solvent", "SM", "ST", "FR", "WC", "EW", "AL", "CL", "DT", "IC",
                 "CT", "AFR", "CFR", "BP", "AA", "SC"]
APRIORI_LABELS = {"GDE": {1: "GDE", 0: "CCM"}, "SM": {0: "mechanical", 1: "ultrasound"}}

# ---------------------------------------------------------------- maps (mining.py)
TSNE = {"init": "random", "learning_rate": 500, "max_iter": 10000, "method": "exact"}

# ---------------------------------------------------------------- GA & parameter sweeps (optimize.py)
# Values for every input that a search or sweep does not vary: the Table S16 defaults (the recipe of
# the final MEA) and the test protocol of Section 7.
REFERENCE_RECIPE = {
    "solvent": "IPA", "SM": 0, "SC": 0.045, "AL": 0.05, "CL": 0.1, "FR": 0.3, "WC": 0.27, "IC": 0.54,
    "BP": 0.2, "CT": 80, "AFR": 300, "CFR": 1500,
    "MT": 25, "GDE": 1, "ST": 0, "EW": 1100, "DT": 95, "AA": 6.25,
}
GA_SPACE = {  # Table S15: variable -> (low, high, precision); SM is rounded to 0/1
    "DC": (15, 80, 0.01), "FP": (-20, 120, 0.01), "SM": (0, 1, 0.01), "SC": (0, 0.105, 0.001),
    "AL": (0.05, 0.75, 0.01), "CL": (0.1, 0.75, 0.01), "FR": (0, 1, 0.01),
}
SOLVENT_GENE = (0, len(CANDIDATE_SOLVENTS), 0.01)   # optional "solvent" gene: index into CANDIDATE_SOLVENTS
GA = {"size_pop": 50, "max_iter": 32, "prob_mut": 0.001, "runs": 1, "n_best": 5}
GA_QUICK = {**GA, "size_pop": 40, "max_iter": 15}

SWEEPS = {  # Section 7 sweeps: variable -> (start, stop, step) with stop excluded, or explicit list
    "solvent": {"solvent": CANDIDATE_SOLVENTS},
    "DC_FP": {"DC": (15, 85, 5), "FP": (-20, 125, 5)},
    "WC_IC": {"WC": (0, 1, 0.05), "IC": (0, 4, 0.05)},
    "SM_SC": {"SM": [0, 1], "SC": (0, 0.11, 0.005)},
    "AL_CL": {"AL": (0.05, 0.8, 0.05), "CL": (0.05, 0.8, 0.05)},
    "FR": {"FR": (0, 1, 0.01)},
}
