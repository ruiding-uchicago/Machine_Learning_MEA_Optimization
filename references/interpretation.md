# Interpretation and model-free mining

Code: `interpret.py` (model-based), `mining.py` (model-free). Settings: `config.INTERPRET`, `APRIORI*`, `TSNE`, `CLASS_THRESHOLDS`, `SWEEP_MODELS`, `TREE_STRUCTURE_MODELS`. Extra: `pip install -e '.[interpret]'` (SHAP).

## Feature importance and ranking

- `importance(tm, X, y)` returns two normalized columns per feature:
  - `builtin`: the model's `feature_importances_`, or permutation importance (10 repeats, MSE) for the ANN.
  - `shap`: mean |SHAP|. Tree models use TreeSHAP; the ANN and AdaBoost use permutation SHAP on the whole pipeline. Without SHAP installed this column is skipped with a warning.
- `rank_features(tuned, X, y)` combines all models and both methods:
  - weighted importance = normalized importance × CV R² of the model;
  - weighted rank = rank / CV R²;
  - models with CV R² ≤ 0 are left out.
  - It returns one row per feature (`importance`, `importance_std`, `rank`, `models`), most important first.
- `rank(target, feature_set)` (CLI `importance`) tunes the nine models with `regression.tune` and calls `rank_features`.

## Model views

The study read these views on the six `SWEEP_MODELS` (ANN, CatBoost, GB on 19 and 13 inputs, pt_util). `top_models(tuned, k=3)` shortlists models by CV R² for new data.

| view | call | output |
|---|---|---|
| SHAP values | `shap_values(tm, X)` | rows × features array; feed to `shap.summary_plot` / `dependence_plot` |
| partial dependence | `pdp(tm, X, "FR")` or `pdp(tm, X, ["WC", "IC"])` | tidy grid with `prediction` (up to 20 points per axis, the distinct values when fewer; full data range) |
| pairwise interactions | `interactions(tm, X)` | mean \|SHAP interaction\| per feature pair, strongest first (tree models; CatBoost via its native interaction values) |
| tree structure | `tree_structure(tm)`; CLI `trees` / `tree_structures()` for `TREE_STRUCTURE_MODELS` | per feature: times chosen as root split, trees using it, mean minimal depth (LGBM, XGB, sklearn trees and ensembles) |

Interacting process pairs for 2-D views: (WC, IC), (DC, FP), (SM, SC), (AL, CL). The root-split and minimal-depth table summarizes the trees in the manner of TBRFA/EIX analyses: an input that is often the root and splits shallow drives the trees.

## Association rules (`mining.association_rules`)

1. `transactions(target, level)` turns each record into items:
   - categorical inputs as `AL=0.05`, `GDE` / `CCM`, `mechanical` / `ultrasound`, and the solvent name;
   - binned FR (≤ 0.3, 0.3–0.6, > 0.6 mL min⁻¹), WC (≤ 0.2, 0.2–0.4, > 0.4), SC (≤ 0.04, 0.04–0.045, > 0.045) and ST (0 or > 0);
   - one target item, e.g. `pt_util<=0.2` or `not pt_util<=0.2`.
2. Frequent itemsets of length 2 with support ≥ 0.03 give rules `{item} → {good target}` with confidence ≥ 0.2, ranked by lift. Lift > 1 means the item is over-represented among good records.

Run every level in `config.APRIORI_LEVELS`; support shrinks and lift grows as the bar tightens, and `pt_util ≤ 0.2` holds 4 records. CLI: `python -m mea_opt rules --target pt_util --level 0.3`.

## Correlations and maps

- `correlations(method)`: Pearson / Spearman / Kendall matrix of the inputs and both targets.
- `embed("pca" | "tsne", dims=2 | 3)`: map of the standardized 19 inputs with `good_power_density` / `good_pt_util` labels. PCA returns `attrs["explained_variance_ratio"]` (the CLI writes it to stderr as JSON). t-SNE uses `config.TSNE` (exact method, learning rate 500, 10,000 iterations). The maps show where good records sit in input space and how far a candidate recipe lies from measured ones.

## Takeaways used downstream

**Feature ranking**
- Power density: backpressure BP ranks first, followed by the gas feeds AFR and CFR. Among the preparation inputs the spraying flow rate FR ranks first, and the cathode loading CL outranks the anode loading AL (the ORR is rate-determining).
- Pt utilization: FR rises to second place overall; the Pt loadings AL and CL follow it as the most decisive preparation inputs.
- MT, GDE, ST, EW, DT and AA contribute little in this table; the remaining 13 inputs form the `selected` set, and the importance distribution is the same before and after the selection.
- SHAP agrees with practice for power density (higher BP, gas feeds and CL help) and shows, in all 18 Pt-utilization models, that excess anode loading harms Pt utilization.

**Process conditions for low Pt utilization**
- I/C and water content: a local minimum near I/C ≈ 0.5 and WC ≈ 30 %; the follow-up experiments settled on I/C 0.54 and WC 27 %.
- Solvent: DC ≈ 20 and FP ≈ 10 °C are most suitable, i.e. isopropanol (IPA, 18.3 / 12 °C). IPA gave the best ink dispersion (DLS) and the highest power density among the tested solvents.
- Stirring and solid content: mechanical stirring and SC ≈ 4.5 %. Solid content above 6 % hinders uniform spraying, and ultrasonic dispersion degrades the ink.
- Loadings: lower AL and CL lower Pt utilization in every model.
- Flow rate: the most important synthesis parameter. In the LightGBM, XGBoost and RF trees FR is chosen as the root most often and interacts with other inputs; PDP and SHAP show lower FR lowering Pt utilization.
- MT, GDE, ST, DT, AA, EW: small effects; ST 0 °C and DT 95 °C follow simple monotonic trends, and all optimization experiments used GDE with Nafion 211 (MT 25 µm) and EW 1100.

**Association rules**
- AL = 0.05, BP = 0.2 and CT = 80 are the most frequent high-lift items for low Pt utilization.
- CFR = 1500, AFR = 300, IPA, 4 % < SC ≤ 4.5 %, 20 % < WC ≤ 40 %, mechanical stirring, GDE and IC = 0.54 also carry high lift, matching the model views.
- FR between 0.1 and 0.3 mL min⁻¹ has high lift for both high power density and low Pt utilization, and its lift grows as the bar tightens.
