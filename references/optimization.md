# Model-guided recipe optimization

Code: `optimize.py`. Settings: `config.GA_SURROGATE`, `SWEEP_MODELS`, `REFERENCE_RECIPE`, `GA_SPACE`, `SOLVENT_GENE`, `GA`, `GA_QUICK`, `SWEEPS`, `CANDIDATE_SOLVENTS`.

The workflow of the study:
1. Fit a surrogate.
2. Search the process inputs with a GA.
3. Refine with 1-D/2-D sweeps around the GA result, on several models.
4. Confirm by experiment.

The target is Pt utilization (minimize); power density (maximize) works the same way.

## Surrogate

```python
from mea_opt import regression, optimize
sur = regression.fit()                       # config.GA_SURROGATE: ANN, pt_util, 13 inputs, paper setting
sur = regression.fit("pt_util", "full", "CAT")   # any target / input set / model
sur.cv, sur.params                           # per-fold CV metrics and setting of the refit model
```

- `regression.fit(target, feature_set, name, profile)` tunes by 5-fold CV on all records and refits on all of them. It returns a `TunedModel` with `.predict(df)`, `.cv`, `.params` and `.save/.load`.
- CLI: `python -m mea_opt fit --out sur.pkl` (defaults from `GA_SURROGATE`); `--target`, `--features`, `--model` change it.
- Tree models give step-like responses and the ANN smooth ones, so the sweeps run on several model families (`SWEEP_MODELS`).

## Candidate rows

`optimize.candidates(rows)` builds full 19-input rows:
- It starts from `REFERENCE_RECIPE` and overrides the varied inputs.
- Reference recipe (SI Table S16 defaults): IPA, mechanical stirring, SC 0.045, AL 0.05, CL 0.1 mg cm⁻², FR 0.3 mL min⁻¹, WC 0.27, I/C 0.54.
- Test protocol: BP 0.2 MPa, CT 80 °C, AFR 300 sccm, CFR 1500 sccm.
- 19-input models also get MT 25 µm, GDE, ST 0, EW 1100, DT 95 °C and AA 6.25 cm².
- A `solvent` name sets (DC, FP) from `config.SOLVENTS`; explicit DC/FP values override it.

## Genetic algorithm (`optimize.ga`)

- scikit-opt GA in vectorized mode over `GA_SPACE`, the 7-parameter space of SI Table S15:

  | gene | range |
  |---|---|
  | DC | 15–80 |
  | FP | −20–120 °C |
  | SM | 0–1 (rounded to 0/1) |
  | SC | 0–0.105 |
  | AL | 0.05–0.75 mg cm⁻² |
  | CL | 0.1–0.75 mg cm⁻² |
  | FR | 0–1 mL min⁻¹ |

- Genes take steps of 0.01 (SC 0.001). WC, I/C and the test protocol stay at the reference values.
- Settings: `GA` uses population 50 for 32 generations (the study's run); `GA_QUICK` uses 40 for 15.
- `ga(sur, profile, space, base, n)` pools generation bests and final populations, de-duplicates them and returns the n best recipes with `pred_<target>` and `nearest_solvent`.
- Named solvents as one gene in place of DC and FP: `space={"solvent": config.SOLVENT_GENE, **{k: v for k, v in config.GA_SPACE.items() if k not in ("DC", "FP")}}`. More inputs: add entries such as `"WC": (0.1, 0.5, 0.01)`.
- CLI: `python -m mea_opt optimize --model sur.pkl --n 5`; without `--model` it fits `GA_SURROGATE` first.

## Parameter sweeps (`optimize.sweep`)

`sweep(sur, "WC_IC")` or `sweep(sur, {"FR": (0.05, 1.01, 0.05)})` predicts over a full grid. Inputs that are not swept keep the reference values. `sweep_models(fitted, name)` stacks the sweeps of several surrogates (`regression.fit_many`). Named sweeps (`config.SWEEPS`, the grids of Section 7):

| name | grid |
|---|---|
| `solvent` | the candidate solvents |
| `DC_FP` | DC 15–80 × FP −20–120 (step 5), continuous solvent space |
| `WC_IC` | WC 0–0.95 × I/C 0–3.95 (step 0.05) |
| `SM_SC` | SM {0, 1} × SC 0–0.105 (step 0.005) |
| `AL_CL` | AL × CL 0.05–0.75 (step 0.05) |
| `FR` | FR 0–0.99 (step 0.01) |

CLI: `python -m mea_opt sweep --name WC_IC` runs the sweep on the six `SWEEP_MODELS` and adds a `model` column; `--model sur.pkl` sweeps one saved surrogate; `--vars FR=0.1:1.01:0.1 solvent=IPA,acetone` defines a custom grid.

## Reading the results

- Directions shared by the six sweep models, by PDP/SHAP and by association-rule lift are the ones the study acted on (`interpretation.md`).
- Pt utilization falls with AL and CL in every model because `pt_util ∝ (AL + CL)`; the study set the loading from experiments, pairing it with power density.
- The models favour slow spraying; the study compared FR 0.1 / 0.3 / 0.8 / 1 mL min⁻¹ in the cell and took 0.3.

## Takeaways used downstream

- The GA on the 13-input ANN (32 generations) gave a first 7-parameter recipe. PDP/SHAP of the six models placed the solvent at DC ≈ 20 and FP ≈ 10 °C, partly matching the GA, and supported its mechanical stirring and SC ≈ 4.5 %.
- In the sweeps all six models ranked IPA first among the candidate solvents, preferred mechanical stirring and SC ≈ 4 %, and predicted lower Pt utilization at lower AL, CL and FR.
- Loading: AL 0.1 / CL 0.2 mg cm⁻² gave higher power density but worse Pt utilization; AL 0.04 / CL 0.08 lost much of the performance; AL 0.05 / CL 0.1 was the best practical choice.
- Flow rate: at 0.8–1 mL min⁻¹ the ink fills the GDL cracks and traps Pt/C; at 0.1 mL min⁻¹ droplets dry before landing and the catalyst layer is rough; 0.3 mL min⁻¹ gives a flat layer.
- Final recipe (`REFERENCE_RECIPE`): IPA, WC 27 %, I/C 0.54, mechanical stirring, SC 4.5 %, AL 0.05 / CL 0.1 mg_Pt cm⁻², FR 0.3 mL min⁻¹, GDE with Nafion 211, tested at BP 0.2 MPa, 80 °C, H2 300 / air 1500 sccm. It gave 0.147 g_Pt kW⁻¹ and 1.02 W cm⁻² at 0.6 V at 0.15 mg_Pt cm⁻² total loading.
