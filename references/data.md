# Data

One table, `data/mea_records.csv`: 126 H2/air single-cell records from one laboratory, one row per MEA (preparation recipe + test conditions + I–V curve), 57 columns. Load it with `mea_opt.data.load()` (indexed by `id`) or `data.xy(target, feature_set)`. `data.load` maps source-style headers to the canonical names below (`data.SOURCE_COLUMNS`).

All MEAs use 60 wt % Pt/C (Johnson Matthey HiSPEC 9100), a Sigracet 29BC gas diffusion layer, Nafion membranes and ultrasonic spraying of the catalyst ink.

## Model inputs (19)

| column | meaning | unit | range |
|---|---|---|---|
| `MT` | membrane thickness | µm | 8–25 |
| `GDE` | preparation route: 1 = gas diffusion electrode, 0 = catalyst-coated membrane | – | 0/1 |
| `DC` | dielectric constant of the organic solvent | – | 17.1–78 |
| `FP` | flash point of the organic solvent | °C | −20–111.1 |
| `SM` | ink stirring: 0 = mechanical, 1 = ultrasound | – | 0/1 |
| `ST` | ink stirring temperature | °C | 0–30 |
| `FR` | ultrasonic spraying flow rate of the ink | mL min⁻¹ | 0.1–1.0 |
| `WC` | water content of the solvent (mass fraction) | – | 0.07–0.86 |
| `EW` | equivalent weight of the ionomer in the ink | g mol⁻¹ | 750, 1100 |
| `AL` | anode Pt loading | mg_Pt cm⁻² | 0.05–0.5 |
| `CL` | cathode Pt loading | mg_Pt cm⁻² | 0.1–0.65 |
| `DT` | drying temperature on the spraying platform | °C | 35–120 |
| `IC` | ionomer/catalyst mass ratio | – | 0.25–0.67, one record at 4 |
| `CT` | cell temperature | °C | 60–90 |
| `AFR` | anode H2 flow | sccm | 200, 300 |
| `CFR` | cathode air flow | sccm | 500–1500 |
| `BP` | backpressure | MPa | 0–0.2 |
| `AA` | active area | cm² | 6.25, 25 |
| `SC` | solid content of the ink (mass fraction) | – | 0.026–0.06 |

`CT`, `AFR`, `CFR` and `BP` are test conditions (`config.OPERATING`); the other 15 describe the preparation. `FR` is the ink flow rate of the ultrasonic sprayer; the gas flows are `AFR` and `CFR`.

Feature sets (`config.FEATURE_SETS`):
- `full`: all 19.
- `selected`: the 13 core inputs `DC FP SM FR WC AL CL IC CT AFR CFR SC BP`, chosen in the study from the feature ranking (`interpretation.md`). MT, GDE, ST, EW, DT and AA are left out.

## Targets

| column | meaning | unit | goal |
|---|---|---|---|
| `power_density` | power density at 0.6 V, read from the I–V curve | mW cm⁻² | maximize |
| `pt_util` | Pt utilization at 0.6 V: Pt needed per kW, `1000 (AL + CL) / power_density` | g_Pt kW⁻¹ | minimize |

`pt_util` is the reciprocal of the Pt-specific power. Range: 0.19–2.14 g_Pt kW⁻¹; `power_density` 140–1170 mW cm⁻².

## Other columns

| column | meaning | values | use |
|---|---|---|---|
| `id` | record number | 1–126 | index |
| `membrane_EW` | equivalent weight of the membrane ionomer (g mol⁻¹) | 1100 | kept for reference; not a model feature |
| `GDL` | gas diffusion layer | `29bc` | kept for reference; not a model feature |
| `catalyst_Pt_frac` | Pt mass fraction of the Pt/C catalyst | 0.6 | kept for reference; not a model feature |
| `RH` | relative humidity of the feed gases (%) | 80–100 | kept for reference; not a model feature |
| `power_density_class` | 1 = `power_density ≥ 1000` (24 records) | 0/1 | kept for reference; not a model feature |
| `pt_util_class` | 1 = `pt_util ≤ 0.25` (6 records) | 0/1 | kept for reference; not a model feature |
| `ocv` | open-circuit voltage (V) | 0.886–1.0 | kept for reference; not a model feature |
| `V_100` … `V_2800` | cell voltage (V) at 100–2800 mA cm⁻² in steps of 100 | | kept for reference; not a model feature |

- Blank `V_*` cells mean the curve was not recorded at that current density. All 126 records reach 1100 mA cm⁻², 41 reach 2800.
- `data.curves()` returns the curves in long form (`id`, `j`, `V`).
- The class columns use the thresholds of `config.CLASS_THRESHOLDS`, which also label the maps (`mining.embed`).

## Solvents

The solvent enters the models only through (`DC`, `FP`). `config.SOLVENTS` names each pair; `data.solvent_name(dc, fp)` looks it up and `data.nearest_solvent(dc, fp)` returns the closest named one.

| solvent | DC | FP (°C) | records |
|---|---|---|---|
| IPA | 18.3 | 12 | 51 |
| acetone | 20.7 | −20 | 41 |
| ethanol | 25.7 | 12 | 13 |
| butanol | 17.8 | 35 | 9 |
| butanol_dc17.1 | 17.1 | 35 | 5 |
| methanol | 32.6 | 12 | 2 |
| acetonitrile | 38.8 | 12.8 | 2 |
| ethylene_glycol | 41.2 | 111.1 | 2 |
| water | 78 | 100 | 1 |

## Labels used by the model-free views

- Maps (`mining.embed`): good = `power_density ≥ 1000` or `pt_util ≤ 0.25` (`config.CLASS_THRESHOLDS`).
- Association rules: three levels per target, `pt_util ≤ 0.2 / 0.3 / 0.4` and `power_density ≥ 900 / 1000 / 1100` (`config.APRIORI_LEVELS`).
