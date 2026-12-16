# Surrogate Fidelity-Complexity trade-off Study

## Research Objective

This project investigates the use of additive and interaction-aware surrogate global surrogate models for explaining black-box machine learning models.

The main focus is on evaluating surrogate fidelity-complexity trade-off.

Research question: How do the fidelity and structural complexity of additive and interaction-aware surrogate models vary depending on the complexity of the teacher model and the data-generating mechanism?

## Project Status

1. Research design and methodological improvement;
2. Analysing first results.

## ADEMP: Simulation Study (Initial design)

#### **AIM**

- To assess the effect of the data-generating mechanism (DGM) on the fidelity and structural complexity of additive and interaction-aware surrogate models, while keeping the maximum tree depth of XGBoost fixed;
- To assess the effect of the maximum tree depth of XGBoost on the fidelity and structural complexity of additive and interaction-aware surrogate models, while keeping the DGM fixed;
- To compare the fidelity and structural complexity of additive and interaction-aware surrogate models, while keeping the DGM and the maximum tree depth of XGBoost fixed.

#### **DGM**

- Number of simulation replications, $n_{sim}$: 200;
- Random seed: 42;
- Sample size, $n_{obs}$: 5 000 observations;
- Number of predictors, $P$: 20. Four predictors contribute to the true regression function, while the remaining 16 predictors are non-informative. All predictors are mutually independent and follow the same uniform distribution on $(-1,1)$;
- Sample split: The data are divided into three subsets: 40% for teacher model training, 40% for surrogate model training, and 20% for the independent reference sample;
- Main-effect functions: for $X_j \sim U(-1,1)$, each function has two properties: $E[q_j(X_j)] = 0$ and $Var(q_j(X_j)) = 1$. Thus, all four main effects have the same variance but different functional forms:

  - sinusoidal form (smooth nonlinearity) — 

$$
q_1(x)=\sqrt{2}\sin(\pi x)
$$


  - quadratic form (curvature) — 

$$
q_2(x)=\frac{\sqrt{45}}{2}\left(x^2-\frac{1}{3}\right)
$$


  - linear form (linearity) — 

$$
q_3(x)=\sqrt{3}x
$$


  - cosine form (a different type of nonlinearity) — 

$$
q_4(x)=\sqrt{2}\cos(\pi x)
$$


- Overall additive component:

$$
m_A(X)=q_1(X_1)+q_2(X_2)+q_3(X_3)+q_4(X_4)
$$

- Interaction functions:

$$
h_{12}(X_1,X_2)=q_1(X_1)q_2(X_2)
$$

$$
h_{34}(X_3,X_4)=q_3(X_3)q_4(X_4)
$$

- True regression function with one interaction:

$$
m_{1,\rho}(X)=m_A(X)+\gamma_1(\rho)h_{12}(X_1,X_2),
$$

where 

$$
𝛾_1(𝜌)=\sqrt{\frac{4𝜌}{1 − 𝜌}}
$$  

is the interaction strength coefficient, and 𝜌 denotes the proportion of the variance of the regression function attributable to the interaction

- True regression function with two interactions:

$$
m_{2,\rho}(X)=m_A(X)+\gamma_2(\rho)h_{12}(X_1,X_2)+\gamma_2(\rho)h_{34}(X_3,X_4),
$$

where 

$$
𝛾_2(𝜌)=\sqrt{\frac{2𝜌}{1 − 𝜌}}
$$  

is the interaction strength coefficient
- The signal-to-noise ratio (SNR) is kept constant at 5. This ensures that the relative noise level remains constant, so that differences in the results are not driven by changes in the signal-to-noise ratio.

This results in 7 data-generating mechanisms:

1. Number of interactions: 0 / 1 / 2;
2. Interaction strength, defined as the proportion of the variance of the regression function attributable to interactions, $\rho$: 0% / 5% / 15% / 30%.

#### **Estimands**

1. **Fidelity** — a measure of approximation agreement between the surrogate and the teacher, assessed separately using three metrics: RMSE, MAE, and $R^2$. RMSE is the primary fidelity metric, while MAE and $R^2$ are supplementary metrics. The true population fidelity is unknown in advance;
2. **Complexity** — a measure of the structural complexity of the surrogate, calculated as the sum of basis functions and the number of interaction basis functions.

#### **Methods**

Three values of the maximum tree depth are considered to represent different levels of teacher model complexity: 1 / 2 / 4.

Two models are considered as surrogate models:

- **MARS-A** — a structurally purely additive model;
- **MARS-I** — an additive model that allows interactions.

#### **Performance Measures**

- **Empirical SD**;
- **Monte Carlo standard error (MCSE)**.

---

### Factorial Design Matrix

| Factor | Levels |
|---|---|
| Number of interactions | 0 / 1 / 2 |
| Interaction strength | 0% / 5% / 15% / 30% |
| Maximum tree depth | 1 / 2 / 4 |
| Surrogate model type | MARS-A / MARS-I |

- If `Number of interactions = 0`, `Interaction strength` must be equal to 0;
- If `Number of interactions = 1` or `2`, `Interaction strength` must be positive.

The restricted factorial design consists of:

$$
7\text{ DGM combinations}\times
3\text{ teacher model configurations}\times
2\text{ surrogate model configurations}
=42
$$

Thus, the restricted factorial design contains **42 experimental scenarios**.

## Project structure

- Основной скрипт `main.R`, где реализована симуляция;
- Скрипт `analysis_of_results.R` используется для расчета результатов симуляции;
- Папка `R scripts` содержит вспомогательные скрипты и процедуры;
- Папка `results` содержит результаты полученные после выполнения симуляции и его анализа.

Полная структура:
```text
Surrogate-Fidelity-Complexity-Tradeoff-Simulation-Study
|   .gitignore
|   .Rprofile
|   analysis_of_results.R
|   main.R
|   README.md
|   renv.lock
|   
+---data
|       ozone_2026.csv
|       
+---R scripts
|   |   data_tools.R
|   |   global_variables.R
|   |   metrics_tools.R
|   |   models_tools.R
|   |   plots_tools.R
|   |   
|   \---Test R scripts
|           data_tools_test.R
|           
+---renv
|   |   .gitignore
|   |   activate.R
|   |   settings.json
|   |
+---results
|   |   my_results_list.rds
|   |   
|   +---figures
|   |   \---2026.12.14
|   |           plot_depth_fidelity_complexity_tradeoff_4.png
|   |           plot_fidelity_complexity_tradeoff_depth_1.png
|   |           plot_fidelity_complexity_tradeoff_depth_2.png
|   |           
|   \---tables
       \---2026.12.16
           simulation_results.csv
```


## Reproducibility

The project uses R and `renv` to manage package dependencies. All package versions are pinned in `renv.lock`, so the environment can be restored exactly.

Open the project in RStudio (or start R in the project root) and restore the package library from the lockfile:

```r
# If renv is not installed yet:
install.packages("renv")

# Restore all packages to the versions recorded in renv.lock
renv::restore()
```

The entry point is `main.R`. It loads the helper scripts from `R scripts/` and produces the results.