# Surrogate Fidelity Study

## Research Objective

This project investigates the use of interpretable global surrogate models for explaining black-box machine learning models.

The main focus is on evaluating surrogate fidelity.

## Reproducibility

The project uses R and `renv` to manage package dependencies.

## Project Status

Research design and methodological preparation.

## Simulation Study (draft)

ADEMP 
- Aim: to see how surrogates can approximate black boxes 
  - If I want to study how surrogates approximate the teacher depending on its complexity, then I need to vary the complexity of the teacher
  - If I want to study the interaction effect, then I need to choose models of different structure that allow for additive with interactions.
  - If I want to study the additive effect, then I need to choose models of different structure that allow for additive only. 
- Data Generating Mechanisms: Two main scenarios: 
  1. Additive base function + XGBoost 
  2. Additive with interactions + XGBoost can be more, depending on the XGBoost settings (teacher model complexity - depth and number of trees)) 
- Estimands: fidelity = MSE/RMSE/MAE between Teacher and Surrogate predictions. 
- Methods: 
  1. Additive surrogate (e.g., GAM, spline-GAM, NAM). 
  2. interaction-aware surrogate: (e.g., MARS, COSSO) 
  3. non-additive surrogate: (e.g., GP, Random Forest, BART). 
- Performance measures: convergence, bias, Coverage, empirical SE, model based SE, monte carlo SE, runtime
