# Surrogate Fidelity Study

## Research Objective

This project investigates the use of interpretable global surrogate models for explaining black-box machine learning models.

The main focus is on evaluating surrogate fidelity.

## Reproducibility

The project uses R and `renv` to manage package dependencies.

## Project Status

Research design and methodological preparation.

## Simulation Study (draft)

**Fidelity–Complexity Trade-offs of Additive and Interaction-Aware Global Surrogates for XGBoost: A Simulation Study**

#### ADEMP

1. Aim:
    - **To investigate how the data-generating mechanism and the complexity of the fitted XGBoost teacher model affect the fidelity–complexity trade-off of additive and interaction-aware global surrogate models.**

2. Data Generating Mechanisms: Resampling is not suitable because I simply need to know the true data structure. In the experiment, the following factors must be varied independently:
    1. structure of the true mechanism: additive; and for additive with one interaction, interaction strength (None / weak / moderate / strong).
    2. teacher model complexity (maximum tree depth; other XGBoost parameters must be fixed):
        1. depth 1 restricts trees to one-dimensional splits;
        2. depth 2 allows more complex joint splits;
        3. depth 4 allows even more complex structures.
    3. surrogate model structure (additive, interaction-aware).
    - Based on this, several scenarios can be formulated:

| No. | Structure of the true mechanism | Interaction strength (**specified as the share of the function variance explained by interaction**) | Maximum tree depth of teacher model (XGBoost) | Surrogate model structure | Why |
| --- | ------------------------------ | ------------------------------------------------------------------------------------------------------ | -------------------------------------------- | ------------------------- | --- |
| 1   | additive                       | None                                                                                                   | 1                                            | additive                  | interesting to see whether the models will complicate the structures |
| 2   | additive                       | None                                                                                                   | 1                                            | interaction-aware         |  |
| 3   | additive                       | None                                                                                                   | 2                                            | additive                  |  |
| 4   | additive                       | None                                                                                                   | 2                                            | interaction-aware         |  |
| 5   | additive                       | None                                                                                                   | 4                                            | additive                  |  |
| 6   | additive                       | None                                                                                                   | 4                                            | interaction-aware         |  |
| 7   | additive with one interaction  | weak                                                                                                   | 1                                            | additive                  |  |
| 8   | additive with one interaction  | weak                                                                                                   | 1                                            | interaction-aware         |  |
| 9   | additive with one interaction  | weak                                                                                                   | 2                                            | additive                  |  |
| 10  | additive with one interaction  | weak                                                                                                   | 2                                            | interaction-aware         |  |
| 11  | additive with one interaction  | weak                                                                                                   | 4                                            | additive                  |  |
| 12  | additive with one interaction  | weak                                                                                                   | 4                                            | interaction-aware         |  |
| 13  | additive with one interaction  | moderate                                                                                               | 1                                            | additive                  |  |
| 14  | additive with one interaction  | moderate                                                                                               | 1                                            | interaction-aware         |  |
| 15  | additive with one interaction  | moderate                                                                                               | 2                                            | additive                  |  |
| 16  | additive with one interaction  | moderate                                                                                               | 2                                            | interaction-aware         |  |
| 17  | additive with one interaction  | moderate                                                                                               | 4                                            | additive                  |  |
| 18  | additive with one interaction  | moderate                                                                                               | 4                                            | interaction-aware         |  |
| 19  | additive with one interaction  | strong                                                                                                 | 1                                            | additive                  |  |
| 20  | additive with one interaction  | strong                                                                                                 | 1                                            | interaction-aware         |  |
| 21  | additive with one interaction  | strong                                                                                                 | 2                                            | additive                  |  |
| 22  | additive with one interaction  | strong                                                                                                 | 2                                            | interaction-aware         |  |
| 23  | additive with one interaction  | strong                                                                                                 | 4                                            | additive                  |  |
| 24  | additive with one interaction  | strong                                                                                                 | 4                                            | interaction-aware         |  |
| 25  | additive with two interactions | weak                                                                                                   | 1                                            | additive                  | since there are two interactions here, their strength will be the same; this is simpler |
| 26  | additive with two interactions | weak                                                                                                   | 1                                            | interaction-aware         |  |
| 27  | additive with two interactions | weak                                                                                                   | 2                                            | additive                  |  |
| 28  | additive with two interactions | weak                                                                                                   | 2                                            | interaction-aware         |  |
| 29  | additive with two interactions | weak                                                                                                   | 4                                            | additive                  |  |
| 30  | additive with two interactions | weak                                                                                                   | 4                                            | interaction-aware         |  |
| 31  | additive with two interactions | moderate                                                                                               | 1                                            | additive                  |  |
| 32  | additive with two interactions | moderate                                                                                               | 1                                            | interaction-aware         |  |
| 33  | additive with two interactions | moderate                                                                                               | 2                                            | additive                  |  |
| 34  | additive with two interactions | moderate                                                                                               | 2                                            | interaction-aware         |  |
| 35  | additive with two interactions | moderate                                                                                               | 4                                            | additive                  |  |
| 36  | additive with two interactions | moderate                                                                                               | 4                                            | interaction-aware         |  |
| 37  | additive with two interactions | strong                                                                                                 | 1                                            | additive                  |  |
| 38  | additive with two interactions | strong                                                                                                 | 1                                            | interaction-aware         |  |
| 39  | additive with two interactions | strong                                                                                                 | 2                                            | additive                  |  |
| 40  | additive with two interactions | strong                                                                                                 | 2                                            | interaction-aware         |  |
| 41  | additive with two interactions | strong                                                                                                 | 4                                            | additive                  |  |
| 42  | additive with two interactions | strong                                                                                                 | 4                                            | interaction-aware         |  |

   - Since there are two interactions here, their strength will be the same. Interaction strength is specified as the share of the function variance explained by interaction:
      - Number of predictors: 20.
          - 4 involved in the true function
          - 16 uninformative
          - all independent \(X_j\overset{iid}{\sim}U(-1,1), \qquad j=1,\ldots,20.\)
      - Sample size: 5000 (after the pilot run, change or keep)
      - Sample split scheme: 40% / 40% / 20% (after the pilot run, change or keep)
      - Number of simulations
      - **main effects** \(f_j\):
          - \(\begin{aligned} q_1(x)&=\sqrt{2}\sin(\pi x) — \text{sinusoidal form (smooth nonlinearity)},\\ q_2(x)&=\frac{\sqrt{45}}{2}\left(x^2-\frac13\right) — \text{quadratic (curvature)},\\ q_3(x)&=\sqrt{3}x — \text{linear (linearity)},\\ q_4(x)&=\sqrt{2}\cos(\pi x) — \text{cosine (another form of nonlinearity)}. \end{aligned}\)
          - For \(X_j\sim U(-1,1)\), each of them has two properties: \(E[q_j(X_j)]=0, \qquad \operatorname{Var}(q_j(X_j))=1.\) That is, all four main effects have equal variance but different mathematical form.
      - common additive part for all seven functions:
          - \(\boxed{ m_A(X)=q_1(X_1)+q_2(X_2)+q_3(X_3)+q_4(X_4) }\)
          - Since the functions are centered and the predictors are independent: \(\operatorname{Var}(m_A(X))=1+1+1+1=4.\)
      - **interaction functions** \(h_{jk}\)
          - \(\boxed{ h_{12}(X_1,X_2)=q_1(X_1)q_2(X_2) }\)
          - \(\boxed{ h_{34}(X_3,X_4)=q_3(X_3)q_4(X_4) }\)
          - two interactions are non-overlapping products of main effects—a genuine two-dimensional dependence
          - \(E[h_{12}(X_1,X_2)]=0, \qquad \operatorname{Var}(h_{12}(X_1,X_2))=1.\) Similarly for \(h_{34}\).
          - because the interaction functions are independent and centered, they are orthogonal to the main effects—we can determine the share of variance explained by interactions without ambiguous allocation of total variance between main effects and interactions.
      - Mathematical functions.
          1. additive: \(m_0(X)=m_A(X)\)
          2. additive with one interaction weak (5% of variance explained by interaction—hence weak interaction strength): \(m_{1,5\%}(X) = m_A(X)+\gamma_1(5\%)h_{12}(X_1,X_2)\)
          3. additive with one interaction moderate (15%): \(m_{1,15\%}(X) = m_A(X)+\gamma_1(15\%)h_{12}(X_1,X_2)\)
          4. additive with one interaction strong (30%): \(m_{1,30\%}(X) = m_A(X)+\gamma_1(30\%)h_{12}(X_1,X_2)\)
          5. additive with two interactions weak (5% in total): \(\begin{aligned} m_{2,\rho}(X)=m_A(X) &+\gamma_2(\rho)h_{12}(X_1,X_2) +\gamma_2(\rho)h_{34}(X_3,X_4) \end{aligned}\)
          6. additive with two interactions moderate (15% in total): \(\begin{aligned} m_{2,\rho}(X)=m_A(X) &+\gamma_2(\rho)h_{12}(X_1,X_2) +\gamma_2(\rho)h_{34}(X_3,X_4) \end{aligned}\)
          7. additive with two interactions strong (30% in total): \(\begin{aligned} m_{2,\rho}(X)=m_A(X) &+\gamma_2(\rho)h_{12}(X_1,X_2) +\gamma_2(\rho)h_{34}(X_3,X_4) \end{aligned}\)
      - **SNR remains constant across all seven DGM scenarios**, and the noise variance changes proportionally to the variance of the regression function.
          - so that in all scenarios the data have equal statistical complexity for the models.
          - Preliminary value SNR=5 (in all scenarios the signal is five times stronger than the noise in variance).
          - \(\epsilon\sim N(0,\sigma^2), \qquad \sigma^2=\frac{\operatorname{Var}(m(X))}{5}.\)

3. Estimands: 
   - fidelity = **MSE/RMSE/MAE** between Teacher and Surrogate predictions. What will the true fidelity be? This value must be obtained computationally. This requires a very large sample.
   - First of all, it is necessary to learn how to generate the sample I need. Which samples should be generated?
   - Is the true fidelity value different for each scenario?

   - Main complexity measure: \(C_{\mathrm{struct}}= N_{\mathrm{main}}+N_{\mathrm{interaction}},\) where \(N_{\mathrm{main}}\) is the number of active main effects and \(N_{\mathrm{interaction}}\) is the number of active interactions.
   - Now the true value of complexity must be measured. One can try to compare it with the true data-generating function. Or estimate it from Monte Carlo replications. The second option is preferable because it corresponds to the research interest.

4. Methods — not just methods but the entire process:
    1. structure of the true mechanism: additive; and for additive with one interaction, interaction strength (None / weak / moderate / strong).
    2. teacher model complexity (maximum tree depth; other XGBoost parameters must be fixed) (1/2/4)
    3. surrogate model structure (Method). (**MARS-A** and **MARS-I**) (using splineGEL would be a very heavy computational task)

5. Performance measures: convergence, bias, coverage, empirical SE, model-based SE, Monte Carlo SE