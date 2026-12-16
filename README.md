# Capecitabine
Ordinal model of capecitabine

## Project Overview
Capecitabine is the most frequently used oral chemotherapeutic drug. Its absorption is variable and difficult to predict. This results in large variability in systemic exposure, spanning 4-orders of magnitude. The resultant severe hand-foot syndrome (HFS) requires dose reduction or treatment interruption. We aim to quantify the relationship between capecitabine dosing and adverse drug reactions, and evaluate the minimum sample size and observation duration for parameter fitting. 

## Repository Overview
This repository contains the R code and supportive files for the analyses associated with the manuscript entitled "Finding the Minimum Requirement for a Capecitabine Hand-foot Syndrome Trial through Ordinal Modelling". It includes simulation, model fitting, model evaluation, and code for generating all main and supplementary materials (Figure 1-7, Figure S2-S5).

## Repository contents
The repository is organised into folders for simulation, model fitting, model evaluation, and individual figures.

| Folder | Main script(s) | Supporting scripts/files | Purpose |
| --- | --- | --- | --- |
| `1. Simulation/Hénin’s model` | `Simulation`, `Sampling`, `Sampling_duration` | `simHelper1`, `simHelper2`, `simHelper3` | Generate datasets using Hénin’s model; use `Sampling` to create datasets with smaller sample sizes and `Sampling_duration` to create datasets with shorter observation durations |
| `1. Simulation/Corrected model` | `Simulation` | `simHelper1`, `simHelper2`, `simHelper3` | Generate datasets using the corrected model |
| `2. Fitting` | `Fit` | `fitHelper` | Fit the corrected model to the simulated datasets |
| `3. Evaluation` | `Model evaluation` | `evaHelper1`, `evaHelper2`, `evaHelper3` | Generate evaluation datasets using the fitting results |
| `Figure1` | `Figure1` | `K.csv`, `0.25K.csv` | Compare the grade 2 HFS probability time course between the two scenarios (K v 25% K) for the original model |
| `Figure2` | `figure2` | `K.csv`, `0.25K.csv` | Compare the grade 2 HFS probability time course between the two scenarios (K v 25% K) for the corrected model |
| `Figure3` | `figure3` | `parameter_RSE_sample.csv` | Evaluate the relative standard error (RSE%) distribution at different sample size |
| `Figure4` | `figure4` | `parameter_RSE_duration.csv | Evaluate the relative standard error (RSE%) distribution at different observation duration |
| `Figure5` | `figure5` | `data_400.csv`, `output_all.csv` | Generate visual predictive check (VPC) to qualify the corrected model |
| `Figure6` | `figure6` | `data_400.csv`, `output_all.csv` | Generate transition rate to evaluate the model's ability to predict grade transitions |
| `Figure7` | `figure7` | `Normal.csv`, `IM1.5.csv`, `IM1.csv`, `Poor.csv` | Explore the model application on _DPYD_ variant-guided dose reduction |
| `FigureS2` | `FigureS2` | `FigureS2_helper` | Conduct local sensitivity analysis |
| `FigureS3` | `FigureS3` | `parameter_eta_size.csv` | Evaluate the inter-individual variability (IIV) for K and logit at different sample size |
| `FigureS4` | `FigureS4` | `parameter_eta_duration.csv` | Evaluate the inter-individual variability (IIV) for K and logit at different observation duration |
| `FigureS5` | `FigureS5` | `parameter_RSE_12500mg.csv` | Explore how dose affects parameter estimation |

The supporting files in all figure folders were prepared by summarising the results from `1. Simulation/Corrected model`, `2. Fitting`, and `3. Evaluation` folders.

## Analysis workflow
The analyses follow three main steps:
  1. Simulation: generate simulated datasets with varying sample sizes and observation durations for model fitting.
  2. Model fitting: fit the model to the simulated datasets and save fitting results (RDS files).
  3. Model evaluation: generate visual predictive check and transition rate plot using fitting results to evaluate model.

The code for Figures 1–7 and Figures S2–S5 uses the outputs from these steps.
