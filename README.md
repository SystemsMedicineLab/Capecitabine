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

## Computing Environment
All analyses were performed using R version 4.4.1 in RStudio and on a high-performance computing cluster running Linux 8.10. For parallel analyses, adjust the number of workers to match the available computing resources.

The main R packages and versions used are listed below.

| Package | Version |
| --- | --- |
| ggplot2 | 4.0.2 |
| lotri | 1.0.2 |
| tidyr | 1.3.2 |
| FME | 1.3.6.3 |
| dplyr | 1.1.4 |
| gridExtra | 2.3 |
| nlmixr2 | 5.0.0 |
| scales | 1.4.0 |
| rxode2 | 5.0.1 |
| ggh4x | 0.3.1 |
| future | 1.69.0 |
| future.apply | 1.20.1 |
| progressr | 0.18.0 |
| patchwork | 1.3.1 |

## Analysis workflow
1. **Simulation:** generate replicate datasets under different scenarios by varying K, dose, sample size, and observation duration.
2. **Model fitting:** fit the corrected model to the simulated datasets to obtain parameter estimates.
3. **Model evaluation:** use the fitting results to generate evaluation datasets.
4. **Figure generation:** use simulation outputs, summaries of fitting results, and evaluation datasets to generate the figures.

## How to run
Before running the scripts, install the required packages and update the working directory, file paths, and parallel-processing settings to match your computing environment.

### 1. Simulation
Run `Simulation` in the relevant subfolder of `1. Simulation`, with `simHelper1`, `simHelper2`, and `simHelper3`. Use the Hénin's model subfolder for simulations of the original model and the corrected model subfolder for simulations of the corrected model.

The reference settings are:
| Setting | Reference value |
| --- | --- |
| K | 0.102/week |
| Dose | 1,250 mg/m² twice daily (BID) |
| Sample size | 400 patients |
| Observation duration | 30/36 weeks |

Modify the relevant settings to generate datasets for each scenario. For each scenario, generate 10 replicate datasets using the following random seeds: `27, 38, 42, 55, 63, 79, 86, 99, 123, 456`

The additional sampling scripts are used as follows:
- **`Sampling`:** randomly sample 20 or 100 individuals from the 400-patient datasets.
- **`Sampling_duration`:** truncate the 30-week datasets to generate 24,18,12,6 weeks.

The simulated datasets are provided in the corresponding folders and used as inputs for model fitting.

### 2. Model fitting

Run `Fit` in `2. Fitting`, with `fitHelper`.

- **Input:** simulated datasets generated using Hénin's model.
- **Output:** fitting results.

The fitting results (RDS files) are provided in the corresponding folders and used as inputs for model evaluation.

### 3. Model evaluation

Run `Model evaluation` in `3. Evaluation`, with `evaHelper1`, `evaHelper2`, and `evaHelper3`.

- **Input:** fitting results from simulated datasets with 400 patients over 30 weeks.
- **Output:** evaluation datasets used for VPC and transition rate estimation.

## Figure generation

The figure folders contain the plotting scripts and their required supporting files. Where applicable, these files contain prepared summaries of simulation, fitting, or evaluation results and can be read directly without rerunning the preceding analyses.

| Figure | Data source or additional analysis |
| --- | --- |
| Figure 1 | Simulation outputs from Hénin’s model at K and 0.25K |
| Figure 2 | Simulation outputs from the corrected model at K and 0.25K |
| Figure 3 | RSE% distribution at different sample sizes (400, 100, 20) from fitting results |
| Figure 4 | RSE% distribution at different observation durations (36,3024,18,12,6 weeks) from fitting result |
| Figure 5 | Evaluation dataset from model evaluation |
| Figure 6 | Evaluation dataset from model evaluation |
| Figure 7 | Simulations using the corrected model with the combinations of K and dose specified in Table S2 of the manuscript |
| Figure S2 | Local sensitivity analysis |
| Figure S3 | IIV distribution at different sample sizes (400, 100, 20) from fitting results |
| Figure S4 | IIV distribution at different observation durations (36,30,24,18,12,6 weeks) from fitting results |
| Figure S5 | Simulate datasets at 12,500 mg/m² using Hénin’s model, conduct model fitting, and summarise RSE% distribution at different doses (1,250 mg/m² v 12,500 mg/m²) from fitting result |
