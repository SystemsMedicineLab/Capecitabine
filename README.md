# Capecitabine
Ordinal model of capecitabine

## Overview
This repository contains the R code and supportive files for the analyses associated with the manuscript entitled "Finding the Minimum Requirement for a Capecitabine Hand-foot Syndrome Trial through Ordinal Modelling". It includes simulation, model fitting, model evaluation, and code for generating all main and supplementary materials (Figure 1-5, Figure S2-S5 and Table S1).

## Analysis workflow
The analyses follow three main steps:
  1. Simulation: generate simulated datasets with varying sample sizes and observation durations for model fitting.
  2. Model fitting: fit the model to the simulated datasets and save fitting results (RDS files).
  3. Model evaluation: generate visual predictive check and transition rate plot using fitting results to evaluate model.

The figure scripts use separate summary files prepared by further summarising the fitting results. Each figure folder includes a summary file that can be read directly by the figure scripts, without running simulation or model fitting process.
