# Digital Nomad City Clustering

Unsupervised Machine Learning · R · Web Scraping · K-Means Clustering


A data-driven analysis that clusters global cities to identify the best destinations for digital nomads based on purchasing power, safety, health, cost of living, and pollution indexes. Data is live scraped from Numbeo and processed through a full ML pipeline
The goal is to answer a practical question: Which cities offer the best quality of life for location-independent workers?
Rather than relying on subjective rankings, this project scrapes standardized index data from Numbeo, applies K-Means clustering with rigorous model selection, and produces labeled city groups with interpretable profiles. A final world map visualization shows the geographic distribution of each cluster.

Pipeline:
 Numbeo (live) → Web Scraping → EDA & Correlation → Preprocessing
→ Optimal k Selection (Elbow + Ward) → K-Means Clustering
→ Scenario Comparison → Final Profiling → World Map

Dataset:
Source: Numbeo Quality of Life Rankings 2025 — scraped live via. Uses standardized, scale-normalized index values (0–100+), enabling cross-country comparison without currency conversion issues

variables and descriptions:
Purchasing_Power: Relative buying power vs. a base city
Safety: Perceived crime safety index
Health: Perceived healthcare quality
Living_Cost: Cost of consumer goods and services
Pollution: Perceived air/water quality
**Variables are crowdsourced, weighted, and normalized by Numbeo


Three scenarios were tested by adding one variable to the base model (purchasing power, safety, health, cost of living):
Scenario 1 added traffic time. Rejected — nearly every large city scores similarly, low differentiating power.
Scenario 2 added pollution index. Selected — correlates meaningfully with a city's development level and produces stable clusters
Scenario 3 added climate index. Rejected — climate is personal preference data with low correlation to other variables. Would penalize otherwise livable cities purely for geography.
Final model uses Scenario 2 with k=3.

Cluster results
Elite Eco Havens:  highest purchasing power, lowest pollution. Primarily Western European cities (Netherlands, Sweden, Germany). Best for high-income nomads prioritizing infrastructure and clean environment.
Safe and Balanced Hubs: moderate purchasing power, low living cost, low pollution, above-average safety. Best value-for-money cluster. Highest ROI for the average nomad.
Stressed Metropolises:  mix of high-stress megacities (Istanbul, Karachi) and underdeveloped cities. High pollution, lower safety. Not recommended for nomad life.

How to run: 
install.packages(c("rvest", "ggplot2", "corrplot", "factoextra",
                   "gridExtra", "maps", "ggrepel", "dplyr"))

source("NNomad-project.R")

Note: the script scrapes live data from Numbeo. Results may differ slightly if rankings have been updated since this analysis.
Note: All project workflow can be analyze through comment lines in the code files
