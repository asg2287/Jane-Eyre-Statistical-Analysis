# Character Clustering Methods and Multi-Dimensional Statistical Analysis of Chralotte Brontë’s *Jane Eyre*

This repository hosts the complete computational pipeline engineered in R for the structural, directional, and compositional analysis of character architecture in Chralotte Brontë’s *Jane Eyre*. 

---

## Analytical Pipeline

The codebase is split into sequential processing modules:

1. **Unsupervised Landscape Stratification:** 
   * `01_JE_clustering_part1.R` & `01_JE_clustering_part2.R` – Handles string-scrubbing, narrative noise reduction, and runs a 3-center $K$-means routine.
   * `02_JE_subclustering.R` – Implements micro-node character subclustering.
   * `03_JE_tests.R` & `03_JE_tests_image.R` – Evaluates baseline dataset distributions, including Pareto power-law validation.

2. **Longitudinal Vector Spaces & Character Joints:** 
   * `04_JE_jp:jd_csv.R` – Tracks spatial segregation, co-presence data, and Spearman rank couplings across chapter blocks.
   * `04_JE_jp:jd_figure.R` – Generates the corresponding structural vector visualizations and spatial friction metrics.

3. **Stochastic & Distance Trajectories:** 
   * `05_JE_rhythms.R` – Models narrative rhythm dynamics and character absence spells.
   * `06_JE_mahalanobis.R` & `06_JE_intensification.R` & `06_JE_intensification_withoutJane.R` – Compute localized squared Mahalanobis distances ($D^2$) to identify global anomaly scores and plot-disruptor profiles across full and restricted baselines.

4. **Calculus & Compositional Foundations:** 
   * `07_JE%_MDA.R` – Executes supervised Multiple Discriminant Analysis for migration probabilities across character tiers.
   * `07_JE_%.R` & `07_JE_markov.R` & `07_JE%_mahalanobis_z_scores.R` – Integrates compositional metrics with multivariate distance testing.
   * `07_JE%_riemann.R` & `08_JE_Riemann.R` – Calculate dynamic character mass and continuous narrative presence via Riemann geometric integrations.

---

## 🛠️ Environment & Dependencies

The pipeline was built and compiled using R (version 4.6.0). To replicate the models and compile the vector visualizations, ensure you have the following packages installed:

```r
install.packages(c("tidyverse", "compositions", "survival", "MASS", 
                   "cluster", "ggplJE2", "ggrepel", "scales", "readxl"))
