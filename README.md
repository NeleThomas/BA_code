# Multiverse Analysis of Post-Error Slowing (PES)

**Bachelor Thesis Repository** **Author:** Nele Thomas  
**Institution:** Universität Heidelberg 

---

## 📌 Project Overview
This repository contains the R code for my Bachelor thesis investigating **Post-Error Slowing (PES)**. The project employs a **multiverse analysis** approach to systematically evaluate the robustness of the PES effect across various methodological and preprocessing decisions (e.g., outlier exclusion, baseline trial definitions like the robust vs. classic approach, and task-specific effects).

The underlying data is drawn from the **Attentional Control Data Collection (ACDC)** database.

---

## 💾 Data Source: Attentional Control Data Collection (ACDC)

The analyses in this repository are based on the **Attentional Control Data Collection (ACDC)** database. 

Since the database is continuously updated and exceeds GitHub's file size limits, the raw `acdc.db` file is not hosted in this repository. If you wish to reproduce the analyses, please download the current version of the database directly from the official sources:

* **Official R-Package & Repository:** [acdcquery on GitHub (SLesche/acdc-query)](https://github.com/SLesche/acdc-query)
* **Project Website:** [ACDC at University of Potsdam](https://www.uni-potsdam.de/en/psych-methods/research/attentional-control-data-collection)

**Reference:**
> Haaf, J. M., Hoffstadt, M., & Lesche, S. (2025). Attentional control data collection: A resource for efficient data reuse. *Behavior Research Methods, 57*(8), 208. https://doi.org/10.3758/s13428-025-02717-z

---

## 📂 Repository Structure

| Directory / File | Description |
| :--- | :--- |
| `data/` | Folder containing Project for the ACDC database. *(Note: The raw ACDC database is excluded due to size limits).* |
| `BA_code.Rproj` | RStudio project file ensuring relative paths and a consistent working directory. |
| `BA_code.R` | Main analysis script connecting the different steps of the pipeline. |
| `backup_results_clean.csv` | Cleaned data and exported results from the intermediate analysis steps. |
| `effect_size_extraction.R` | Script to calculate and extract the Post-Error Slowing (PES) effect sizes across conditions. |
| `generate_sca_plot.R` | Generates the Specification Curve Analysis (SCA) plot to visualize the multiverse results. |
| `generate_task_plot.R` | Generates boxpolt/violinplot for task-specific PES effects. |
| `hajcak_matching2.R` | Script handling the specific trial matching algorithm (following Hajcak & Simons, 2002). |
| `run_meta_analysis.R` | Executes the meta-analytical models across the extracted effect sizes. |
| `sample_description.R` | Queries the database and calculates sample demographics (e.g., mean age, gender). |
| `.gitignore` | Hidden file specifying which local files (like raw data or cache) Git should ignore. |
| `README.md` | This documentation file. |

---

## ⚙️ Prerequisites and Setup

To reproduce the analyses, the following software and R packages are required:

### Software
* **R** (Version 4.0.0 or higher)
* **RStudio** ### Key R Packages

To ensure full reproducibility, make sure the following R packages are installed:

* **Data Wrangling & Visualization:** `tidyverse` (includes dplyr, tidyr, readr, ggplot2), `patchwork`
* **Statistical Modeling & Meta-Analysis:** `lme4`, `metafor`
* **Multiverse Implementation:** `multiverse`
* **Parallel Processing:** `future`, `parallel`
* **Data Access:** `acdcquery`

---

## 🚀 How to Reproduce the Analysis

1. **Clone the repository:**
   Download or clone this repository to your local machine using Git:
   ```bash
   git clone [https://github.com/NeleThomas/BA_code.git](https://github.com/NeleThomas/BA_code.git)
2. Add the Database:
   Place the locally downloaded acdc.db file into the data/ folder. (This file is required for the scripts to run but is not tracked by Git).
3. Open the Project:
   Open the BA_code.Rproj file in RStudio. This automatically sets the correct working directory.
4. Run the Scripts:
   You can either run the main analysis script or source specific modular files (e.g., source("scripts/sample_description.R")) to generate outputs in the R console.
   
   The code in this repository is provided for transparency and reproducibility of the associated Bachelor thesis. The ACDC database used for these analyses must be obtained through the official channels specified by the database maintainers.
