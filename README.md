# Behavioral Systems Map — Kenya Civic Engagement

**Author:** George Gitau Wanjiru  
**Affiliation:** Busara Centre for Behavioural Economics  
**Live App:** [https://gitaugeorge.shinyapps.io/bsm_app_4/](https://gitaugeorge.shinyapps.io/bsm_app_4/)

---

## Overview

This repository contains the full codebase for an interactive behavioral systems map of Kenya's civic engagement ecosystem. The map was built from qualitative fieldwork across multiple Kenyan counties and translates stakeholder-generated evidence into a structured, queryable network of behaviors, influences, and actors.

The tool is designed to support researchers, government planners, and civil society organisations in understanding **why citizens engage (or disengage)** with civic processes — and where interventions are most likely to shift system dynamics.

---

## Live Application

> **[Launch the interactive map →](https://gitaugeorge.shinyapps.io/bsm_app_4/)**

The app allows users to:
- Explore the full network of civic behaviors and influences interactively
- Filter by actor type (Citizen, Local Government Official, Media, CSO, Religious Leader)
- Filter by behavioral journey stage (Receive Information, Share Information, Take Action, Respond)
- View influence strength, direction (positive / negative / mixed), and frequency
- Browse the full glossary of behavioral constructs and system themes
- Export filtered data for downstream analysis

---

## Theoretical Framework

The map is grounded in two established behavioral science frameworks:

**COM-B (Capability, Opportunity, Motivation → Behavior)**  
Each influence in the network is coded by whether it operates through psychological or physical capability, social or physical opportunity, or reflective or automatic motivation. This allows structured diagnosis of *why* a behavior occurs or fails to occur.

**Socio-Ecological Model (SEM)**  
Influences are further classified by the level at which they operate — individual, social, or structural — enabling analysis of where system-level versus individual-level interventions are most warranted.

---

## Data Structure

| File | Description |
|---|---|
| `data/main_matrix.tsv` | Full coded matrix of influences, behaviors, actors, and COM-B classifications |
| `data/glossary_constructs.csv` | Definitions of all behavioral constructs, themes, and categories used in the map |
| `app.R` | Complete Shiny application |
| `R/suggestions.R` | Helper functions |
| `www/` | Static assets (CSS, images) |

---

## Running Locally

```r
# 1. Clone the repository
# 2. Open bsm_app 4.Rproj in RStudio
# 3. Install dependencies (if not already present)
install.packages(c("shiny", "shinythemes", "visNetwork", "DT",
                   "dplyr", "tidyr", "stringr", "ggplot2",
                   "scales", "purrr", "htmltools"))

# 4. Launch the app
shiny::runApp("app.R")
```

All data files are included in the repository — no external download required.

---

## Methods Note

The network edges are derived from systematic qualitative coding of:
- Focus group discussions and key informant interviews across Kenyan counties
- Structured behavioral mapping workshops with community representatives
- Secondary review of existing civic engagement literature on Sub-Saharan Africa

Each influence was coded for: actor, journey stage, COM-B category, SEM level, direction of effect (positive / negative / mixed), strength (frequency-weighted citation count), and sub-system theme.

---

## Contact

George Gitau Wanjiru  
gitaukamau38@gmail.com | ggw24@cantab.ac.uk  
[GitHub](https://github.com/GitauG) | [LinkedIn](https://linkedin.com/in/george-gitau-wanjiru)
