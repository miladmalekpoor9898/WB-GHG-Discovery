# WB-GHG-Discovery

> **Greenhouse Gas Indicator Assessment Framework (GIAF v2.0)**
> *A reproducible research framework for discovering, evaluating, and ranking World Bank indicators for greenhouse gas emission modelling.*

---

# Overview

Environmental machine learning models are only as good as the variables they are built upon. Although the World Bank Open Data platform provides hundreds of environmental, economic, demographic, and energy-related indicators, selecting the most informative predictors for greenhouse gas (GHG) emission modelling remains a significant scientific challenge.

Most existing studies rely on manual variable selection, simple correlation analysis, or feature importance calculated after model development. These approaches often ignore fundamental issues such as data quality, temporal consistency, country coverage, information redundancy, and target leakage.

**WB-GHG-Discovery** introduces the **Greenhouse Gas Indicator Assessment Framework (GIAF)**—a modular, reproducible, and extensible framework that systematically evaluates World Bank indicators before they are used for greenhouse gas emission modelling.

Instead of asking *"Which variables correlate with emissions?"*, GIAF asks:

> **"Which indicators are sufficiently reliable, informative, predictive, and robust to be trusted in environmental machine learning?"**

---

# Motivation

The World Bank database currently contains more than **800 global indicators** spanning environmental, economic, demographic, energy, agricultural, and social domains.

However, not every indicator is suitable for predictive modelling.

Common problems include:

* Missing observations
* Poor country coverage
* Temporal discontinuity
* Constant or low-information variables
* Redundant predictors
* Target leakage
* Model instability

Selecting variables without considering these issues may produce overly optimistic models and misleading scientific conclusions.

GIAF was developed to solve this problem through a transparent multi-stage assessment framework.

---

# Framework Overview

The framework consists of three sequential evaluation Gates.

```text
World Bank Indicators
          │
          ▼
──────────────────────────────────────────
 Gate 1
 Data Quality Assessment
──────────────────────────────────────────
          │
          ▼
──────────────────────────────────────────
 Gate 2
 Predictive Assessment Engine
──────────────────────────────────────────
          │
          ▼
──────────────────────────────────────────
 Gate 3
 Consensus Ranking & Robustness Analysis
──────────────────────────────────────────
          │
          ▼
 Final Indicator Set
```

Each Gate removes uncertainty from a different perspective before the final indicators are selected.

---

# Gate 1 — Data Quality Assessment

The first Gate evaluates whether an indicator is sufficiently complete and reliable to be considered for predictive modelling.

Every indicator receives a **Data Quality Score (DQS)** based on five quality dimensions:

* Missing Score
* Country Coverage Score
* Temporal Coverage Score
* Continuity Score
* Information Score

Indicators failing predefined quality thresholds are automatically excluded.

### Outputs

* Gate 1 Results
* DQS Scores
* Quality Ranking
* Gate 2 Candidate List

---

# Gate 2 — Predictive Assessment Engine

Passing quality assessment does not necessarily imply predictive usefulness.

Gate 2 evaluates how effectively each remaining indicator predicts greenhouse gas emissions.

The dependent variable is:

**Total greenhouse gas emissions including LULUCF (Mt CO₂e)**

Before modelling begins, an automated **Target Leakage Detection System** removes every indicator that directly or indirectly contains greenhouse gas emission information.

The remaining indicators are evaluated using multiple machine learning algorithms.

Main components include:

* Target Leakage Detection
* Dataset Builder
* Data Cleaning
* Missing Value Handling
* Time-based Data Splitting
* Model Training
* Cross Validation
* Model Evaluation
* Indicator Predictive Score (IPS)

Outputs include ranked indicators according to predictive performance.

---

# Gate 3 — Consensus Ranking & Robustness Analysis

Different machine learning models often rank variables differently.

Gate 3 identifies indicators that remain consistently important across multiple modelling approaches.

This stage includes:

* Rank Matrix Construction
* Rank Consistency Analysis
* Score Consistency Analysis
* Robustness Assessment
* Consensus Ranking Engine
* Final Indicator Ranking
* Visualization
* Automated Report Generation

Rather than relying on a single algorithm, Gate 3 identifies indicators supported by collective evidence.

---

# Framework Workflow

```text
Raw World Bank Data
        │
        ▼
Data Preparation
        │
        ▼
Gate 1
(Data Quality)
        │
        ▼
Gate 2
(Predictive Performance)
        │
        ▼
Gate 3
(Consensus Ranking)
        │
        ▼
Final Predictor Set
        │
        ▼
Greenhouse Gas Modelling
```

---

# Project Structure

```text
WB-GHG-Discovery/

├── R/
│   ├── gate1/
│   ├── gate2/
│   ├── gate3/
│   ├── utils/
│   └── run_project.R
│
├── scripts/
│
├── data/
│   ├── raw/
│   ├── processed/
│   └── metadata/
│
├── output/
│   ├── gate1/
│   ├── gate2/
│   └── gate3/
│
├── docs/
│
├── README.md
├── LICENSE
└── .gitignore
```

---

# Current Status

| Module                   | Status            |
| ------------------------ | ----------------- |
| World Bank Data Pipeline | ✅ Complete        |
| Data Processing          | ✅ Complete        |
| Gate 1                   | ✅ Complete        |
| Gate 2                   | ✅ Complete        |
| Gate 3                   | ✅ Complete        |
| Documentation            | 🚧 In Progress    |
| Validation Study         | 🚧 Planned        |
| Scientific Publication   | 🚧 In Preparation |

---

# Scientific Contributions

The project introduces several original methodological components:

* Greenhouse Gas Indicator Assessment Framework (GIAF)
* Data Quality Score (DQS)
* Indicator Predictive Score (IPS)
* Automated Target Leakage Detection
* Consensus-Based Indicator Ranking
* Robustness Assessment Engine
* Modular Environmental Feature Selection Pipeline

---

# Future Development

Future versions of GIAF will include:

* Ensemble Learning
* Bayesian Feature Ranking
* SHAP Explainability
* AutoML Integration
* Hyperparameter Optimization
* Parallel Computing
* R Package
* Python Package
* Interactive Dashboard

---

# Citation

If you use this framework in your research, please cite:

**Malekpoor, M.** *Greenhouse Gas Indicator Assessment Framework (GIAF): A Modular Framework for Automated Indicator Evaluation and Feature Selection Using World Bank Data.* (Manuscript in preparation)

---

# License

This project is licensed under the MIT License.

---

# Author

**Milad Malekpoor**

M.Sc. Environmental Health Engineering

Tehran University of Medical Sciences

Research Interests

* Environmental Data Science
* Greenhouse Gas Emission Modelling
* Machine Learning
* Feature Selection
* Statistical Learning

---

# Acknowledgements

This framework is built upon publicly available datasets provided by the World Bank and aims to support transparent, reproducible, and open environmental data science.
