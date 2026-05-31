# AGENTS.md — Project Guidelines for AI Assistants

> **Last updated**: 2026-05-31
> **Project**: Data Analysis for "Self-referencing Prioritizes Moral Character on Perceptual Matching"
> **Languages**: R (primary), some Python (HDDM notebooks)
> **Status**: Manuscript was rejected by *Psychological Science* (2023-10-12). Currently splitting into **two separate papers** (see plan below).

---

## ⚠️ CRITICAL RULE — WAIT FOR CONFIRMATION

**ANY computation, file modification, or data write operation MUST be explicitly confirmed by the user before execution.**

- Read-only exploration and research are allowed without confirmation.
- If a task involves **running models**, **writing results to disk**, **modifying source code**, **installing packages**, or **knitting Rmd files**, you MUST ask the user for explicit approval first.
- When in doubt, **WAIT** and ask.

---

## Project Overview

This is a long-running behavioral research project investigating whether moral information is prioritized in perceptual decision-making. The core finding is that **positive moral character ("good person") is prioritized over neutral/bad characters**, and this effect is driven by **self-referential processing** (self-binding account), not general positivity bias (valence account).

The project includes **11 experiments** (Exp 1a–1b–1c, 2, 3a–3b, 4a–4b, 5, 6a, 6b) using a shape–label perceptual matching paradigm based on Sui et al. (2012).

### Current Plan: Split into Two Papers

A detailed plan is saved in `Split_Plan_Two_Papers.md`.

| Paper | Focus | Experiments |
|-------|-------|-------------|
| **Paper 1** | Phenomenon — positive moral bias in perceptual decision-making | 1a, 1b, 1c (merged as Study 1), 2, 5, 6a |
| **Paper 2** | Mechanism — self-referencing as the driver | 3a, 3b, 4a, 4b, 6b |

- **ERP data quality is poor** — behavioral data only for both papers.
- **Exp 7a/7b** were already published in *Hu (2020, Good Me Bad Me)* and are **not reused**.
- Both papers will be **preprinted simultaneously**; no temporal dependency.

---

## Technology Stack

### R Environment
- **R version**: 4.5.2 (arm64, macOS)
- **Key packages**:
  - `papaja` — APA-formatted manuscripts (requires `xelatex`)
  - `brms` + `cmdstanr` — Bayesian hierarchical modeling (Stan backend)
  - `tidybayes`, `bayestestR` — Bayesian result extraction and visualization
  - `tidyverse` — Data wrangling and plotting
  - `patchwork`, `ggridges`, `ggplot2` — Plot composition
  - `Hmisc`, `qgraph`, `ggcorrplot` — Supplementary analyses (personal distance, networks)
- **LaTeX**: `xelatex` (TeX Live 2025) required for papaja PDF output

### Python Environment (legacy)
- `explore_files/HDDM/` contains Jupyter notebooks and fitted HDDM (drift-diffusion model) outputs
- Used for computational modeling; not actively developed recently
- Key outputs: `*_hddm_params.csv`, `*_group_traces.csv`, `*_corr_ddm` files per experiment

---

## Data & File Structure

### Root-level data files
| File | Description |
|------|-------------|
| `Data4manu.RData` | Main manuscript data (used by `Notebook_Pos_Self_Salience_APA.rmd`) |
| `AllData.RData` | Supplementary data (used by `Suppl_Materials_individual_Exp_simple.rmd`) |
| `general_method.rmd` | Child Rmd for shared Methods section |

### Experiment directories (`exp1a/` through `exp7/`)
- Each contains raw behavioral data, preprocessed CSVs, and sometimes JASP files
- `preproc_behav/` and `preproc_scale/` subdirectories contain trial-level and questionnaire data
- Key wide-format CSVs: `exp1a_behav_wide.csv`, `exp3a_behav_moral_wide.csv`, etc.

### Bayesian model cache (`glmmModels/`)
- Fitted `brms` models stored as `.rds` files
- **DO NOT re-fit these unless explicitly requested** — some models took ~20 hours to sample
- If loading with `brm(file = "...")`, models will load instantly from `.rds`

### HDDM outputs (`explore_files/HDDM/`)
- `df1a_hddm_params.csv` through `df7b_hddm_params.csv` — drift-diffusion parameters per participant
- `df1a_group_traces.csv` etc. — MCMC traces
- `GoodSelf_HDDM_*.ipynb` — Jupyter notebooks for model fitting

### Scale/questionnaire data (`scales/`)
- `FADGS_dataset4ID_clean.csv` — questionnaire responses (moral identity, self-esteem, personal distance)
- Used in supplementary materials for exploratory correlational analyses

---

## Key Analytical Decisions (Frozen)

These were the original analysis specifications. **Do not change without explicit user approval.**

- **Exclusion criteria**:
  - Overall accuracy < 60% → exclude participant
  - Correct trials with RT < 200 ms → exclude trial
- **d' (sensitivity)** calculated via standard SDT formula with log-linear correction for hit rates = 1 or FA rates = 0
- **Bayesian models**:
  - Three-level hierarchical models (population → experiment → subject) for meta-analyses
  - Probit link for accuracy (SDT models); log-normal for RT
  - Dummy coding or effect coding as specified in model names
- **HDDM**:
  - Stimulus-coded drift-diffusion models
  - Parameters of interest: drift rate (*v*), threshold (*a*), non-decision time (*t*)

---

## Known Compatibility Issues

- `dplyr::summarise_each()` was deprecated and is now **defunct** as of dplyr 1.0+. Use `summarise(across(...))` or standard `summarise()` instead.
  - Already fixed in `Suppl_Materials_individual_Exp_simple.rmd` line ~932.
- `papaja` is sensitive to LaTeX package versions; `xelatex` is the specified engine.

---

## Manuscript Files

| File | Purpose | Status |
|------|---------|--------|
| `Notebook_Pos_Self_Salience_APA.rmd` | Main manuscript (11 experiments) | ✅ Compiles to PDF; will be split |
| `Suppl_Materials_individual_Exp_simple.rmd` | Supplementary materials | ✅ Compiles to PDF |
| `Comments_PychSci_20231012.docx` | Rejection letter + Reviewer 1 comments | Reference only |
| `Split_Plan_Two_Papers.md` | Plan for splitting into two papers | Active planning document |

---

## Operating Conventions

1. **Before modifying `.rmd` files**: Check that the file still knits successfully after your changes.
2. **Before installing R packages**: Ask for confirmation; the environment is stable and should not be changed lightly.
3. **HDDM model fitting is expensive**: Do not re-run HDDM sampling unless explicitly requested. Use existing parameter CSVs.
4. **Git**: Do not run `git commit`, `git push`, or any git mutations unless explicitly instructed.
5. **Data integrity**: Never overwrite raw data files. Write processed outputs to new files with clear names.
6. **File paths**: Use `here::here()` for portability. The project root is the working directory containing `Data_Analysis.Rproj`.

---

## Contact / Authorship

- PI / corresponding author: Hu Chuan-Peng (hcp4715@hotmail.com)
- Affiliations: Nanjing Normal University, Tsinghua University
- Open data: OSF (https://osf.io/83dyj/)

---

*End of AGENTS.md*
