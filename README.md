# All BANG, little buck: Need-related experiences are weakly linked with behavior in the video game domain

🔗 The manuscript and analysis output from this repo can be viewed at [https://nballou.github.io/basic-needs-in-games/](https://nballou.github.io/basic-needs-in-games/). 🔗

📄 The Stage 1 Registered Report for this project is available on OSF ([https://osf.io/pb5nu](https://osf.io/pb5nu)). 📄

This repository hosts the analysis code and manuscript for our Stage 2 Registered Report investigating the relationship between basic psychological needs and video game play behavior. Using intensive longitudinal data from the Open Play dataset, we test hypotheses derived from Self-Determination Theory about how need satisfaction and frustration relate to gaming behavior.

## Getting Started

The best starting point for understanding this analysis is to view the rendered manuscript at [https://nballou.github.io/basic-needs-in-games/](https://nballou.github.io/basic-needs-in-games/).

Key elements of the repo are:

- `_targets.R`, the analysis pipeline: `preprocessing.qmd` → `imputation.qmd`
  → `modelling.qmd` and `sensitivity.qmd` (Study A), `studyb.qmd` (Study B),
  all feeding `index.qmd` (the manuscript and appendix, and the site home
  page). Run `targets::tar_make()` to build everything in order.
- `R/targets/`, the functions the pipeline stages share
- `R/helpers.R`, presentation constants and reporting helpers for the
  manuscript
- `R/utils/categorize_activities.qmd`, LLM classification of displaced activities into core life domains; shows the category definitions, prompt, and every coded response (also on the website). Results are precomputed in `data/activity_categories.csv`; see Reproducing
- `R/utils/determine_m_imputations.qmd`, script for determining the number of imputations needed based on fraction of missing information
- `data/models/`, cached sensitivity-analysis model fits (not tracked; refitted when absent)
- `references.bib`, bibliography for the manuscript
- `renv.lock`, package versions used in the analysis

## Data

This project uses data from the Open Play dataset, which is automatically downloaded from Zenodo when rendering the manuscript. The data includes:

- Multi-platform gaming telemetry (Nintendo Switch, Xbox, Steam)
- Daily diary surveys measuring need satisfaction/frustration and wellbeing
- Displaced activity classifications

Raw data is documented in detail in the [Open Play repository](https://github.com/digital-wellbeing/open-play) and its associated [codebook](https://github.com/digital-wellbeing/open-play/raw/refs/heads/main/codebook.xlsx).

## Reproducing

To reproduce the manuscript:

1. Ensure you have R and Quarto installed
2. Clone this repository
3. Install package dependencies: `renv::restore()` in R
4. Delete the committed `_freeze/` directory, so that every document is executed rather than replayed from stored results
5. Run `targets::tar_make()` from the project root

The first run will download the ~194MB dataset from Zenodo, which may take a few minutes. A full run refits all models, including the sensitivity analyses (several hours).

Running `quarto render` without deleting `_freeze/` rebuilds the website from the committed results, without recomputing anything.

**Note:** The LLM classification of displaced activities is not re-run by default; the pipeline reads the precomputed `data/activity_categories.csv`. To re-run it (requires [Ollama](https://ollama.com) with `qwen3:4b-instruct`), run `RUN_LLM=true quarto render R/utils/categorize_activities.qmd`.

## Contributing

Contributors should ensure they are up-to-date on the `main` branch and have installed all necessary packages from `renv` by running `renv::restore()` in R.

Contributors should then:

- create a new branch for their work
- make any desired changes (for readability, we recommend making frequent small commits focused on changing an individual feature, but these can be pushed less frequently)
- run `targets::tar_make()` locally to ensure their changes do not break the build
- submit a pull request when they are ready to merge their changes back into `main`

`tar_make()` updates the `_freeze` folder, which in turn updates the GitHub Pages site when the PR is merged; make sure PRs commit changes to `_freeze` alongside the source changes that caused them, or they will fail the build check.

## R Code

See [`R/README.md`](R/README.md) for a description of the pipeline functions, helpers, and standalone scripts in `R/`.

## Project Structure

The analysis pipeline consists of:

1. **Data loading and preparation** (`preprocessing.qmd`): Downloads the Open Play data from Zenodo, processes telemetry and survey data, calculates play windows
2. **Multiple imputation** (`imputation.qmd`): Handles missing data using MICE
3. **Main analyses** (`modelling.qmd`): Tests hypotheses H1-H3, with convergence and residual diagnostics
4. **Sensitivity analyses** (`sensitivity.qmd`): Sensitivity analyses S1-S9
5. **Study B** (`studyb.qmd`): PowerWash Simulator analyses
6. **Manuscript** (`index.qmd`): Loads all results and renders the manuscript and appendix

## License

Code is licensed under MIT. Data is licensed under CC0 (see [Open Play repository](https://github.com/digital-wellbeing/open-play) for details).
