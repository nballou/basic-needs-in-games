# Activity Classification Directory

This directory contains the Quarto document for classifying activity descriptions using Ollama, plus its associated artifacts.

## Files

- **categorize_activities.qmd** - Main classification script (in `R/utils/`)

## Generated Artifacts (gitignored)

- **_log/** - Real-time progress logs

## Running the Classification

The LLM step only runs when requested; otherwise the document reads the committed CSV:
```bash
RUN_LLM=true quarto render R/utils/categorize_activities.qmd
```

Monitor real-time progress with:
```bash
tail -f R/utils/categorize_activities_support/_log/classification_progress.log
```

## Output Data

Classification results are saved to the main data directory:
- `data/activity_categories.csv` - Production output
- `data/activity_categories_TEST.csv` - Test mode output
