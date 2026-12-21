# Experiential qualities, recommendation likelihood and feeling in good hands

This repository is further elaboration for the files of my MSc Marketing Management thesis at Tilburg University (2027). It contains all the R code I used for the analysis, so you can see exactly how every number and figure in the thesis was made. It is the same as the folder shared with supervisors etc. via the hand in email, but importantly does not contain any of the data or outputs.

In short, the code:
- Cleans and screens the open survey answers (to be used for topic model)
- Finds the types of experiences people described, using the topic model
- Checks whether the experiential qualities can be grouped (attempt at factor analysis)
- Runs the regression models and robustness checks reported in the thesis.

## Data

The data come from a YouGov survey that was carried out for Spikes (wave 2410, German telecom customers, fieldwork 9–15 October 2024). I did not collect this data myself and it belongs to the data owner, so it is **not included** in this repository. The folder I shared contains the data and all outputs, already in the right place. See below for the folder structure of the folder shared via the hand in email!

## Before running the code

1. Open `MM_thesis_project.Rproj` in RStudio. All file paths in the scripts work from the project folder using `here::here()`, so you don't need to change any paths.

2. Install the R packages that the scripts use (only needed to do once):

```r
install.packages(c("tidyverse", "readxl", "here", "quanteda", "stopwords", "udpipe",
                   "cld3", "stm", "psych", "GPArotation", "sandwich", "lmtest", "car"))
```

3. Script `02` uses a German language model to bring words back to their basic form (for example "telefonierte" becomes "telefonieren"). This model is not included, so download it once and save it in a folder called `models/`:

```r
dir.create("models", showWarnings = FALSE)
udpipe::udpipe_download_model(language = "german-gsd", model_dir = "models")
```

## Running the scripts

The scripts are in the `src/` folder and are numbered in the order you run them. Each script uses what the scripts before it saved, so start from the beginning. Prepared versions of the data are saved in `data/processed/`, and all results (tables, figures and topic models) in `outputs/`.

| Script | What it does |
|---|---|
| `01_import_audit_text.R` | Loads the raw survey data and checks it (size, missing values, open answers) |
| `01b_screen_text_quality.R` | Screens the open answers and removes the ones that don't answer the question (empty, "don't know", gibberish, etc.) |
| `02_preprocess_text.R` | Makes the answers ready for topic model (basic word forms, removing common words) |
| `03_topic_model_explore_k.R` | Tries topic models with different numbers of topics |
| `03b_plot_searchK_diagnostics.R` | Makes the plots that were used to choose the number of topics |
| `04_fit_chosen_models.R` | Fits the final topic model with 15 topics |
| `05a_group_experiential_qualities.R` | Tries to group the experiential qualities with a factor analysis |
| `05b_describe_qualities.R` | Makes numbers for how often each quality was picked, and the two outcomes |
| `06_emotions_recommendation.R` | Runs the main regression models for both outcomes, and also the vif checks and figures |
| `07_robustness_checks.R` | Runs the robustness checks (touchpoint, survey weights, without speeders, without respondents who named no provider) |
| `08_method_numbers.R` | Collects the numbers mentioned in the method chapter all in one place |

Script `03` takes quite long because of fitting the topic models (Everything is provided in the hand in folder if you don't want to wait script 04 loads the saved topic models from there). Steps that involve randomness use fixed seeds, so you get the same results every time you run them.

## Folder structure

This is how the folder I shared via the final thesis hand in email is set up. This Github repository only contains the `src/` folder, the `.Rproj` file and this README with the data and outputs only being in the shared folder.

```
MM_thesis_project/
├── MM_thesis_project.Rproj        open this in RStudio
├── README.md                      this file
├── src/                           the 11 scripts
├── data/
│   ├── raw/
│   │   └── 2410_GER_Telco.xlsx    the original survey data
│   └── processed/                 prepared data, made by the scripts
│       ├── qual1_tokens.rds       cleaned open answers (02)
│       ├── qual1_dfm.rds          word counts per answer, input for the topic model (02)
│       └── analysis_data.rds      the dataset used for all regressions (06)
└── outputs/                       all results, made by the scripts
    ├── tables/                    result tables, including:
    │   ├── excluded_quality_screen.csv   the 523 excluded answers and why (01b)
    │   ├── exclusion_candidates.csv      all answers flagged by the screening, with the decision (01b)
    │   └── topic_labelling_k15.xlsx      the topics with the names I gave them (from 04's output, topic names added by hand)
    ├── figures/                   the figures in the thesis
    └── models/final/              the fitted topic models (04)
```

The decisions I made by hand during the screening (which answers were gibberish, not German or written by AI) were added in `01b_screen_text_quality.R` as lists of respondent numbers, this way rerunning the script didn't lose the decision record in the actual file: `outputs/tables/exclusion_candidates.csv`.
