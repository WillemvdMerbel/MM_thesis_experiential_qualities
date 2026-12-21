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

1. Open `MM_thesis_project.Rproj` in RStudio. All file paths in the scripts work from the project folder using here(), so you don't need to change any paths.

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
