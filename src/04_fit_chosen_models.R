library(tidyverse)
library(readxl)
library(quanteda)
library(stm)

here::i_am("src/04_fit_chosen_models.R")

# shortlist deduced from the 03b diagnostics: k = 15 main model, k = 12 kept as back-up
k_shortlist <- c(12, 15)
k_main <- 15
n_frex <- 5
n_examples <- 3

# topic numbers change with every refit, so saved models are only overwritten when this is TRUE
refit <- FALSE

qual1_dfm <- read_rds(here::here("data", "processed", "qual1_dfm.rds"))
stm_input <- quanteda::convert(qual1_dfm, to = "stm")
doc_order <- names(stm_input$documents) # doc_order = which respondent is which row in the model, needed to match the text back

# original answers, since model now olny has lemmas --> these are for reading the examples
# QUAL1_EN is a machine translation that came with the data, only as reading help, not used in any analysis
raw_text_lookup <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1") %>%
  filter(!is.na(RecordNo), EXCITE == "Ja") %>%
  transmute(RecordNo = as.character(RecordNo), QUAL1, QUAL1_EN)

# put the texts in the same order as the model (row 1 = first respondent in the model etc.), stops if any id can't be matched
model_texts <- tibble(RecordNo = doc_order) %>%
  left_join(raw_text_lookup, by = "RecordNo")
stopifnot(!anyNA(model_texts$QUAL1))
cat(length(doc_order), "documents ready for modeling\n")

# folder for the final models, script 06 loads them from
models_dir <- here::here("outputs", "models", "final")
dir.create(models_dir, recursive = TRUE, showWarnings = FALSE)

# function used just below for every k in the shortlist: fits one model and saves it, no iteration cap here like in 03 so full model fitted
# if the model already exists it is loaded instead, unless refit is TRUE
fit_final_model <- function(k) {
  model_file <- file.path(models_dir, paste0("stm_k", k, "_full.rds"))
  if (file.exists(model_file) && !refit) {
    message("loading saved model k = ", k)
    return(read_rds(model_file))
  }
  message(Sys.time(), " fitting k = ", k)
  stm_fit <- stm(
    documents = stm_input$documents,
    vocab     = stm_input$vocab,
    K         = k,
    init.type = "Spectral",
    seed      = 1234,
    verbose   = FALSE
  )
  write_rds(stm_fit, model_file)
  stm_fit
}

# fit both, this takes a while
fitted_models <- map(k_shortlist, fit_final_model)
stm_main <- fitted_models[[2]]   # second in the shortlist = k15, change this if the shortlist changes

# one row per topic to label by hand: 5 frex words (frequent and exclusive to the topic) and the 3 most typical answers
frex_words <- labelTopics(stm_main, n = n_frex)$frex   # one row per topic, one column per word

topic_labelling <- tibble()
for (topic in 1:k_main) {
  # the most typical answers of a topic = the answers with the highest share of that topic
  top_rows <- order(stm_main$theta[, topic], decreasing = TRUE)[1:n_examples]
  topic_labelling <- bind_rows(topic_labelling, tibble(
    topic            = topic,
    share_pct        = round(100 * mean(stm_main$theta[, topic]), 1),
    frex_terms       = str_c(frex_words[topic, ], collapse = ", "),
    examples         = str_c(model_texts$QUAL1[top_rows], collapse = " | "),
    examples_english = str_c(model_texts$QUAL1_EN[top_rows], collapse = " | "),
    topic_label      = NA
  ))
}
print(topic_labelling, n = k_main)

# excel version so umlauts show up right
dir.create(here::here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
write_excel_csv(topic_labelling, here::here("outputs", "tables", str_c("topic_labelling_k", k_main, ".csv")))

print("----END SCRIPT 04_FIT_CHOSEN_MODELS----")
