library(tidyverse)
library(quanteda)
library(stm)

here::i_am("src/03_topic_model_explore_k.R")

#load dataframe from script 2 and convert to right format using quantade
qual1_dfm <- read_rds(here::here("data", "processed", "qual1_dfm.rds"))
stm_input <- quanteda::convert(qual1_dfm, to = "stm")

#fit k=5 until k=20 (more than 20 is overfitting for such short responses) and gives diagnostics
search_results <- searchK(
  documents    = stm_input$documents,
  vocab        = stm_input$vocab,
  K            = 5:20,
  init.type    = "Spectral",
  heldout.seed = 1234,
  max.em.its   = 75, #cap number of fitting rounds for this exploratory round to choose K. script 4 fits full models
  seed         = 1234
)

# results come back as lists, unlist and rename them so 03b can read them
searchk_table <- tibble(
  K                   = unlist(search_results$results$K),
  heldout_likelihood  = unlist(search_results$results$heldout),
  residual_dispersion = unlist(search_results$results$residual),
  semantic_coherence  = unlist(search_results$results$semcoh),
  exclusivity         = unlist(search_results$results$exclus)
)

# save so 03b can make the plots without rerunning this script which takes a few minutes
dir.create(here::here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
write_csv(searchk_table, here::here("outputs", "tables", "searchK_results.csv"))

print("----END SCRIPT 03_TOPIC_MODEL_EXPLORE_K----")