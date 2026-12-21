library(tidyverse)
library(readxl)
library(quanteda)
library(udpipe)         # German lemmatization
library(stopwords)      # multilingual stopword lists including german

here::i_am("src/02_preprocess_text.R")

# exclusion list made and checked in script 01b (empty, non-answers, lorem, clusters, gibberish, non-german)
excluded_quality_screen <- read_csv(here::here("outputs", "tables", "excluded_quality_screen.csv"),
                                    col_types = cols(RecordNo = col_character()))

#import and steps below done to be sure nothing went wrong in between
telco_raw <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1") %>%
  filter(!is.na(RecordNo), EXCITE == "Ja") %>%
  mutate(RecordNo = as.character(RecordNo))

n_before_screen <- nrow(telco_raw)
telco_raw <- telco_raw %>%
  filter(!RecordNo %in% excluded_quality_screen$RecordNo)

#small saftery check, difference should be the same as the length of the exclusion list
cat("Responses excluded by the quality screen (01b):", n_before_screen - nrow(telco_raw),
    "of", nrow(excluded_quality_screen), "\n")
cat("(", n_before_screen, "->", nrow(telco_raw), "responses remaining)\n")

# model file has to be downloaded once with udpipe_download_model(language = "german-gsd")
ud_model <- udpipe_load_model(here::here("models", "german-gsd-ud-2.5-191206.udpipe"))

qual1_annotated <- udpipe_annotate(
  ud_model,
  x = telco_raw$QUAL1,
  # one row per word now, with the word as typed (token), dictionary form (lemma) and word class (upos)
  doc_id = telco_raw$RecordNo
) %>%
  as_tibble()

# Resolve | lemmas in udpipe, udpipe made ambigouss cases two options split by |, later the | characters messed up the results
# count before fixing, number may be useful for method
n_ambiguous <- sum(str_detect(qual1_annotated$lemma, "\\|"), na.rm = TRUE)
cat("Ambiguous (pipe-joined) lemmas found and resolved:", n_ambiguous, "\n")

# udpipe sometimes gives two options like "fallen|gefallen", pick the one that is the word the person typed, otherwise the first
# loop only over the rows that have a |
for (i in which(str_detect(qual1_annotated$lemma, "\\|"))) {
  options <- str_split(qual1_annotated$lemma[i], "\\|")[[1]]
  typed <- which(str_to_lower(options) == str_to_lower(qual1_annotated$token[i]))
  if (length(typed) > 0) {
    qual1_annotated$lemma[i] <- options[typed[1]]
  } else {
    qual1_annotated$lemma[i] <- options[1]
  }
}

# lowercase BEFORE the stopword filter, otherwise capitalised nouns never match the list (fix earlie bug)
#Then apply 4 things, filter word types, make lower case, drop stop words, drop lemmas too short.
qual1_tokens <- qual1_annotated %>%
  filter(upos %in% c("NOUN", "VERB", "ADJ", "PROPN")) %>%
  mutate(lemma = str_to_lower(lemma)) %>%
  filter(!lemma %in% stopwords::stopwords("de", source = "stopwords-iso")) %>%
  filter(str_length(lemma) > 2) %>%
  select(doc_id, sentence_id, token, lemma, upos)

# back to one line of text per respondent, people with no words left drop out here
qual1_corpus_df <- qual1_tokens %>%
  group_by(doc_id) %>%
  summarise(lemma_text = str_c(lemma, collapse = " "), .groups = "drop")

# the matrix for the topic model, rows = respondents, columns = words, cells = counts
qual1_dfm_full <- corpus(qual1_corpus_df, docid_field = "doc_id", text_field = "lemma_text") %>%
  tokens(remove_punct = TRUE) %>%   # otherwise "." "," and "/" end up as words
  dfm()

# these people get no topic proportions later, in script 06 their shares are set to 0
cat("Responses with no usable tokens left (not in the DFM at all):",
    nrow(telco_raw) - ndoc(qual1_dfm_full), "\n")

# share of respondents that use each word at least once
docfreq_prop <- docfreq(qual1_dfm_full) / ndoc(qual1_dfm_full)

# check for filler words that are in almost every answer (highest: whatsapp with 8.3%, so no filler problem)
tibble(term = names(docfreq_prop), pct_of_docs = round(100 * docfreq_prop, 1)) %>%
  arrange(desc(pct_of_docs)) %>%
  slice_head(n = 30) %>%
  print(n = 30)

# tried max filter, no word is in more than 10% of answers so it would remove nothing and was not used
# sapply runs the small function once for every cut-off and gives back the number of words above it
max_docfreq_cutoffs <- c(0.10, 0.15, 0.20, 0.25, 0.30)
tibble(max_docfreq_prop = max_docfreq_cutoffs,
       n_terms_removed = sapply(max_docfreq_cutoffs, function(x) sum(docfreq_prop > x))) %>%
  print()

# higher threshold = less noise but fewer words and more empty answers, used this table to pick 2 (1 = no trimming)
# every round trims the dfm with one threshold and adds one row to the table
trim_diagnostic <- tibble()
for (min_freq in c(1, 2, 3, 5, 10)) {
  trimmed <- dfm_trim(qual1_dfm_full, min_termfreq = min_freq, min_docfreq = min_freq)
  trim_diagnostic <- bind_rows(trim_diagnostic, tibble(
    min_freq       = min_freq,
    n_terms_kept   = nfeat(trimmed),
    n_docs_empty   = sum(ntoken(trimmed) == 0),
    pct_docs_empty = round(100 * sum(ntoken(trimmed) == 0) / ndoc(qual1_dfm_full), 1)
  ))
}

print(trim_diagnostic)

min_freq_chosen <- 2  # words used only once removed, same choice as before

# words that appear only once are dropped, they can't help form a topic
qual1_dfm <- dfm_trim(qual1_dfm_full, min_termfreq = min_freq_chosen, min_docfreq = min_freq_chosen)

# safety check in case the threshold gets changed
n_empty_final <- sum(ntoken(qual1_dfm) == 0)
cat("Final DFM: documents empty at chosen thresholds =", n_empty_final,
    "out of", ndoc(qual1_dfm), "\n")

# numbers for method
print(dim(qual1_dfm))

# tokens was only for checking udpipe problem | (02b), the dfm is what the topic models use
dir.create(here::here("data", "processed"), recursive = TRUE, showWarnings = FALSE)
write_rds(qual1_tokens, here::here("data", "processed", "qual1_tokens.rds"))
write_rds(qual1_dfm, here::here("data", "processed", "qual1_dfm.rds"))

print("----END SCRIPT 02_PREPROCESS_TEXT----")
