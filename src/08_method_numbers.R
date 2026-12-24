library(tidyverse)
library(readxl)
library(quanteda)

here::i_am("src/08_method_numbers.R")

# collects all numbers for the method chapter in one place, nothing is refitted, only saved files are read below
raw           <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1")
quality_flags <- read_csv(here::here("outputs", "tables", "text_quality_flags.csv"),
                          col_types = cols(RecordNo = col_character()))      # saved by script 01b, one row per eligible person
qual1_dfm     <- read_rds(here::here("data", "processed", "qual1_dfm.rds"))
qual1_tokens  <- read_rds(here::here("data", "processed", "qual1_tokens.rds"))  # saved by script 02, words after filtering
stm_fit       <- read_rds(here::here("outputs", "models", "final", "stm_k15_full.rds"))
analysis_data <- read_rds(here::here("data", "processed", "analysis_data.rds"))  # saved by script 06

# sample flow for section 3.2, from the rows in the file down to the regression sample
eligible    <- raw %>% filter(!is.na(RecordNo), EXCITE == "Ja") %>% mutate(RecordNo = as.character(RecordNo))
text_sample <- quality_flags %>% filter(!exclude)
text_sample_raw <- eligible %>% filter(RecordNo %in% text_sample$RecordNo)   # same people, but with all survey columns

# sizes in steps of the text pipeline (dfm from script 02, topic model from script 04)
n_dfm          <- ndoc(qual1_dfm)
n_empty_trim   <- sum(ntoken(qual1_dfm) == 0)
n_topic_models <- nrow(stm_fit$theta)

# the only step between text sample and regression sample: "don't know" on the qualities
n_emodk <- sum(text_sample_raw$EMODK == "Yes")
stopifnot(nrow(text_sample) - n_emodk == nrow(analysis_data))  # stops if the flow doesn't add up

# interview length in minutes (whole survey, so also the ad part)
duration_min <- as.numeric(difftime(eligible$ENDTIME, eligible$STARTTIME, units = "mins"))

# word counts for section 3.3.3, for all eligible people and for the ones left after the screen
eligible_words    <- str_count(coalesce(eligible$QUAL1, ""), "\\S+")
text_sample_words <- str_count(coalesce(text_sample$QUAL1, ""), "\\S+")

# content words per answer in the final dfm, only answers that still have words
content_words <- ntoken(qual1_dfm)
content_words <- content_words[content_words > 0]

# for 3.4, rebuild the dfm before trimming from the saved words, same steps as script 02
qual1_dfm_full <- qual1_tokens %>%
  group_by(doc_id) %>%
  summarise(lemma_text = str_c(lemma, collapse = " "), .groups = "drop") %>%
  corpus(docid_field = "doc_id", text_field = "lemma_text") %>%
  tokens(remove_punct = TRUE) %>%
  dfm()

# trimming it again with 2 should give exactly the saved dfm, otherwise the numbers below don't match
stopifnot(ndoc(qual1_dfm_full) == ndoc(qual1_dfm),
          nfeat(dfm_trim(qual1_dfm_full, min_termfreq = 2, min_docfreq = 2)) == nfeat(qual1_dfm))

# the threshold comparison from the text (1 = no trimming, 2 = only words used once removed), same loop as in script 02
trim_options <- tibble()
for (min_freq in c(1, 2, 3, 5, 10)) {
  trimmed <- dfm_trim(qual1_dfm_full, min_termfreq = min_freq, min_docfreq = min_freq)
  trim_options <- bind_rows(trim_options, tibble(
    min_freq       = min_freq,
    n_terms_kept   = nfeat(trimmed),
    n_docs_empty   = sum(ntoken(trimmed) == 0),
    pct_docs_empty = round(100 * sum(ntoken(trimmed) == 0) / ndoc(qual1_dfm_full), 1)
  ))
}
print(trim_options)

# % of answers using each word, for the reason why no upper limit was used
word_shares <- tibble(term        = featnames(qual1_dfm_full),
                      pct_of_docs = round(100 * docfreq(qual1_dfm_full) / ndoc(qual1_dfm_full), 1)) %>%
  arrange(desc(pct_of_docs))

print(head(word_shares, 5))  # most used words overall
print(word_shares %>% filter(term %in% c("schön", "toll", "fühlen")))

# all numbers in one table, section column = where it goes in the thesis
method_numbers <- tribble(
  ~section, ~quantity, ~value,
  "3.1",   "Rows in the file (incl. empty rows)",                  nrow(raw),
  "3.1",   "Median interview length (minutes)",                    round(median(duration_min), 1),
  "3.1",   "Interviews under 2 minutes (flagged, not excluded)",   sum(duration_min < 2),
  "3.1",   "Speeders still in after the screen",                   sum(text_sample$flag_speeder),
  "3.2",   "Eligible respondents",                                 nrow(eligible),
  "3.2",   "Excluded by the quality screen (01b)",                 sum(quality_flags$exclude),
  "3.2",   "Text analysis sample",                                 nrow(text_sample),
  "3.2",   "No content words (not in DFM)",                        nrow(text_sample) - n_dfm,
  "3.2",   "In document-feature matrix",                           n_dfm,
  "3.2",   "Only rare words (empty after trimming)",               n_empty_trim,
  "3.2",   "In topic models",                                      n_topic_models,
  "3.2",   "Regression: excluded 'don't know' on the qualities",   n_emodk,
  "3.2",   "Regression sample",                                    nrow(analysis_data),
  "3.2",   "Regression: without topic proportions (no_topic)",     sum(analysis_data$no_topic),
  "3.3.2", "Eligible: 'don't know / no answer' on the qualities",  sum(eligible$EMODK == "Yes"),
  "3.3.2", "Regression: chose 'none of these' qualities",          sum(analysis_data$EMONONE == "Yes"),
  "3.3.2", "Regression: % ticked the maximum of 3 qualities",      round(100 * mean(analysis_data$n_picks == "3"), 1),
  "3.3.3", "Eligible: median words",                               median(eligible_words),
  "3.3.3", "Eligible: mean words",                                 round(mean(eligible_words), 1),
  "3.3.3", "Eligible: maximum words",                              max(eligible_words),
  "3.3.3", "Eligible: % 2 words or fewer",                         round(100 * mean(eligible_words <= 2), 1),
  "3.3.3", "Eligible: answers that are exact duplicates",          sum(duplicated(eligible$QUAL1)),
  "3.3.3", "Text sample: median words",                            median(text_sample_words),
  "3.3.3", "Text sample: mean words",                              round(mean(text_sample_words), 1),
  "3.3.3", "Text sample: % 2 words or fewer",                      round(100 * mean(text_sample_words <= 2), 1),
  "3.3.3", "Final DFM: median content words per answer",           median(content_words),
  # per rule, one person can be caught by more than one rule so these add up to more than the total excluded
  "3.4",   "Screen: empty",                                        sum(quality_flags$flag_empty),
  "3.4",   "Screen: non-answer",                                   sum(quality_flags$flag_non_answer),
  "3.4",   "Screen: lorem ipsum",                                  sum(quality_flags$flag_lorem),
  "3.4",   "Screen: identical text cluster",                       sum(quality_flags$flag_cluster),
  "3.4",   "Screen: copy-paste template",                          sum(quality_flags$flag_template),
  "3.4",   "Screen: gibberish candidates (rule, not non-answer)",  sum(quality_flags$flag_gibberish & !quality_flags$flag_non_answer),
  "3.4",   "Screen: gibberish confirmed by hand",                  sum(quality_flags$confirmed_gibberish),
  "3.4",   "Screen: non-German candidates (cld3, 4+ words, read by hand)", sum(quality_flags$flag_non_german & !quality_flags$flag_lorem),  # same list as printed in 01b, lorem already out
  "3.4",   "Screen: non-German confirmed by hand",                 sum(quality_flags$confirmed_non_german),
  "3.4",   "Screen: AI-generated text confirmed by hand",          sum(quality_flags$confirmed_ai_text),
  "3.4",   "Lemmas or words still containing | (should be 0)",     sum(str_detect(qual1_tokens$lemma, "\\|")) + sum(str_detect(featnames(qual1_dfm_full), "\\|")),
  "3.4",   "Terms before trimming",                                nfeat(qual1_dfm_full),
  "3.4",   "Terms in final DFM",                                   nfeat(qual1_dfm),
  "3.7",   "Regression: % recommendation 9 or 10",                 round(100 * mean(analysis_data$recommend >= 9), 1),
  "3.7",   "Regression: % feeling in good hands 9 or 10",          round(100 * mean(analysis_data$Tel_07 >= 9), 1),
  "3.7",   "Regression: % recommendation 10",                      round(100 * mean(analysis_data$recommend == 10), 1),
  "3.7",   "Regression: mean recommendation",                      round(mean(analysis_data$recommend), 2),
  "3.7",   "Regression: mean feeling in good hands (Tel_07)",      round(mean(analysis_data$Tel_07), 2),
  "3.7",   "Regression: correlation recommendation - good hands",  round(cor(analysis_data$recommend, analysis_data$Tel_07), 2)
)

print(method_numbers, n = Inf)
cat("Fieldwork from", format(min(eligible$STARTTIME)), "to", format(max(eligible$ENDTIME)), "\n")
# note: the number of ambiguous "|" lemmas (3.4) is printed by script 02, it needs the udpipe output that is not saved

# gender, age, income and brand of the regression sample with percentages, for sample description table
# each count gets a column saying which variable it is, then they are stacked under each other
sample_description <- bind_rows(
  analysis_data %>% count(GENDER) %>% rename(category = GENDER) %>% mutate(variable = "gender"),
  analysis_data %>% count(age_cat) %>% rename(category = age_cat) %>% mutate(variable = "age"),
  analysis_data %>% count(income_cat) %>% rename(category = income_cat) %>% mutate(variable = "income"),
  analysis_data %>% count(brand) %>% rename(category = brand) %>% mutate(variable = "brand")
) %>%
  group_by(variable) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  select(variable, category, n, pct)

print(sample_description, n = Inf)

# saved as csv so numbers can be copied straight into the thesis and appendix
write_csv(method_numbers,     here::here("outputs", "tables", "method_numbers.csv"))
write_csv(sample_description, here::here("outputs", "tables", "sample_description.csv"))
write_csv(trim_options,       here::here("outputs", "tables", "trim_options.csv"))

print("----END SCRIPT 08_METHOD_NUMBERS----")
