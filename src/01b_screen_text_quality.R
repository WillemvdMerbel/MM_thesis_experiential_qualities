library(tidyverse)
library(readxl)
library(cld3)

here::i_am("src/01b_screen_text_quality.R")

telco_raw <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1") %>%
  filter(!is.na(RecordNo), EXCITE == "Ja") %>%
  transmute(
    RecordNo = as.character(RecordNo),
    QUAL1, QUAL1_1, BRAND, AGE, GENDER,
    duration_min = as.numeric(difftime(ENDTIME, STARTTIME, units = "mins")),
    # lower case and only letters left, so "Weiß nicht." and "weiß nicht" count as the same answer
    text_letters = str_squish(str_remove_all(str_to_lower(coalesce(QUAL1, "")), "[^[:alpha:] ]")),
    word_count = str_count(text_letters, "\\S+"),
    first_8_words = if_else(word_count >= 8, word(text_letters, 1, 8), NA_character_)
  ) %>%
  # how many people gave the exact same text with the same brand, age and gender (used for flag 4)
  group_by(text_letters, BRAND, AGE, GENDER) %>%
  mutate(n_same_text = n()) %>%
  ungroup() %>%
  # how many people start their answer with the same 8 words (used for flag 4b)
  group_by(first_8_words) %>%
  mutate(n_same_start = n()) %>%
  ungroup()

# whole answer is one of these = no experience described
non_answer_list <- c("weiß nicht", "weiss nicht", "weis nicht", "ich weiß nicht", "ich weiss nicht",
                     "ich weiß es nicht", "keine ahnung", "keine angabe", "ka", "kp", "nichts", "nix",
                     "keine", "keins", "keines", "kein", "nein", "ja", "jo", "yes", "nicht",
                     "nicht sicher", "keine erinnerung", "welches erlebnis", "was", "hmm", "hmmm")
# or says in a sentence there was no experience
no_experience_pattern <- "kein(e|en)? (bestimmtes |besonderes )?erlebnis|(fällt mir|mir fällt) (gerade )?(nichts|nix) ein"
# short answers that say they can't remember, don't understand or won't tell, only up to 15 words so a real story with "weiß nicht mehr genau" in it stays
cannot_answer_pattern <- str_c("nicht (mehr )?(so )?(genau |richtig |wirklich )?(daran )?(erinnern|errinnern)|erinnere mich nicht|keine ahnung",
                               "|frage nicht (richtig )?verstanden|verstehe die frage nicht|weiß nicht was ich|weiss nicht was ich",
                               "|weis nicht mehr|weiß ich nicht mehr|weiss ich nicht mehr|nicht beschreiben|sinnlose umfrage",
                               "|was ist mit .* gemeint|das ist privat")

# lorem ipsum filler words found in the data, no german word looks like these
lorem_words <- c("lorem", "ipsum", "dolor", "dolore", "dolorem", "dolores", "dolorum", "amet", "consectetur",
                 "voluptas", "voluptatem", "voluptate", "facilis", "vitae", "eiusmod", "tempor", "tempora",
                 "obcaecati", "maiores", "quibusdam", "accusamus", "dignissimos", "rerum", "aliquam",
                 "molestiae", "molestias", "incididunt", "ducimus", "asperiores", "inventore", "necessitatibus",
                 "perspiciatis", "reprehenderit", "nesciunt", "cupidatat", "sequi", "numquam", "quaerat",
                 "ratione", "dicta", "porro", "eaque", "totam", "debitis", "blanditiis")
lorem_pattern <- str_c("\\b(", str_c(lorem_words, collapse = "|"), ")\\b")

telco_flagged <- telco_raw %>%
  mutate(
    # Flag 1: nothing left after removing punctuation and numbers (".", "-", "1")
    flag_empty = text_letters == "",

    # Flag 2: non answers, also single letters or one letter repeated like "xxxx"
    # "^(.)\\1*$" = the first character and then only that same character again until the end
    flag_non_answer = text_letters %in% non_answer_list |
      str_detect(text_letters, "^(.)\\1*$") |
      str_detect(text_letters, no_experience_pattern) |
      (word_count <= 15 & str_detect(text_letters, cannot_answer_pattern)),

    # Flag 3: lorem ipsum filler, also checked in the open answer about the ad because the same people did it there
    flag_lorem = str_detect(str_to_lower(coalesce(QUAL1, "")), lorem_pattern) |
      str_detect(str_to_lower(coalesce(QUAL1_1, "")), lorem_pattern),

    # Flag 4: same text 3+ times from people with the same brand, age and gender, looks like one person or bot
    flag_cluster = word_count >= 2 & n_same_text >= 3,

    # Flag 4b: longer answer (8+ words) starting with the same 8 words as someone else's, copy-paste template, all copies out
    flag_template = !is.na(first_8_words) & n_same_start >= 2,

    # Flag 5: word of 4+ letters without a vowel, or under 20% vowels in 6+ letters, keyboard mash like "fghfgj" (review only)
    # the pattern looks for a whole word (start or space, then 4+ characters that are no vowel or space, then space or end)
    vowel_share = str_count(text_letters, "[aeiouäöü]") / str_count(text_letters, "[[:alpha:]]"),
    flag_gibberish = str_detect(text_letters, "(^| )[^aeiouäöü ]{4,}( |$)") |
      (str_count(text_letters, "[[:alpha:]]") >= 6 & vowel_share < 0.2),

    # Flag 6: detector says not german, only 4+ words because it is unreliable for short texts (review only)
    detected_language = replace_na(cld3::detect_language(QUAL1), "undetected"),
    flag_non_german = word_count >= 4 & detected_language != "de",

    # Flag 7: very fast interviews, NOT excluded, only used for a robustness check later
    flag_speeder = duration_min < 2
  )

# lists to read through before the exclusion list is final
cat("Non-answers (n =", sum(telco_flagged$flag_non_answer), "):\n")
telco_flagged %>% filter(flag_non_answer) %>% count(text_letters, sort = TRUE) %>% print(n = Inf)

cat("Lorem ipsum (n =", sum(telco_flagged$flag_lorem), "):\n")
telco_flagged %>% filter(flag_lorem) %>% select(RecordNo, QUAL1, QUAL1_1) %>% print(n = Inf)

cat("Identical text clusters (n =", sum(telco_flagged$flag_cluster), "):\n")
telco_flagged %>% filter(flag_cluster) %>% count(text_letters, BRAND, AGE, GENDER, sort = TRUE) %>% print(n = Inf)

cat("Copy-paste templates (n =", sum(telco_flagged$flag_template), "):\n")
telco_flagged %>% filter(flag_template) %>% arrange(first_8_words) %>% select(RecordNo, QUAL1) %>% print(n = Inf)

cat("Possible gibberish to check by hand:\n")
telco_flagged %>% filter(flag_gibberish, !flag_non_answer) %>% select(RecordNo, QUAL1) %>% print(n = Inf)

cat("Possible non-German to check by hand:\n")
telco_flagged %>% filter(flag_non_german, !flag_lorem) %>% select(RecordNo, detected_language, QUAL1) %>% print(n = Inf)

# checked by hand from the two lists above (some mash was only in the language list)
confirmed_gibberish_ids <- c(
  "403", "432", "733", "735", "754", "1219", "1898", "2205", "2800", "2831", "2852",   # one word keyboard mash
  "2861", "2897", "2901", "3158", "3317", "3679", "3924",
  "747", "996", "1035", "1307", "1404", "1668", "1799", "1870", "1987", "2260",        # several words keyboard mash
  "2398", "3260", "3655", "3829", "3867",
  "2031", "2711",                                                                      # random arabic / cyrillic letters
  "528"                                                                                # "Nichrs", typo of nichts
)
# english or transliterated arabic, the rest of the list are short german answers
confirmed_non_german_ids <- c(
  "161", "667", "947", "1072", "1914", "3034", "3144", "3348", "3394", "3642", "3718"
)
# AI-generated text, found when reading the topic examples: generic nature story not about the contact ("Stellen Sie sich vor...", "Gerne! Ein Erlebnis...")
confirmed_ai_text_ids <- c("229", "3213")

telco_flagged <- telco_flagged %>%
  mutate(
    confirmed_gibberish = RecordNo %in% confirmed_gibberish_ids,
    confirmed_non_german = RecordNo %in% confirmed_non_german_ids,
    confirmed_ai_text = RecordNo %in% confirmed_ai_text_ids,
    exclude = flag_empty | flag_non_answer | flag_lorem | flag_cluster | flag_template |
      confirmed_gibberish | confirmed_non_german | confirmed_ai_text
  )

# one line per excluded person with all reasons that apply
excluded_quality_screen <- telco_flagged %>%
  filter(exclude) %>%
  mutate(reason = str_c(if_else(flag_empty, "empty; ", ""),
                        if_else(flag_non_answer, "non-answer; ", ""),
                        if_else(flag_lorem, "lorem ipsum; ", ""),
                        if_else(flag_cluster, "identical text cluster; ", ""),
                        if_else(flag_template, "copy-paste template; ", ""),
                        if_else(confirmed_gibberish, "gibberish; ", ""),
                        if_else(confirmed_non_german, "non-German; ", ""),
                        if_else(confirmed_ai_text, "AI-generated text; ", "")) %>%
           str_remove("; $")) %>%
  select(RecordNo, reason, QUAL1)

# every candidate of every step with the final decision, to look back at later
exclusion_candidates <- bind_rows(
  telco_flagged %>% filter(flag_empty) %>% mutate(step = "empty"),
  telco_flagged %>% filter(flag_non_answer) %>% mutate(step = "non-answer"),
  telco_flagged %>% filter(flag_lorem) %>% mutate(step = "lorem ipsum"),
  telco_flagged %>% filter(flag_cluster) %>% mutate(step = "identical text cluster"),
  telco_flagged %>% filter(flag_template) %>% mutate(step = "copy-paste template"),
  telco_flagged %>% filter(flag_gibberish | confirmed_gibberish) %>% mutate(step = "gibberish check"),
  telco_flagged %>% filter(flag_non_german) %>% mutate(step = "non-German check"),
  telco_flagged %>% filter(confirmed_ai_text) %>% mutate(step = "AI-generated text")
) %>%
  left_join(select(excluded_quality_screen, RecordNo, reason), by = "RecordNo") %>%
  mutate(decision = if_else(exclude, "excluded", "kept")) %>%
  select(step, RecordNo, QUAL1, detected_language, decision, excluded_for = reason)

count(exclusion_candidates, step, decision) %>% print()

cat("Total eligible responses:", nrow(telco_flagged), "\n")
cat("Excluded in total:", nrow(excluded_quality_screen), "\n")
telco_flagged %>%
  summarise(across(c(flag_empty, flag_non_answer, flag_lorem, flag_cluster, flag_template,
                     confirmed_gibberish, confirmed_non_german, confirmed_ai_text), sum)) %>%
  print(width = Inf)
# overlaps show up as combined reasons
count(excluded_quality_screen, reason, sort = TRUE) %>% print(n = Inf)
cat("Speeders (< 2 min) among the ones that are kept:", sum(telco_flagged$flag_speeder & !telco_flagged$exclude), "\n")

dir.create(here::here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
write_csv(telco_flagged, here::here("outputs", "tables", "text_quality_flags.csv"))
write_csv(excluded_quality_screen, here::here("outputs", "tables", "excluded_quality_screen.csv"))
# excel version so the umlauts show up right when opening it
write_excel_csv(exclusion_candidates, here::here("outputs", "tables", "exclusion_candidates.csv"))

print("----END SCRIPT 01B_SCREEN_TEXT_QUALITY----")
