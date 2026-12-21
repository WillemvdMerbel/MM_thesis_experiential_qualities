library(tidyverse)
library(readxl)

here::i_am("src/01_import_audit_text.R")

telco_raw <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1")

# last rows of the excel are completely empty, dropped here
cat("Empty rows dropped:", sum(is.na(telco_raw$RecordNo)), "\n")
telco_raw <- telco_raw %>%
  filter(!is.na(RecordNo)) %>%
  mutate(RecordNo = as.character(RecordNo))

# See the size of data in console
glimpse(telco_raw)

# Duplicate checks
cat("Duplicate RecordNo rows:", sum(duplicated(telco_raw$RecordNo)), "\n")
cat("Fully duplicated rows:", sum(duplicated(telco_raw)), "\n")

#Counting the respondents who skipped the module, the no group was not exported so should be 0
cat("Respondents who did NOT enter the connecting-experience module:",
    sum(telco_raw$EXCITE != "Ja", na.rm = TRUE), "\n")

text_audit <- telco_raw %>%
  filter(EXCITE == "Ja") %>%
  mutate(
    no_text = is.na(QUAL1),
    qual_word_count = str_count(coalesce(QUAL1, ""), "\\S+")
  ) %>%
  summarise(
    n_responses = n(),
    n_missing_text = sum(no_text),
    n_duplicate_text = sum(duplicated(QUAL1[!no_text])),
    mean_word_count = mean(qual_word_count[!no_text]),
    median_word_count = median(qual_word_count[!no_text]),
    min_word_count = min(qual_word_count[!no_text]),
    max_word_count = max(qual_word_count[!no_text]),
    pct_2_words_or_less = round(100 * mean(qual_word_count[!no_text] <= 2), 1)
  )

print(text_audit)

# value counts of the variables used later
for (v in c("BRAND", "TP", "AGE", "GENDER", "NETINCOME", "NPSEP", "EMONONE", "EMODK")) {
  print(count(telco_raw, .data[[v]], sort = TRUE), n = Inf)
}

# max 3 emotions could be picked, check that nobody has more
emotion_cols <- c("ADVENTURE", "PART", "FREEDOM", "COURAGE", "STRENGTH", "SPECIAL",
                  "SAFETY", "ORDER", "FRIEND", "CARE", "SENSUAL", "FUN")
# rowSums counts per person how many of the 12 columns say "Yes"
telco_raw %>%
  mutate(n_picks = rowSums(telco_raw[emotion_cols] == "Yes")) %>%
  count(n_picks) %>%
  print()

# missing values in the variables used in the analysis, should all be 0
analysis_vars <- c("QUAL1", emotion_cols, "EMONONE", "EMODK", "NPSEP", "BRAND", "TP", "AGE", "GENDER", "NETINCOME")
print(colSums(is.na(telco_raw[analysis_vars])))

# interview length in minutes, whole survey so also the ad part
duration_min <- as.numeric(difftime(telco_raw$ENDTIME, telco_raw$STARTTIME, units = "mins"))
print(summary(duration_min))
cat("Fieldwork from", format(min(telco_raw$STARTTIME)), "to", format(max(telco_raw$ENDTIME)), "\n")
cat("Interviews under 2 minutes:", sum(duration_min < 2), "\n")

dir.create(here::here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
write_csv(text_audit, here::here("outputs", "tables", "audit_text.csv"))

print("----END SCRIPT 01_IMPORT_AUDIT_TEXT----")
