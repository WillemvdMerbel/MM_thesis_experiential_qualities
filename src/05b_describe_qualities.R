library(tidyverse)
library(readxl)

here::i_am("src/05b_describe_qualities.R")

# quick descriptives of the 12 qualities asked by dr knox, same people as in the regression (script 06)

quality_cols <- c("ADVENTURE", "PART", "FREEDOM", "COURAGE", "STRENGTH", "SPECIAL",
                  "SAFETY", "ORDER", "FRIEND", "CARE", "SENSUAL", "FUN")

excluded_quality_screen <- read_csv(here::here("outputs", "tables", "excluded_quality_screen.csv"),
                                    col_types = cols(RecordNo = col_character()))

qualities <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1") %>%
  filter(!is.na(RecordNo), EXCITE == "Ja") %>%
  mutate(RecordNo = as.character(RecordNo)) %>%
  filter(!RecordNo %in% excluded_quality_screen$RecordNo,
         EMODK != "Yes") %>%
  rename(Tel_07 = 25) %>%      # good hands question, raw column name is the full question text
  transmute(RecordNo,
            recommend  = parse_number(NPSEP),
            good_hands = parse_number(Tel_07),
            across(all_of(quality_cols), ~ as.integer(.x == "Yes"))) %>%
  mutate(n_picks = rowSums(across(all_of(quality_cols))))
cat("n =", nrow(qualities), "\n")

# 1. how often each quality is ticked, and 3. average recommendation and good hands (0-10) when ticked vs not ticked
# pivot_longer puts the 12 quality columns under each other (one row per person per quality), so group_by can do each quality
quality_table <- qualities %>%
  pivot_longer(all_of(quality_cols), names_to = "quality", values_to = "ticked") %>%
  group_by(quality) %>%
  summarise(
    n_ticked                   = sum(ticked),
    pct_ticked                 = round(100 * mean(ticked), 1),
    mean_recommend_ticked      = round(mean(recommend[ticked == 1]), 2),
    mean_recommend_not_ticked  = round(mean(recommend[ticked == 0]), 2),
    mean_good_hands_ticked     = round(mean(good_hands[ticked == 1]), 2),
    mean_good_hands_not_ticked = round(mean(good_hands[ticked == 0]), 2)
  ) %>%
  arrange(desc(pct_ticked))
print(quality_table)

# 2. how many qualities people ticked (0 = "none of these")
picks_table <- qualities %>%
  count(n_picks) %>%
  mutate(pct = round(100 * n / sum(n), 1))
print(picks_table)

write_csv(quality_table, here::here("outputs", "tables", "quality_descriptives.csv"))
write_csv(picks_table, here::here("outputs", "tables", "quality_number_of_picks.csv"))

print("----END SCRIPT 05B_DESCRIBE_QUALITIES----")