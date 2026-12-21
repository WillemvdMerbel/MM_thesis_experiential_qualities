library(tidyverse)
library(sandwich)
library(lmtest)

here::i_am("src/07_robustness_checks.R")

# read data for the main results from scirpt 06 to compare directly with the robustness check, and also the speeder flag from script 01
analysis_data <- read_rds(here::here("data", "processed", "analysis_data.rds"))
main_results  <- read_csv(here::here("outputs", "tables", "final_quality_effects.csv"))
quality_flags <- read_csv(here::here("outputs", "tables", "text_quality_flags.csv"),
                          col_types = cols(RecordNo = col_character()))

#Marking the speeders by adding a column called speeders
analysis_data <- analysis_data %>%
  mutate(speeder = RecordNo %in% quality_flags$RecordNo[quality_flags$flag_speeder])
cat("Speeders in the sample:", sum(analysis_data$speeder), "\n")

data_without_speeders <- analysis_data %>% filter(!speeder)

# dataset without the respondents who named no provider meaning teh empty brand category is dropped for the no brand named robustness check
data_with_provider <- analysis_data %>%
  filter(brand != "Keiner der genannten Anbieter") %>%
  droplevels()

# check 1: touchpoint added as robustness 
model_tp_recommend <- lm(recommend ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                           SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                           touchpoint + brand + income_cat + age_cat + female,
                         data = analysis_data)
model_tp_good_hands <- lm(Tel_07 ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                            SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                            touchpoint + brand + income_cat + age_cat + female,
                          data = analysis_data)

# check 2: survey weights added
model_weighted_recommend <- lm(recommend ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                 SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                 brand + income_cat + age_cat + female,
                               data = analysis_data, weights = weight)
model_weighted_good_hands <- lm(Tel_07 ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                  SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                  brand + income_cat + age_cat + female,
                                data = analysis_data, weights = weight)

# check 3: the model without speeders
model_no_speeders_recommend <- lm(recommend ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                    SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                    brand + income_cat + age_cat + female,
                                  data = data_without_speeders)
model_no_speeders_good_hands <- lm(Tel_07 ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                     SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                     brand + income_cat + age_cat + female,
                                   data = data_without_speeders)

# check 4: the model without the respondents who named no provider
model_provider_recommend <- lm(recommend ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                 SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                 brand + income_cat + age_cat + female,
                               data = data_with_provider)
model_provider_good_hands <- lm(Tel_07 ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                  SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                  brand + income_cat + age_cat + female,
                                data = data_with_provider)

# function that takes one model, tests it with the robust HC3 standard errors (like the main model of 06) and then keeps only the qualities for clear comparison in table
# check and outcome are just labels added to see later which model the numbers come from
quality_rows <- function(model, check, outcome) {
  test <- coeftest(model, vcov. = vcovHC(model, type = "HC3")) # coefficients  and robust p-values
  tibble(check    = check,
         outcome  = outcome,
         n        = nobs(model), # number of observation for that model
         term     = rownames(test),
         estimate = test[, "Estimate"],
         p_value  = test[, "Pr(>|t|)"]) %>%
    filter(term %in% main_results$term)
}

# use the function above on all 8 models and puts them in one table for easy comparison. 
robustness <- bind_rows(
  quality_rows(model_tp_recommend,           "touchpoint",          "recommend"),
  quality_rows(model_tp_good_hands,          "touchpoint",          "Tel_07"),
  quality_rows(model_weighted_recommend,     "weighted",            "recommend"),
  quality_rows(model_weighted_good_hands,    "weighted",            "Tel_07"),
  quality_rows(model_no_speeders_recommend,  "without speeders",    "recommend"),
  quality_rows(model_no_speeders_good_hands, "without speeders",    "Tel_07"),
  quality_rows(model_provider_recommend,     "without no provider", "recommend"),
  quality_rows(model_provider_good_hands,    "without no provider", "Tel_07")
)

# change compared with the main model of script 06, the main results have the two outcomes side by side, and pivot_longer puts them under each other to match
main_long <- main_results %>%
  select(term, recommend = estimate, Tel_07 = estimate_gh) %>%
  pivot_longer(-term, names_to = "outcome", values_to = "estimate_main")
robustness <- robustness %>%
  left_join(main_long, by = c("outcome", "term")) %>%
  mutate(change = estimate - estimate_main)

#save it
write_csv(robustness, here::here("outputs", "tables", "final_robustness.csv"))

print("----END SCRIPT 07_ROBUSTNESS_CHECKS----")