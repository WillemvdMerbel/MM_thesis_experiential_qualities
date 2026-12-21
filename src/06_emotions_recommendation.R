library(tidyverse)
library(readxl)
library(sandwich)
library(lmtest)
library(quanteda)
library(stm)

here::i_am("src/06_emotions_recommendation.R")

# exclusion list from the quality screen (01b)
excluded_quality_screen <- read_csv(here::here("outputs", "tables", "excluded_quality_screen.csv"),
                                    col_types = cols(RecordNo = col_character()))

# get the 12 statements about the contact expereicne (Tel_05) to use them in the models without typing out everyt ime
quality_cols <- c("ADVENTURE", "PART", "FREEDOM", "COURAGE", "STRENGTH", "SPECIAL",
                  "SAFETY", "ORDER", "FRIEND", "CARE", "SENSUAL", "FUN")

# main topic model from script 04
k_main <- 15

telco <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1") %>%
  filter(!is.na(RecordNo), EXCITE == "Ja") %>%
  mutate(RecordNo = as.character(RecordNo)) %>%
  filter(!RecordNo %in% excluded_quality_screen$RecordNo,
         EMODK != "Yes") %>%   # "don't know" on the qualities = missing, so removed
  rename(Tel_07 = 25) %>%      # good hands question, raw column name is the full question text
  mutate(
    across(all_of(quality_cols), ~ as.integer(.x == "Yes")),
    recommend  = parse_number(NPSEP),    # text to 0-10
    Tel_07     = parse_number(Tel_07),   # text to 0-10
    # 13 income categories, some small, so wider bands. no answer (13%) kept as own category
    income_cat = fct_collapse(NETINCOME,
                              "under 1.500"   = c("unter EUR 500", "EUR 500 bis unter EUR 1.000", "EUR 1.000 bis unter EUR 1.500"),
                              "1.500-2.500"   = c("EUR 1.500 bis unter EUR 2.000", "EUR 2.000 bis unter EUR 2.500"),
                              "2.500-3.500"   = c("EUR 2.500 bis unter EUR 3.000", "EUR 3.000 bis unter EUR 3.500"),
                              "3.500-5.000"   = c("EUR 3.500 bis unter EUR 4.000", "EUR 4.000 bis unter EUR 4.500", "EUR 4.500 bis unter EUR 5.000"),
                              "5.000 and up"  = c("EUR 5.000 bis unter EUR 10.000", "EUR 10.000 und mehr"),
                              "no answer"     = "keine Angabe") %>%
      fct_relevel("under 1.500", "1.500-2.500", "2.500-3.500", "3.500-5.000", "5.000 and up", "no answer"),
    age_cat    = factor(AGE),                                # 18-24 = reference
    female     = as.integer(GENDER == "weiblich"),
    brand      = relevel(factor(BRAND), ref = "Vodafone"),   # largest provider = reference
    # where the experience happened, robustness check only (script 07), social media (largest) = reference
    touchpoint = relevel(factor(TP), ref = "Social Media (z. B. Whatsapp, Facebook, Instagram, Twitter)")
  )

# number of qualities ticked (0-3), as categories
telco$n_picks <- factor(rowSums(telco[quality_cols]))

# stop if a model variable has missing values
stopifnot(!anyNA(telco[, c("recommend", "Tel_07", quality_cols, "income_cat", "age_cat", "female", "brand", "touchpoint")])) 
cat("n =", nrow(telco), "\n")
cat("Chose 'none of these' qualities (kept):", sum(telco$EMONONE == "Yes"), "\n")

# load the word table (02) and the final topic model (04), and check to make sure they have the same respondents in the same order
qual1_dfm <- read_rds(here::here("data", "processed", "qual1_dfm.rds"))
doc_order <- names(suppressWarnings(quanteda::convert(qual1_dfm, to = "stm"))$documents)

stm_fit <- read_rds(here::here("outputs", "models", "final", str_c("stm_k", k_main, "_full.rds")))
stopifnot(nrow(stm_fit$theta) == length(doc_order))

# topic shares per respondent, topic_1 to topic_15
topic_shares <- stm_fit$theta
colnames(topic_shares) <- str_c("topic_", 1:k_main)
topic_shares <- bind_cols(tibble(RecordNo = doc_order), as_tibble(topic_shares))

# no topic shares (empty answer after preprocessing) = all 0 + no_topic indicator
analysis_data <- telco %>%
  left_join(topic_shares, by = "RecordNo") %>%
  mutate(
    no_topic = as.integer(!RecordNo %in% doc_order),
    across(starts_with("topic_"), ~ replace_na(.x, 0))
  )

cat("Respondents without topic proportions (no_topic = 1):", sum(analysis_data$no_topic), "\n")

# coefficient tests with robust (HC3) standard errors because scores are bunhed at top of the scales
robust_test <- function(model) coeftest(model, vcov. = vcovHC(model, type = "HC3"))

# function that gives per quality the coefficient, 95% CI, and robust p-value
quality_effects <- function(model) {
  test <- robust_test(model)
  ci <- confint(test)
  tibble(term     = rownames(test),
         estimate = test[, "Estimate"],
         ci_low   = ci[, 1],
         ci_high  = ci[, 2],
         p_value  = test[, "Pr(>|t|)"]) %>%
    filter(term %in% quality_cols)
}

# main model: 11 qualities together with fun as reference (because most ticked)
model_main <- lm(recommend ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                   SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                   brand + income_cat + age_cat + female,
                 data = analysis_data)

# same model with feeling in good hands as outcome, to compare which qualities go with each
model_good_hands <- lm(Tel_07 ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                         SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                         brand + income_cat + age_cat + female,
                       data = analysis_data)

# main model + topic shares, topic 1 = reference since the shares add up to 1
model_topics <- lm(recommend ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                     SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                     topic_2 + topic_3 + topic_4 + topic_5 + topic_6 + topic_7 + topic_8 +
                     topic_9 + topic_10 + topic_11 + topic_12 + topic_13 + topic_14 + topic_15 + no_topic +
                     brand + income_cat + age_cat + female,
                   data = analysis_data)

# same model with topic shares for feeling in good hands, so the topic control is done for both outcomes
model_topics_good_hands <- lm(Tel_07 ~ ADVENTURE + PART + FREEDOM + COURAGE + STRENGTH + SPECIAL +
                                SAFETY + ORDER + FRIEND + CARE + SENSUAL + n_picks +
                                topic_2 + topic_3 + topic_4 + topic_5 + topic_6 + topic_7 + topic_8 +
                                topic_9 + topic_10 + topic_11 + topic_12 + topic_13 + topic_14 + topic_15 + no_topic +
                                brand + income_cat + age_cat + female,
                              data = analysis_data)

# wald F-test with HC3: are all 11 quality coefficients 0 together (= all qualities the same)
wald_tests <- tibble()
for (model_name in c("recommend", "good hands")) {
  model <- if (model_name == "recommend") model_main else model_good_hands
  test <- car::linearHypothesis(model, setdiff(quality_cols, "FUN"),
                                vcov. = vcovHC(model, type = "HC3"))
  wald_tests <- bind_rows(wald_tests, tibble(
    outcome = model_name,
    f_value = test$F[2], # the [2] menas 2 rows (model with and without the qualities), with row 2 has the F-test
    df1     = test$Df[2],
    df2     = test$Res.Df[2],
    p_value = test$`Pr(>F)`[2]
  ))
}

# multicollinearity of the main model (GVIF, some variables have several categories)
# n_picks higher by design: more ticks = more 1s
vif_main <- as.data.frame(car::vif(model_main)) %>% rownames_to_column("term")

# one table with all of the quality results side by side, this is the file script 07 uses to cmopare robustness checks
# FUN has no numbers (reference)
results <- tibble(term = quality_cols) %>%
  left_join(quality_effects(model_main), by = "term") %>%
  mutate(share_selected = colMeans(analysis_data[quality_cols])[term]) %>%
  left_join(quality_effects(model_good_hands) %>%
              select(term, estimate_gh = estimate, ci_low_gh = ci_low,
                     ci_high_gh = ci_high, p_value_gh = p_value),
            by = "term") %>%
  left_join(quality_effects(model_topics) %>%
              select(term, estimate_topics = estimate, ci_low_topics = ci_low,
                     ci_high_topics = ci_high, p_value_topics = p_value),
            by = "term") %>%
  left_join(quality_effects(model_topics_good_hands) %>%
              select(term, estimate_gh_topics = estimate, ci_low_gh_topics = ci_low,
                     ci_high_gh_topics = ci_high, p_value_gh_topics = p_value),
            by = "term") %>%
  mutate(change    = estimate_topics - estimate,         # negative = shrinks once topics are added
         change_gh = estimate_gh_topics - estimate_gh) %>%
  arrange(desc(estimate))

# topic coefficients of the topics model (appendix)
test_topics <- robust_test(model_topics)
ci_topics <- confint(test_topics)
topic_rows <- str_detect(rownames(test_topics), "^topic_|^no_topic$")
topic_effects <- tibble(outcome  = "recommend",
                        term     = rownames(test_topics)[topic_rows],
                        estimate = test_topics[topic_rows, "Estimate"],
                        ci_low   = ci_topics[topic_rows, 1],
                        ci_high  = ci_topics[topic_rows, 2],
                        p_value  = test_topics[topic_rows, "Pr(>|t|)"])

# same for the good hands topics model, added under the recommendation rows
test_topics_gh <- robust_test(model_topics_good_hands)
ci_topics_gh <- confint(test_topics_gh)
topic_effects <- bind_rows(topic_effects,
                           tibble(outcome  = "Tel_07",
                                  term     = rownames(test_topics_gh)[topic_rows],
                                  estimate = test_topics_gh[topic_rows, "Estimate"],
                                  ci_low   = ci_topics_gh[topic_rows, 1],
                                  ci_high  = ci_topics_gh[topic_rows, 2],
                                  p_value  = test_topics_gh[topic_rows, "Pr(>|t|)"]))

# R squared and n per model
fit_models <- list("main, recommendation"          = model_main,
                   "main, good hands"              = model_good_hands,
                   "main + topics, recommendation" = model_topics,
                   "main + topics, good hands"     = model_topics_good_hands)
model_fit <- tibble()
for (i in 1:length(fit_models)) {
  model_fit <- bind_rows(model_fit, tibble(
    model         = names(fit_models)[i],
    r_squared     = summary(fit_models[[i]])$r.squared,
    adj_r_squared = summary(fit_models[[i]])$adj.r.squared,
    n             = nobs(fit_models[[i]])
  ))
}

# figure of both outcomes next to each other (Figure G1), dashed line at 0 = FUN (reference)
# the two outcomes are put under each other so ggplot can make one panel per outcome
plot_data <- bind_rows(
  results %>% transmute(term, outcome = "Recommendation likelihood",
                        estimate, ci_low, ci_high, p_value),
  results %>% transmute(term, outcome = "Feeling in good hands",
                        estimate = estimate_gh, ci_low = ci_low_gh, ci_high = ci_high_gh, p_value = p_value_gh)
) %>%
  filter(term != "FUN") %>%
  mutate(term        = factor(term, levels = rev(results$term[results$term != "FUN"])),  # same order in both panels, largest recommendation effect on top
         outcome     = factor(outcome, levels = c("Recommendation likelihood", "Feeling in good hands")),
         significant = p_value < 0.05)

plot_effects <- ggplot(plot_data, aes(estimate, term, colour = significant)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high)) +
  facet_wrap(~ outcome) +
  scale_colour_manual(values = c(`TRUE` = "#1f4e79", `FALSE` = "grey60"),
                      labels = c(`TRUE` = "p < .05", `FALSE` = "not significant"),
                      name = NULL) +
  labs(x = "Difference vs choosing FUN (0-10 points), 95% CI", y = NULL, title = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

# residual plot of the two main models (appendix H): predicted score vs residual, to check if the spread is even
# uneven spread is why HC3 standard errors are used, the stripes come from the 0-10 scale having only whole numbers
residual_data <- bind_rows(
  tibble(outcome = "Recommendation likelihood", fitted = fitted(model_main),       residual = resid(model_main)),
  tibble(outcome = "Feeling in good hands",     fitted = fitted(model_good_hands), residual = resid(model_good_hands))
) %>%
  mutate(outcome = factor(outcome, levels = c("Recommendation likelihood", "Feeling in good hands")))

plot_residuals <- ggplot(residual_data, aes(fitted, residual)) +
  geom_point(alpha = 0.15) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ outcome) +
  labs(x = "Predicted score (0-10)", y = "Residual (actual - predicted)") +
  theme_minimal()

# means and SDs of the two outcomes, for the descriptives in 4.2
outcome_descriptives <- tibble(variable = c("recommend", "Tel_07"),
                               mean     = c(mean(analysis_data$recommend), mean(analysis_data$Tel_07)),
                               sd       = c(sd(analysis_data$recommend), sd(analysis_data$Tel_07)))

dir.create(here::here("outputs", "tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create(here::here("outputs", "figures"), recursive = TRUE, showWarnings = FALSE)
write_csv(results,       here::here("outputs", "tables", "final_quality_effects.csv"))
write_csv(wald_tests,    here::here("outputs", "tables", "final_wald_tests.csv"))
write_csv(topic_effects, here::here("outputs", "tables", "final_topic_effects.csv"))
write_csv(model_fit,     here::here("outputs", "tables", "final_model_fit.csv"))
write_csv(vif_main,      here::here("outputs", "tables", "final_vif_main.csv"))
write_csv(outcome_descriptives, here::here("outputs", "tables", "final_outcome_descriptives.csv"))
write_rds(analysis_data, here::here("data", "processed", "analysis_data.rds")) # used in scripts 07 (robustness) and 08 (method numbers)
ggsave(here::here("outputs", "figures", "final_quality_effects.png"),
       plot_effects, width = 9, height = 5, dpi = 300)
ggsave(here::here("outputs", "figures", "final_residuals.png"),
       plot_residuals, width = 9, height = 4.5, dpi = 300)

print("----END SCRIPT 06_EMOTIONS_RECOMMENDATION----")