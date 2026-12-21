library(tidyverse)

here::i_am("src/03b_plot_searchK_diagnostics.R")

# results from script 03 
searchk_results <- read_csv(here::here("outputs", "tables", "searchK_results.csv"),
                            show_col_types = FALSE) #stop readr from printing column types in console

# make the figures folder if not there yet
dir.create(here::here("outputs", "figures"), recursive = TRUE, showWarnings = FALSE)

# one figure with all four diagnostics, used to pick the list of K values to test in 04
# pivot_longer puts the 4 measures under each other (one column with the name, one with the value), so facet_wrap can give each its own panel
combined_plot <- searchk_results %>%
  pivot_longer(-K, names_to = "metric", values_to = "value") %>%
  mutate(metric = recode(metric,
                         heldout_likelihood  = "Held-out likelihood (higher = better)",
                         residual_dispersion = "Residual dispersion (lower = better)",
                         semantic_coherence  = "Semantic coherence (higher = better)",
                         exclusivity         = "Exclusivity (higher = better)"
  )) %>%
  ggplot(aes(x = K, y = value)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ metric, scales = "free_y") +
  scale_x_continuous(breaks = searchk_results$K) +
  labs(x = "Number of topics (k)", y = NULL) +
  theme_minimal()

# Save plot for use in thesis
ggsave(here::here("outputs", "figures", "searchK_diagnostics_combined.png"),
       combined_plot, dpi = 300, width = 10, height = 7)

# coherence vs exclusivity per k, looking for k that are not beaten on both
tradeoff_plot <- ggplot(searchk_results, aes(x = semantic_coherence, y = exclusivity, label = K)) +
  geom_point() +
  geom_text(vjust = -0.8) +
  labs(x = "Semantic coherence", y = "Exclusivity") +
  theme_minimal()

# potential second figure for the thesis
ggsave(here::here("outputs", "figures", "coherence_exclusivity_tradeoff.png"),
       tradeoff_plot, dpi = 300, width = 7, height = 5)

# to know when done
print("----END SCRIPT 03B_PLOT_SEARCHK_DIAGNOSTICS----")