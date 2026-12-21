# install.packages("psych")
# install.packages("GPArotation")

library(tidyverse)
library(readxl)
library(psych)          # tetrachoric correlations and factor analysis (oblimin needs GPArotation installed)

here::i_am("src/05a_group_experiential_qualities.R")

set.seed(1234) # parallel analysis compares with random data, so same result every run

# test if the 12 qualities form groups with tetrachoric correlations (dr knox's suggestion), before the regression

# the 12 statements about the contact (Tel_05), in answer-code order, max 3 could be ticked
quality_cols <- c("ADVENTURE", "PART", "FREEDOM", "COURAGE", "STRENGTH", "SPECIAL",
                  "SAFETY", "ORDER", "FRIEND", "CARE", "SENSUAL", "FUN")

# exclusion list from the quality screen in 01b
excluded_quality_screen <- read_csv(here::here("outputs", "tables", "excluded_quality_screen.csv"),
                                    col_types = cols(RecordNo = col_character()))

telco <- read_excel(here::here("data", "raw", "2410_GER_Telco.xlsx"), sheet = "Sheet1") %>%
  filter(!is.na(RecordNo), EXCITE == "Ja") %>%
  mutate(RecordNo = as.character(RecordNo))
cat("Eligible respondents:", nrow(telco), "\n")

telco <- telco %>% filter(!RecordNo %in% excluded_quality_screen$RecordNo)
cat("After the quality screen (01b):", nrow(telco), "\n")

# don't know / no answer on the qualities = missing, not "none of these"
telco <- telco %>% filter(EMODK != "Yes")
cat("After removing 'don't know' on the qualities:", nrow(telco), "\n")

# yes/no to 1/0 and count how many qualities each person ticked
qualities <- telco %>%
  transmute(RecordNo, across(all_of(quality_cols), ~ as.integer(.x == "Yes"))) %>%
  mutate(n_picks = rowSums(across(all_of(quality_cols))))

# how often people hit the max of 3, which pushes items to look negatively related
qualities %>%
  count(n_picks) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print()

# 0 picks says nothing about which qualities go together, so they are left out of this check only
check_items <- qualities %>%
  filter(n_picks > 0) %>%
  select(all_of(quality_cols))
cat("Left out of the check (0 picks):", sum(qualities$n_picks == 0), "\n")
cat("Check sample:", nrow(check_items), "\n")

# tetrachoric matrix because it assumes a hidden sliding scale behind each tick to account for th 0/1 items
# tetrachoric() smooths the matrix itself when it is not positive definite and gives a warning then
tet_matrix <- tetrachoric(check_items)$rho
print(round(tet_matrix, 2))
# upper.tri = only the part above the diagonal, so every pair counted once and the 1s of a quality with itself left out
cat("Average tetrachoric r over all pairs:", round(mean(tet_matrix[upper.tri(tet_matrix)]), 2), "\n")

# number of factors the data support, then one factor analysis to see if real groups come out
# plot = FALSE: the scree plot is not used, the number of factors stays the same
parallel <- fa.parallel(check_items, cor = "tet", fa = "fa")
quality_fa <- fa(tet_matrix, nfactors = parallel$nfact, n.obs = nrow(check_items), rotate = "oblimin", fm = "minres")
print(quality_fa$loadings, cutoff = 0.30, sort = TRUE)

# per quality: how often ticked, the quality it goes together with most, and its highest loading
# a quality that has no clear partner and loads on nothing (or only on its own factor) can't be grouped
# one round per quality, adds one row to the table each time
quality_check_items <- tibble()
for (i in 1:length(quality_cols)) {
  others <- tet_matrix[i, -i]   # correlations with the other 11 qualities (-i leaves the quality itself out)
  quality_check_items <- bind_rows(quality_check_items, tibble(
    quality         = quality_cols[i],
    pct_ticked      = round(100 * mean(check_items[[i]]), 1),
    best_partner    = quality_cols[-i][which.max(others)],
    best_partner_r  = round(max(others), 2),
    highest_loading = round(max(abs(quality_fa$loadings[i, ])), 2)
  ))
}
print(quality_check_items)

# for the appendix: correlation matrix, all loadings (no cutoff) and variance explained per factor
fa_tetrachoric_matrix <- as.data.frame(round(tet_matrix, 2)) %>% rownames_to_column("quality")
fa_loadings <- as.data.frame(round(unclass(quality_fa$loadings), 2)) %>% rownames_to_column("quality")
fa_variance_explained <- as.data.frame(round(quality_fa$Vaccounted, 2)) %>% rownames_to_column("measure")

dir.create(here::here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
write_csv(quality_check_items, here::here("outputs", "tables", "quality_check_items.csv"))
write_csv(fa_tetrachoric_matrix, here::here("outputs", "tables", "fa_tetrachoric_matrix.csv"))
write_csv(fa_loadings, here::here("outputs", "tables", "fa_loadings.csv"))
write_csv(fa_variance_explained, here::here("outputs", "tables", "fa_variance_explained.csv"))

print("----END SCRIPT 05A_GROUP_EXPERIENTIAL_QUALITIES----")