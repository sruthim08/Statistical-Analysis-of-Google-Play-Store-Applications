# code/04_anova_oneway.R
library(tidyverse); library(car); library(broom); library(multcomp)

df <- read_csv("data/google_play_cleaned.csv") %>% filter(!is.na(Rating))

# Keep categories with enough n; others -> Other
cat_counts <- df %>% count(Category) %>% arrange(desc(n))
top_cats <- cat_counts %>% slice(1:10) %>% pull(Category)
df_aov <- df %>% mutate(Category2 = ifelse(Category %in% top_cats, as.character(Category), "Other")) %>% mutate(Category2 = factor(Category2))

# Check homogeneity (Levene)
levene_test <- car::leveneTest(Rating ~ Category2, data = df_aov)
capture.output(levene_test, file = "results/levene_rating_cat2.txt")

# If homogeneity violated, use Welch
aov_res <- aov(Rating ~ Category2, data = df_aov)
summary(aov_res)
capture.output(summary(aov_res), file="results/aov_rating_cat2_summary.txt")

# Post-hoc Tukey
tuk <- TukeyHSD(aov_res)
capture.output(tuk, file="results/tukey_aov.txt")

# Effect size (eta squared)
library(rstatix)
eta2 <- anova_test(data=df_aov, dv = Rating, between = Category2)
capture.output(eta2, file="results/eta2_rating_cat2.txt")

