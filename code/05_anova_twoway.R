# code/05_anova_twoway.R
library(tidyverse); library(car); library(broom); library(ggpubr); library(rstatix)

df <- read_csv("data/google_play_cleaned.csv")

# Use top 4-6 categories
top_cats <- df %>% count(Category) %>% arrange(desc(n)) %>% slice(1:6) %>% pull(Category)
df2 <- df %>% filter(Category %in% top_cats & !is.na(ContentRating) & !is.na(Installs_num))

# Transform response
df2 <- df2 %>% mutate(logInstalls = log1p(Installs_num), Category = factor(Category), ContentRating = factor(ContentRating))

# Fit two-way ANOVA with interaction
mod2 <- aov(logInstalls ~ Category * ContentRating, data = df2)
summary(mod2)
capture.output(summary(mod2), file="results/aov_twoway_summary.txt")

# Interaction plot
png("figs/interaction_cat_content_loginstalls.png", width=1000, height=600)
interaction.plot(df2$Category, df2$ContentRating, df2$logInstalls, legend = TRUE, xlab="Category", ylab="Mean log(Installs)")
dev.off()

# Post-hoc: simple effects using pairwise t-tests with p-adjustment
pw <- df2 %>% group_by(Category) %>% pairwise_t_test(logInstalls ~ ContentRating, p.adjust.method = "BH")
write_csv(pw, "results/pairwise_content_by_category.csv")

# Check residuals
png("figs/twoway_resid_qq.png", width=800, height=600)
qqnorm(resid(mod2)); qqline(resid(mod2))
dev.off()

