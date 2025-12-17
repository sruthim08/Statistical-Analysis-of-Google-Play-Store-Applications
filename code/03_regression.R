# code/03_regression.R
library(tidyverse); library(car); library(broom); library(ggpubr)

df <- read_csv("data/google_play_cleaned.csv") %>% filter(!is.na(Rating))

# Select predictors and handle NAs
df_reg <- df %>% select(Rating, logReviews, logInstalls, Size_MB, Price_num, Type) %>% na.omit()

# Fit model
mod1 <- lm(Rating ~ logReviews + logInstalls + Size_MB + Price_num + Type, data = df_reg)
summary(mod1)
capture.output(summary(mod1), file="results/mod1_summary.txt")

# Diagnostics plots
png("figs/reg_diagnostics.png", width=1200, height=800)
par(mfrow=c(2,2))
plot(mod1)
dev.off()

# Check multicollinearity
vif_vals <- vif(mod1)
write.csv(as.data.frame(vif_vals), "results/mod1_vif.csv")

# Residual check: Shapiro on residuals (note: large n may make this sensitive)
shapiro_res <- shapiro.test(residuals(mod1) %>% sample(5000, replace=FALSE))
capture.output(shapiro_res, file="results/mod1_shapiro.txt")

# Partial effects: tidy
tidy_mod1 <- broom::tidy(mod1)
write_csv(tidy_mod1, "results/mod1_tidy.csv")
