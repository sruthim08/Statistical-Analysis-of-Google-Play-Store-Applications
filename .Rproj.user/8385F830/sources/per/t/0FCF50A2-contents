# code/01_data_cleaning.R
library(tidyverse); library(readr)
source("code/helper_functions.R")

df_raw <- read_csv("data/raw_google_play.csv")

# Basic counts
n_total <- nrow(df_raw)

# Remove exact duplicates
df <- df_raw %>% distinct()

# Remove near-duplicates on App + Category (if any)
df <- df %>% distinct(App, Category, .keep_all = TRUE)

# Parse columns
df <- df %>%
  mutate(
    Rating = as.numeric(Rating),
    Reviews_num = as.numeric(Reviews),
    Installs_num = clean_installs(Installs),
    Price_num = as.numeric(gsub("[$]", "", Price)),
    Size_MB = parse_size_mb(Size),
    Category = as.factor(Category),
    ContentRating = as.factor(`Content Rating`),
    Type = as.factor(Type),
    logReviews = log1p(Reviews_num),
    logInstalls = log1p(Installs_num)
  )

# Missing value summary (report these in proposal/report)
missing_summary <- sapply(df %>% select(Rating, Reviews_num, Installs_num, Size_MB, Price_num), function(x) {
  c(count_na = sum(is.na(x)), pct_na = mean(is.na(x)))
})
print(missing_summary)

# Save cleaned
write_csv(df, "data/google_play_cleaned.csv")

