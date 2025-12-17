# code/02_eda.R
library(tidyverse); library(ggpubr)

df <- read_csv("data/google_play_cleaned.csv")

# Basic summaries
summary_stats <- df %>% summarise(
  n = n(),
  mean_rating = mean(Rating, na.rm=TRUE),
  sd_rating = sd(Rating, na.rm=TRUE),
  median_reviews = median(Reviews_num, na.rm=TRUE),
  median_installs = median(Installs_num, na.rm=TRUE)
)
print(summary_stats)

# Histogram Rating
p1 <- ggplot(df, aes(x=Rating)) + geom_histogram(bins=30) + ggtitle("Distribution of Ratings")
ggsave("figs/hist_rating.png", p1, width=7, height=4)

# Boxplot Rating by Type
p2 <- ggplot(df %>% filter(!is.na(Type)), aes(x=Type, y=Rating)) + geom_boxplot() + ggtitle("Rating by Type (Free vs Paid)")
ggsave("figs/box_rating_type.png", p2, width=7, height=5)

# Scatterplot Rating vs logReviews
p3 <- ggplot(df, aes(x=logReviews, y=Rating)) + geom_point(alpha=0.3) + geom_smooth(method="lm")
ggsave("figs/score_vs_logreviews.png", p3, width=7, height=5)

# Boxplots of Rating by top categories
top_cats <- df %>% count(Category, sort=TRUE) %>% slice(1:10) %>% pull(Category)
p4 <- ggplot(df %>% filter(Category %in% top_cats), aes(x=reorder(Category, Rating, FUN=median), y=Rating)) +
  geom_boxplot() + coord_flip() + ggtitle("Rating by Top 10 Categories")
ggsave("figs/box_rating_cat_top10.png", p4, width=8, height=6)

