# code/helper_functions.R
library(tidyverse)

clean_installs <- function(x) {
  # convert strings like "1,000+" -> 1000 (lower-bound approach)
  x <- gsub("\\+", "", x)
  x <- gsub(",", "", x)
  as.numeric(ifelse(x == "Free" | x == "0" | x == "", NA, x))
}

parse_size_mb <- function(size_col) {
  # Convert strings like "15M", "1.2k", "Varies with device" to MB (numeric)
  s <- size_col
  s <- ifelse(s == "Varies with device", NA, s)
  s_num <- case_when(
    grepl("M$", s) ~ as.numeric(gsub("M","", s)),
    grepl("k$", s) ~ as.numeric(gsub("k","", s))/1024,
    TRUE ~ NA_real_
  )
  s_num
}
