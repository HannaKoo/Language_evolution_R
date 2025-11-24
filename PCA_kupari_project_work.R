# -----------------------------
# Kupari Course Project
# Clean Grambank 10 languages × 20 features
# 23 Nov 2025
# -----------------------------

# Libraries
library(rcldf)
library(tidyverse)
library(rgrambank)

# Output directory
dir <- "output/processed_data/"
if (!dir.exists(dir)) dir.create(dir)

# Load Grambank if not already loaded
if (!exists("GB")) {
  GB <- rcldf::cldf(
    mdpath = "https://zenodo.org/records/7740140/files/grambank/grambank-v1.0.zip"
  )
}

# 10 hand-picked languages
my_languages <- c(
  "esto1258", "finn1318", "stan1293", "lati1261", "swed1254", "ital1282",
  "icel1247", "anci1242", "mode1248", "stan1290"
)

# 20 hand-picked features
my_features <- c(
  "GB020", "GB021", "GB022", "GB023", "GB030",
  "GB042", "GB043", "GB044", "GB046", "GB057",
  "GB058", "GB074", "GB075", "GB111", "GB119",
  "GB126", "GB137", "GB138", "GB130", "GB131"
)

# -----------------------------
# Clean filtering
# -----------------------------
GB_filtered_clean <- GB$tables$ValueTable %>%
  filter(Language_ID %in% my_languages,
         Parameter_ID %in% my_features) %>%   # keep only 20 features
  select(Language_ID, Parameter_ID, Value) %>% # only essential columns
  filter(!is.na(Language_ID), !is.na(Parameter_ID), !is.na(Value)) %>%
  distinct()

# Confirm
cat("Number of unique languages:", length(unique(GB_filtered_clean$Language_ID)), "\n")
cat("Number of unique features:", length(unique(GB_filtered_clean$Parameter_ID)), "\n")

# -----------------------------
# Save clean table
# -----------------------------
output_file <- file.path(dir, "GB_filtered_languages_features.tsv")
write_tsv(GB_filtered_clean, output_file)
cat("Clean filtered table saved to:", output_file, "\n")

# -----------------------------
# Optional: inspect table
# -----------------------------
# View(GB_filtered_clean)
head(GB_filtered_clean, 20)
