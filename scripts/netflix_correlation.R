# ============================================================
# IDA PROJECT: NETFLIX CORRELATION ANALYSIS
# Cleaned and organized version
# ============================================================
# This script preserves the existing analysis and final outputs.
# It removes duplicate calculations and temporary debugging code.
# Run from the project root directory (IDA_Netflix_Correlation).
# ============================================================

# ------------------------------------------------------------
# STEP 1: DATA IMPORT AND INITIAL INSPECTION
# ------------------------------------------------------------

netflix_raw <- read.csv(
  "dataset/n_movies.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("\n--- DATASET OVERVIEW ---\n")
cat("Dimensions:", nrow(netflix_raw), "rows x", ncol(netflix_raw), "columns\n")
cat("Columns:")
print(names(netflix_raw))
cat("\nRating summary:\n")
print(summary(netflix_raw$rating))
cat("\nMissing values by column:\n")
print(colSums(is.na(netflix_raw)))
cat("Duplicate records:", sum(duplicated(netflix_raw)), "\n")

# Count blank character values before cleaning.
blank_counts <- sapply(netflix_raw, function(x) {
  if (is.character(x)) sum(trimws(x) == "", na.rm = TRUE) else 0
})
cat("Blank character values by column:\n")
print(blank_counts)

# ------------------------------------------------------------
# STEP 2: DATA CLEANING AND PREPROCESSING
# ------------------------------------------------------------

netflix_clean <- netflix_raw

# Trim whitespace and convert blank character values to NA.
for (col in names(netflix_clean)) {
  if (is.character(netflix_clean[[col]])) {
    netflix_clean[[col]] <- trimws(netflix_clean[[col]])
    netflix_clean[[col]][netflix_clean[[col]] == ""] <- NA
  }
}

# Remove duplicate rows.
netflix_clean <- unique(netflix_clean)

# Extract a four-digit release year.
year_text <- as.character(netflix_clean$year)
year_match <- regexpr("[0-9]{4}", year_text)
netflix_clean$release_year <- as.numeric(ifelse(
  year_match > 0,
  regmatches(year_text, year_match),
  NA
))

# Convert duration to a numeric value.
duration_text <- as.character(netflix_clean$duration)
duration_value <- gsub("[^0-9]", "", duration_text)
netflix_clean$duration_value <- as.numeric(ifelse(
  duration_value == "", NA, duration_value
))

# Convert votes to numeric after removing thousands separators.
votes_text <- gsub(",", "", as.character(netflix_clean$votes))
netflix_clean$votes_numeric <- as.numeric(votes_text)

# Standardize spacing in genre names.
netflix_clean$genre <- gsub(",\\s*", ", ", netflix_clean$genre)

cat("\n--- PREPROCESSING SUMMARY ---\n")
cat("Cleaned dataset dimensions:", dim(netflix_clean), "\n")
cat("Missing values after preprocessing (before star extraction):\n")
print(colSums(is.na(netflix_clean)))

# ------------------------------------------------------------
# STEP 3: FINAL STAR COUNT EXTRACTION AND VALIDATION
# ------------------------------------------------------------
# The source stars field contains string representations of Python lists.
# Items may use either single or double quotes. Director names and the
# 'Stars:' marker must not be counted as actors.

parse_star_items <- function(x) {
  item_pattern <- "'((?:[^'\\\\]|\\\\.)*)'|\"((?:[^\"\\\\]|\\\\.)*)\""
  hits <- regmatches(x, gregexpr(item_pattern, x, perl = TRUE))[[1]]
  if (length(hits) == 0) return(character(0))

  items <- substr(hits, 2, nchar(hits) - 1)
  items <- gsub("\\\\'", "'", items)
  items <- gsub("\\\\\"", "\"", items)        # unescape \"  -> "
  items <- gsub("[[:space:]]+", " ", items)
  items <- trimws(items)
  items <- sub("[,[:space:]]+$", "", items)
  items <- sub("^[,[:space:]]+", "", items)
  items
}

extract_star_names <- function(x) {
  if (is.na(x) || trimws(x) == "") return(character(0))

  items <- parse_star_items(x)
  is_star_marker <- grepl("^stars?:?$", items, ignore.case = TRUE)
  is_director_marker <- grepl("^directors?:?$", items, ignore.case = TRUE)
  is_separator <- !grepl("[[:alnum:]]", items)

  if (any(is_star_marker)) {
    first_marker <- which(is_star_marker)[1]
    keep <- seq_along(items) > first_marker
    items <- items[keep]
    is_star_marker <- is_star_marker[keep]
    is_director_marker <- is_director_marker[keep]
    is_separator <- is_separator[keep]
  } else if (any(grepl("^\\|$", items))) {
    last_bar <- max(which(grepl("^\\|$", items)))
    keep <- seq_along(items) > last_bar
    items <- items[keep]
    is_star_marker <- is_star_marker[keep]
    is_director_marker <- is_director_marker[keep]
    is_separator <- is_separator[keep]
  }

  items <- items[!(is_star_marker | is_director_marker | is_separator)]
  items[!duplicated(tolower(items))]
}

extract_star_count <- function(x) {
  actor_count <- length(extract_star_names(x))
  if (actor_count == 0) NA_integer_ else as.integer(actor_count)
}

netflix_clean$star_count <- vapply(
  netflix_clean$stars,
  extract_star_count,
  integer(1),
  USE.NAMES = FALSE
)

cat("\n--- STAR COUNT VALIDATION ---\n")
cat("Total records:", nrow(netflix_clean), "\n")
cat("Star count distribution:\n")
print(table(netflix_clean$star_count, useNA = "ifany"))
cat("Missing star counts:", sum(is.na(netflix_clean$star_count)), "\n")

# Confirm known examples used while validating the parser.
known_test_rows <- rbind(
  netflix_clean[netflix_clean$title == "Blonde", c("title", "star_count")],
  netflix_clean[grepl("Girlfriend Who Didn't Exist", netflix_clean$title, fixed = TRUE),
                c("title", "star_count")],
  netflix_clean[netflix_clean$title == "Untold Volume 2", c("title", "star_count")]
)
cat("\nKnown test records:\n")
print(known_test_rows)

cat("\nManti Te'o records:\n")
print(netflix_clean[
  grepl("Manti Te'o", netflix_clean$stars, fixed = TRUE),
  c("title", "stars", "star_count")
])

# Empty source lists explain the missing star counts; unexpected NAs should be 0.
unexpected_na <- is.na(netflix_clean$star_count) &
  !is.na(netflix_clean$stars) &
  !grepl("^\\[\\s*\\]$", trimws(netflix_clean$stars))
cat("Unexpected missing star counts:", sum(unexpected_na), "\n")
cat("Records with 6 or more credited stars (review check):\n")
print(netflix_clean[
  !is.na(netflix_clean$star_count) & netflix_clean$star_count >= 6,
  c("title", "stars", "star_count")
])

# Save the cleaned dataset only after the corrected star counts are calculated.
write.csv(netflix_clean, "dataset/netflix_clean.csv", row.names = FALSE)
cat("Cleaned dataset saved: dataset/netflix_clean.csv\n")

# ------------------------------------------------------------
# STEP 4: MISSING-VALUE AUDIT AND DATA AVAILABILITY
# ------------------------------------------------------------

missing_rows <- netflix_clean[
  is.na(netflix_clean$star_count),
  c("title", "stars", "star_count")
]

cat("\n--- MISSING STAR COUNT AUDIT ---\n")
cat("Total records:", nrow(netflix_clean), "\n")
cat("Missing star counts:", sum(is.na(netflix_clean$star_count)), "\n")
cat("Original stars is NA:", sum(is.na(missing_rows$stars)), "\n")
cat("Original stars is blank:", sum(
  !is.na(missing_rows$stars) & trimws(missing_rows$stars) == ""
), "\n")
cat("Original stars is an empty list:", sum(
  !is.na(missing_rows$stars) &
    grepl("^\\[\\s*\\]$", trimws(missing_rows$stars))
), "\n")
cat("Unexpected extraction failures:", sum(unexpected_na), "\n")
cat("Sample records with missing star counts:\n")
print(head(missing_rows, 20))

cat("\n--- CORRELATION DATA AVAILABILITY ---\n")
cat("Missing rating:", sum(is.na(netflix_clean$rating)), "\n")
cat("Missing both star_count and rating:", sum(
  is.na(netflix_clean$star_count) & is.na(netflix_clean$rating)
), "\n")
cat("Valid correlation records:", sum(complete.cases(
  netflix_clean[, c("star_count", "rating")]
)), "\n")

# ------------------------------------------------------------
# STEP 5: GENRE-WISE RATING ANALYSIS
# ------------------------------------------------------------

genre_data <- netflix_clean[
  !is.na(netflix_clean$genre) & !is.na(netflix_clean$rating),
  c("title", "genre", "rating")
]

genre_list <- strsplit(genre_data$genre, ",\\s*")
genre_expanded <- do.call(rbind, lapply(seq_along(genre_list), function(i) {
  current_genres <- unique(trimws(genre_list[[i]]))
  current_genres <- current_genres[current_genres != ""]
  data.frame(
    title = genre_data$title[i],
    genre = current_genres,
    rating = genre_data$rating[i]
  )
}))

genre_avg <- aggregate(rating ~ genre, data = genre_expanded, FUN = mean)
genre_count <- aggregate(rating ~ genre, data = genre_expanded, FUN = length)
names(genre_count)[2] <- "movie_count"

genre_analysis <- merge(genre_avg, genre_count, by = "genre")
names(genre_analysis)[2] <- "average_rating"
genre_analysis <- genre_analysis[order(-genre_analysis$average_rating), ]

cat("\n--- GENRE-WISE RATING ANALYSIS ---\n")
print(genre_analysis, row.names = FALSE)

highest_genre <- genre_analysis[1, ]
lowest_genre <- genre_analysis[nrow(genre_analysis), ]
cat("\nHighest-rated genre:\n")
print(highest_genre)
cat("\nLowest-rated genre:\n")
print(lowest_genre)

write.csv(genre_analysis, "dataset/genre_analysis.csv", row.names = FALSE)
cat("Genre analysis saved: dataset/genre_analysis.csv\n")

# ------------------------------------------------------------
# STEP 6: GENRE-WISE RATING BAR CHART
# ------------------------------------------------------------

if (!dir.exists("plots")) dir.create("plots", recursive = TRUE)

png("plots/genre_average_ratings.png", width = 1200, height = 800)
par(mar = c(10, 5, 4, 2))
barplot(
  genre_analysis$average_rating,
  names.arg = genre_analysis$genre,
  col = "steelblue",
  las = 2,
  cex.names = 0.8,
  ylim = c(0, 10),
  main = "Average Netflix Movie Rating by Genre",
  xlab = "Genre",
  ylab = "Average Rating",
  border = NA
)
abline(h = seq(0, 10, 1), col = "gray85", lty = 2)
dev.off()
cat("Genre graph saved: plots/genre_average_ratings.png\n")

# ------------------------------------------------------------
# STEP 7: PREPARE DATA FOR CORRELATION
# ------------------------------------------------------------

correlation_data <- netflix_clean[
  complete.cases(netflix_clean[, c("star_count", "rating")]),
  c("title", "star_count", "rating")
]

cat("\n--- CORRELATION DATASET ---\n")
cat("Valid observations:", nrow(correlation_data), "\n")
cat("Excluded observations:", nrow(netflix_clean) - nrow(correlation_data), "\n")
cat("Star count distribution in correlation data:\n")
print(table(correlation_data$star_count))
cat("Star count summary:\n")
print(summary(correlation_data$star_count))
cat("Rating summary:\n")
print(summary(correlation_data$rating))

# ------------------------------------------------------------
# STEP 8: PEARSON CORRELATION AND SIGNIFICANCE TEST
# ------------------------------------------------------------

correlation_result <- cor.test(
  correlation_data$star_count,
  correlation_data$rating,
  method = "pearson",
  alternative = "two.sided",
  conf.level = 0.95
)

r_value <- as.numeric(correlation_result$estimate)
n <- nrow(correlation_data)
df <- n - 2
alpha <- 0.05

t_statistic <- r_value * sqrt(df / (1 - r_value^2))
t_critical <- qt(1 - alpha / 2, df)
p_value <- correlation_result$p.value
p_manual <- 2 * pt(-abs(t_statistic), df)
r_squared <- r_value^2

cat("\n========== FINAL STATISTICAL RESULTS ==========\n")
cat("Valid observations      :", n, "\n")
cat("Degrees of freedom      :", df, "\n")
cat("Pearson r               :", r_value, "\n")
cat("95% CI for r            :", correlation_result$conf.int[1], "to",
    correlation_result$conf.int[2], "\n")
cat("t-statistic (manual)    :", t_statistic, "\n")
cat("t-statistic (cor.test)  :", as.numeric(correlation_result$statistic), "\n")
cat("Critical t (alpha=0.05) :", t_critical, "\n")
cat("p-value (cor.test)      :", p_value, "\n")
cat("p-value (manual)        :", p_manual, "\n")
cat("R-squared               :", r_squared, "\n")
cat("Variation explained     :", round(r_squared * 100, 4), "%\n")
cat("Variation unexplained   :", round(100 - r_squared * 100, 4), "%\n")

if (abs(t_statistic) > t_critical && p_value < alpha) {
  decision <- "Reject H0 (significant correlation)"
} else {
  decision <- "Fail to reject H0 (no significant correlation)"
}
cat("Decision                :", decision, "\n")

# Descriptive interpretation of the correlation coefficient.
if (r_value > 0) {
  cat("Direction               : Positive correlation\n")
} else if (r_value < 0) {
  cat("Direction               : Negative correlation\n")
} else {
  cat("Direction               : No linear correlation\n")
}

if (abs(r_value) < 0.3) {
  cat("Strength                : Weak correlation\n")
} else if (abs(r_value) < 0.7) {
  cat("Strength                : Moderate correlation\n")
} else {
  cat("Strength                : Strong correlation\n")
}

# ------------------------------------------------------------
# STEP 9: CORRELATION SCATTER PLOT
# ------------------------------------------------------------
# Jitter separates overlapping points because star_count is an integer
# with only a small number of distinct values. Green diamonds show group means.

set.seed(123)
png("plots/star_count_vs_rating.png", width = 1200, height = 800)
plot(
  jitter(correlation_data$star_count, amount = 0.15),
  correlation_data$rating,
  main = "Relationship Between Star Count and Movie Rating",
  xlab = "Number of Stars (Actors)",
  ylab = "Movie Rating (IMDb)",
  pch = 19,
  col = rgb(70, 130, 180, 80, maxColorValue = 255),
  cex = 0.6,
  xaxt = "n"
)
axis(1, at = sort(unique(correlation_data$star_count)))
abline(lm(rating ~ star_count, data = correlation_data), col = "red", lwd = 2)
group_means <- aggregate(rating ~ star_count, data = correlation_data, FUN = mean)
points(group_means$star_count, group_means$rating,
       pch = 18, cex = 2.5, col = "darkgreen")
legend(
  "bottomright",
  legend = c(
    paste("Pearson r =", round(r_value, 4)),
    "Regression line",
    "Mean rating per star count"
  ),
  col = c(NA, "red", "darkgreen"),
  lty = c(NA, 1, NA),
  pch = c(NA, NA, 18),
  lwd = c(NA, 2, NA),
  bty = "n"
)
dev.off()
cat("Correlation graph saved: plots/star_count_vs_rating.png\n")

# ------------------------------------------------------------
# STEP 10: FINAL OUTPUT AND FILE VALIDATION
# ------------------------------------------------------------

cat("\n--- FINAL DATASET SUMMARY ---\n")
cat("Rows:", nrow(netflix_clean), "\n")
cat("Columns:", ncol(netflix_clean), "\n")
cat("Missing star_count:", sum(is.na(netflix_clean$star_count)), "\n")
cat("Missing rating:", sum(is.na(netflix_clean$rating)), "\n")
cat("Valid correlation records:", nrow(correlation_data), "\n")

cat("\n--- OUTPUT FILE CHECK ---\n")
output_files <- c(
  "dataset/netflix_clean.csv",
  "dataset/genre_analysis.csv",
  "plots/genre_average_ratings.png",
  "plots/star_count_vs_rating.png"
)
print(data.frame(
  file = output_files,
  exists = file.exists(output_files),
  row.names = NULL
))

# Re-read the exported CSV to verify that it is readable and retains
# the expected dimensions and star-count distribution.
final_data <- read.csv("dataset/netflix_clean.csv", stringsAsFactors = FALSE)
cat("\nExported CSV dimensions:", nrow(final_data), "rows x",
    ncol(final_data), "columns\n")
cat("Exported star_count distribution:\n")
print(table(final_data$star_count, useNA = "ifany"))

cat("\nAnalysis script completed.\n")
