library(jsonlite)
library(rstatix)
library(dplyr)
library(stringr)

# ── 1. Load ──────────────────────────────────────────────────────────────────
json_text <- paste(readLines("/Users/Ruitao/MH3511/MH3511 project/games.json", encoding = "UTF-8", warn = FALSE), 
                   collapse = "\n")
raw <- fromJSON(json_text, simplifyVector = FALSE)

# Convert to a flat data frame (one row per game)
total <- length(raw)

games <- lapply(seq_along(raw), function(i) {
  id <- names(raw)[i]
  g  <- raw[[id]]
  if (i %% 1000 == 0) cat("  Processing game", i, "of", total, "\n")
  # Flatten top-level scalar fields only
  data.frame(
    app_id               = id,
    name                 = g$name             %||% NA,
    release_date         = g$release_date     %||% NA,
    estimated_owners     = g$estimated_owners %||% NA,
    price                = as.numeric(g$price %||% NA),
    peak_ccu             = as.integer(g$peak_ccu %||% NA),
    required_age         = as.integer(g$required_age %||% NA),
    dlc_count            = as.integer(g$dlc_count %||% NA),
    windows              = as.logical(g$windows %||% NA),
    mac                  = as.logical(g$mac    %||% NA),
    linux                = as.logical(g$linux  %||% NA),
    metacritic_score     = as.integer(g$metacritic_score %||% NA),
    positive             = as.integer(g$positive %||% NA),
    negative             = as.integer(g$negative %||% NA),
    recommendations      = as.integer(g$recommendations %||% NA),
    average_playtime     = as.integer(g$average_playtime_forever %||% NA),
    median_playtime      = as.integer(g$median_playtime_forever  %||% NA),
    achievements         = as.integer(g$achievements %||% NA),
    # Primary genre = first element of genres list
    genre                = if (length(g$genres) > 0) g$genres[[1]] else NA,
    stringsAsFactors = FALSE
  )
}) |> bind_rows()

# Helper: return y if x is NULL
`%||%` <- function(x, y) if (is.null(x)) y else x


# ── 2. Compute outcome variable ───────────────────────────────────────────────
games <- games |>
  mutate(
    total_reviews = positive + negative,
    review_ratio  = positive / total_reviews
  )


# ── 3. Remove unreliable reviews (< 10 total votes) ──────────────────────────
cat("Before review filter:", nrow(games), "\n")
games <- games |> filter(total_reviews >= 10)
cat("After review filter:", nrow(games), "\n")


# ── 4. Remove missing names ───────────────────────────────────────────────────
games <- games |> filter(!is.na(name) & name != "")


# ── 5. Split estimated_owners into numeric bounds ────────────────────────────
games <- games |>
  mutate(
    owners_low  = as.numeric(str_extract(estimated_owners, "^[0-9]+")),
    owners_high = as.numeric(str_extract(estimated_owners, "[0-9]+$")),
    owners_mid  = (owners_low + owners_high) / 2
  )


# ── 6. Create is_free flag, then handle price ────────────────────────────────
games <- games |>
  mutate(
    is_free    = price == 0,
    log_price  = ifelse(price > 0, log(price), NA)   # log only for paid games
  )


# ── 7. Handle metacritic_score (0 = no score, not truly zero) ────────────────
games <- games |>
  mutate(metacritic_score = ifelse(metacritic_score == 0, NA, metacritic_score))


# ── 8. Handle playtime (0 = no data recorded) ────────────────────────────────
games <- games |>
  mutate(
    average_playtime     = ifelse(average_playtime == 0, NA, average_playtime),
    log_avg_playtime     = log(average_playtime)   # NAs propagate naturally
  )


# ── 9. Clean up genre — keep top 6 only ──────────────────────────────────────
top_genres <- games |>
  filter(!is.na(genre)) |>
  count(genre, sort = TRUE) |>
  slice_head(n = 6) |>
  pull(genre)

games <- games |>
  mutate(genre = ifelse(genre %in% top_genres, genre, NA))

cat("Top genres retained:\n")
print(top_genres)


# ── 10. Parse release_date ────────────────────────────────────────────────────
games <- games |>
  mutate(release_date = as.Date(release_date, format = "%b %d, %Y"))


# ── 11. Final dataset summary ─────────────────────────────────────────────────
cat("\nFinal dataset dimensions:", nrow(games), "rows x", ncol(games), "cols\n")

# Variables kept for analysis
analysis_vars <- c("app_id", "name", "review_ratio", "price", "log_price",
                   "is_free", "average_playtime", "log_avg_playtime",
                   "metacritic_score", "genre", "windows", "mac", "linux",
                   "positive", "negative", "total_reviews", "peak_ccu",
                   "owners_mid", "release_date")

games_clean <- games |> select(all_of(analysis_vars))

cat("Variables retained for analysis:", ncol(games_clean), "\n")
glimpse(games_clean)

# split





library(ggplot2)

# ── 3.1 Main outcome: review_ratio ────────────────────────────────────────────
par(mfrow = c(1, 3))

# Raw distribution
hist(games_clean$review_ratio,
     main = "Histogram of review_ratio",
     xlab = "review_ratio", col = "lightblue")

# Check if logit transform helps (excludes 0 and 1)
games_clean$logit_review <- log(games_clean$review_ratio / 
                                  (1 - games_clean$review_ratio))
hist(games_clean$logit_review,
     main = "Histogram of logit(review_ratio)",
     xlab = "logit(review_ratio)", col = "lightblue")

boxplot(games_clean$logit_review,
        main = "Boxplot of logit(review_ratio)",
        ylab = "logit(review_ratio)")

par(mfrow = c(1, 1))
summary(games_clean$review_ratio)
summary(games_clean$logit_review)

# Remove extreme outliers from logit_review using IQR rule
Q1 <- quantile(games_clean$logit_review, 0.25, na.rm = TRUE)
Q3 <- quantile(games_clean$logit_review, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
games_clean <- games_clean |>
  filter(logit_review >= Q1 - 1.5 * IQR_val &
           logit_review <= Q3 + 1.5 * IQR_val)
cat("After removing logit_review outliers:", nrow(games_clean), "\n")


# ── 3.2.1 price (paid games only) ─────────────────────────────────────────────
paid <- games_clean |> filter(!is_free)

par(mfrow = c(1, 3))
hist(paid$price,
     main = "Histogram of price",
     xlab = "Price (USD)", col = "lightblue")
hist(paid$log_price,
     main = "Histogram of log(price)",
     xlab = "log(price)", col = "lightblue")
boxplot(paid$log_price,
        main = "Boxplot of log(price)",
        ylab = "log(price)")
par(mfrow = c(1, 1))

summary(paid$price)
summary(paid$log_price)

# Remove log_price outliers
Q1 <- quantile(paid$log_price, 0.25, na.rm = TRUE)
Q3 <- quantile(paid$log_price, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
paid <- paid |>
  filter(log_price >= Q1 - 1.5 * IQR_val &
           log_price <= Q3 + 1.5 * IQR_val)
cat("Paid games after price outlier removal:", nrow(paid), "\n")


# ── 3.2.2 average_playtime ────────────────────────────────────────────────────
playtime_data <- games_clean |> filter(!is.na(log_avg_playtime))

par(mfrow = c(1, 3))
hist(playtime_data$average_playtime,
     main = "Histogram of average_playtime",
     xlab = "Minutes", col = "lightblue")
hist(playtime_data$log_avg_playtime,
     main = "Histogram of log(average_playtime)",
     xlab = "log(minutes)", col = "lightblue")
boxplot(playtime_data$log_avg_playtime,
        main = "Boxplot of log(average_playtime)",
        ylab = "log(minutes)")
par(mfrow = c(1, 1))

summary(playtime_data$average_playtime)
summary(playtime_data$log_avg_playtime)

# Remove log_avg_playtime outliers
Q1 <- quantile(playtime_data$log_avg_playtime, 0.25, na.rm = TRUE)
Q3 <- quantile(playtime_data$log_avg_playtime, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
playtime_data <- playtime_data |>
  filter(log_avg_playtime >= Q1 - 1.5 * IQR_val &
           log_avg_playtime <= Q3 + 1.5 * IQR_val)
cat("Games after playtime outlier removal:", nrow(playtime_data), "\n")


# ── 3.2.3 metacritic_score ────────────────────────────────────────────────────
meta_data <- games_clean |> filter(!is.na(metacritic_score))

par(mfrow = c(1, 2))
hist(meta_data$metacritic_score,
     main = "Histogram of metacritic_score",
     xlab = "Score (0-100)", col = "lightblue")
boxplot(meta_data$metacritic_score,
        main = "Boxplot of metacritic_score",
        ylab = "Score")
par(mfrow = c(1, 1))

summary(meta_data$metacritic_score)
cat("Games with Metacritic scores:", nrow(meta_data), "\n")
# Note: no transform needed, roughly symmetric
# No outliers removed — scores are naturally bounded 0-100


# ── 3.3.1 genre ───────────────────────────────────────────────────────────────
genre_data <- games_clean |> filter(!is.na(genre))

barplot(table(genre_data$genre),
        main  = "Number of Games per Genre",
        xlab  = "Genre",
        ylab  = "Count",
        col   = "lightblue",
        las   = 2)

cat("Genre counts:\n")
print(table(genre_data$genre))


# ── 3.3.2 is_free ─────────────────────────────────────────────────────────────
barplot(table(games_clean$is_free),
        main   = "Free vs Paid Games",
        names.arg = c("Paid", "Free"),
        ylab   = "Count",
        col    = "lightblue")

cat("Free vs Paid counts:\n")
print(table(games_clean$is_free))


# ── 3.4 Final dataset summary ─────────────────────────────────────────────────
cat("\n--- Final Dataset Summary ---\n")
cat("Total games (main dataset):       ", nrow(games_clean), "\n")
cat("Games with playtime data:         ", nrow(playtime_data), "\n")
cat("Games with Metacritic scores:     ", nrow(meta_data), "\n")
cat("Paid games:                       ", nrow(paid), "\n")
cat("Variables retained for analysis:  ", ncol(games_clean), "\n\n")

cat("Transformations applied:\n")
cat("  - review_ratio -> logit(review_ratio)\n")
cat("  - price        -> log(price)          [paid games only]\n")
cat("  - avg_playtime -> log(avg_playtime)   [non-zero only]\n")
cat("  - metacritic_score: no transform      [bounded 0-100]\n")

 


