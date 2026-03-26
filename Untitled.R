library(jsonlite)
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

#