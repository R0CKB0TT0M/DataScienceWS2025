# Minimal argument handling: use first argument as CSV path, default to "movies.csv"
args <- commandArgs(trailingOnly = TRUE)
csv_path <- if (length(args) >= 1 && nzchar(args[1])) args[1] else "movies.csv"

message(sprintf("Using CSV file: %s", csv_path))

# Read data
data <- read.csv(csv_path, stringsAsFactors = FALSE)

options(scipen = 999)

clean_currency <- function(vec) {
  values <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", vec)))
  values[is.na(values) | values <= 0] <- NA
  values
}

clean_numeric <- function(vec, drop_nonpositive = FALSE) {
  values <- suppressWarnings(as.numeric(vec))
  if (drop_nonpositive) {
    values[is.na(values) | values <= 0] <- NA
  }
  values
}

format_millions <- function(x) {
  if (length(x) == 0 || all(is.na(x))) {
    return("NA")
  }
  formatted <- formatC(x, format = "f", digits = 1, big.mark = ",")
  formatted[1]
}

report_correlation <- function(label, x, y, method = "pearson", min_pairs = 3) {
  pairs <- sum(!is.na(x) & !is.na(y))
  if (pairs >= min_pairs) {
    value <- cor(x, y, use = "complete.obs", method = method)
    message(sprintf("%s (%d pairs): %.3f", label, pairs, value))
  } else {
    message(sprintf("Not enough data for %s (need %d, have %d).", label, min_pairs, pairs))
  }
}

year_num <- suppressWarnings(as.integer(data$year))
votes_num <- clean_numeric(data$votes)
votes_for_boxplot <- votes_num
votes_for_boxplot[is.na(votes_for_boxplot) | votes_for_boxplot <= 0] <- NA
gross_clean <- clean_currency(data$gross)
budget_clean <- clean_currency(data$budget)
score_num <- clean_numeric(data$score)

# Prepare output directory for PNG charts
charts_dir <- file.path(dirname(csv_path), "charts")
if (!dir.exists(charts_dir)) {
  dir.create(charts_dir, recursive = TRUE)
}

# 1. Ratings count bar chart
sortedRating <- sort(table(data$rating), decreasing = TRUE)
png(file.path(charts_dir, "ratings_count.png"), width = 1100, height = 850)
rating_bar_positions <- barplot(
  sortedRating,
  main = "Movie Ratings Count",
  xlab = "",
  ylab = "Number of Movies",
  col = "skyblue",
  las = 2
)
text(
  x = rating_bar_positions,
  y = sortedRating,
  labels = sortedRating,
  pos = 3,
  cex = 0.9,
  offset = 0.3,
  xpd = TRUE
)
invisible(dev.off())

# 2. Genres count bar chart
sortedGenre <- sort(table(data$genre), decreasing = TRUE)
png(file.path(charts_dir, "genres_count.png"), width = 1100, height = 850)
genre_bar_positions <- barplot(
  sortedGenre,
  main = "Movie Genres Count",
  xlab = "",
  ylab = "Number of Movies",
  col = "skyblue",
  las = 2
)
text(
  x = genre_bar_positions,
  y = sortedGenre,
  labels = sortedGenre,
  pos = 3,
  cex = 0.9,
  offset = 0.3,
  xpd = TRUE
)
invisible(dev.off())

# Votes per movie per year boxplot
votes_df <- data.frame(
  year = year_num,
  votes = votes_for_boxplot,
  stringsAsFactors = FALSE
)
votes_df <- votes_df[!is.na(votes_df$year) & !is.na(votes_df$votes), , drop = FALSE]

png(file.path(charts_dir, "votes_boxplot.png"), width = 1100, height = 850)
if (nrow(votes_df) > 0) {
  year_factor <- factor(votes_df$year)
  boxplot(
    votes ~ year_factor,
    data = votes_df,
    log = "y",
    main = "Votes per Movie per Year",
    xlab = "Year",
    ylab = "Votes (log scale)",
    col = "mediumpurple",
    las = 2,
    axes = FALSE
  )
  axis(1, at = seq_along(levels(year_factor)), labels = levels(year_factor), las = 2)
  min_votes <- min(votes_df$votes, na.rm = TRUE)
  max_votes <- max(votes_df$votes, na.rm = TRUE)
  tick_values <- 10 ^ seq(floor(log10(min_votes)), ceiling(log10(max_votes)), by = 1)
  axis(2, at = tick_values, labels = format(tick_values, big.mark = ",", scientific = FALSE), las = 2)
  box()
} else {
  plot.new()
  text(0.5, 0.5, "No vote data available for boxplot.", cex = 1.5)
}
invisible(dev.off())

# Highest-grossing movie per year

gross_df <- data.frame(
  year = year_num,
  gross = gross_clean,
  name = data$name,
  stringsAsFactors = FALSE
)
gross_df <- gross_df[!is.na(gross_df$year) & !is.na(gross_df$gross), , drop = FALSE]

gross_plot_path <- file.path(charts_dir, "highest_grossing_per_year.png")
png(gross_plot_path, width = 2000, height = 1400)

if (nrow(gross_df) > 0) {
  top_list <- lapply(split(gross_df, gross_df$year), function(df_year) {
    df_year[which.max(df_year$gross), , drop = FALSE]
  })
  top_df <- do.call(rbind, top_list)
  top_df <- top_df[order(top_df$year), , drop = FALSE]
  gross_millions <- top_df$gross / 1e6
  trend_df <- data.frame(year = top_df$year, gross_millions = gross_millions)



  median_gross <- median(gross_millions, na.rm = TRUE)
  sd_gross <- if (length(gross_millions) > 1) sd(gross_millions, na.rm = TRUE) else NA_real_
  min_gross <- min(gross_millions, na.rm = TRUE)
  max_gross <- max(gross_millions, na.rm = TRUE)
  stats_lines <- c(
    sprintf("Years covered: %d", nrow(top_df)),
    sprintf("Median gross: $%sM", format_millions(median_gross)),
    if (is.na(sd_gross)) "Std dev: N/A" else sprintf("Std dev: $%sM", format_millions(sd_gross)),
    sprintf("Min gross: $%sM", format_millions(min_gross)),
    sprintf("Max gross: $%sM", format_millions(max_gross))
  )

  old_par <- par(no.readonly = TRUE)
  layout(matrix(c(1, 2), nrow = 1), widths = c(3, 1))
  par(mar = c(8, 5, 4, 2), cex.axis = 1.2, cex.lab = 1.3, cex.main = 1.5)
  bar_positions <- barplot(
    gross_millions,
    names.arg = top_df$year,
    main = "Highest-Grossing Movie per Year",
    xlab = "Year",
    ylab = "Gross (USD, millions)",
    col = "seagreen",
    las = 2
  )

  axis_y <- par("usr")[3]
  label_strings <- paste0(top_df$name, " (", sprintf("%.1f", gross_millions), "M)")
  label_offset <- strheight("M", cex = 1.5) * 1.0
  text(
    x = bar_positions,
    y = axis_y + label_offset,
    labels = label_strings,
    cex = 1.5,
    adj = c(0, 0),
    srt = 90,
    xpd = TRUE
  )


  fit <- lm(gross_millions ~ year, data = trend_df)
  predicted <- predict(fit, newdata = trend_df)
  lines(bar_positions, predicted, col = "darkred", lwd = 2)
  slope <- coef(fit)[2]
  intercept <- coef(fit)[1]
  stats_lines <- c(
    stats_lines,
    sprintf("Gross ≈ %.2f + %.3f × Year", intercept, slope)
  )
  legend(
    "topleft",
    legend = sprintf("Regression slope: %.3f mil/year", slope),
    col = "darkred",
    lty = 1,
    lwd = 2,
    bty = "n"
  )

  par(mar = c(2, 1, 4, 1))
  plot.new()
  title("Key Gross Stats", cex.main = 1.4)
  text(
    x = 0,
    y = seq(0.8, 0.2, length.out = length(stats_lines)),
    labels = stats_lines,
    adj = 0,
    cex = 2.0
  )
  layout(1)
  par(old_par)
} else {
  plot.new()
  text(0.5, 0.5, "No gross data available for chart.", cex = 1.5)
}


invisible(dev.off())

# Average gross per year chart
avg_gross_plot_path <- file.path(charts_dir, "average_gross_per_year.png")
png(avg_gross_plot_path, width = 2000, height = 1400)

if (nrow(gross_df) > 0) {
  avg_gross_df <- aggregate(gross ~ year, data = gross_df, FUN = function(x) mean(x, na.rm = TRUE))
  avg_gross_df <- avg_gross_df[order(avg_gross_df$year), , drop = FALSE]
  avg_millions <- avg_gross_df$gross / 1e6
  trend_avg_df <- data.frame(year = avg_gross_df$year, gross_millions = avg_millions)

  mean_gross <- mean(avg_millions, na.rm = TRUE)
  median_gross_avg <- median(avg_millions, na.rm = TRUE)
  sd_gross_avg <- if (length(avg_millions) > 1) sd(avg_millions, na.rm = TRUE) else NA_real_
  min_gross_avg <- min(avg_millions, na.rm = TRUE)
  max_gross_avg <- max(avg_millions, na.rm = TRUE)
  avg_stats_lines <- c(
    sprintf("Years covered: %d", nrow(avg_gross_df)),
    sprintf("Mean gross: $%sM", format_millions(mean_gross)),
    sprintf("Median gross: $%sM", format_millions(median_gross_avg)),
    if (is.na(sd_gross_avg)) "Std dev: N/A" else sprintf("Std dev: $%sM", format_millions(sd_gross_avg)),
    sprintf("Min gross: $%sM", format_millions(min_gross_avg)),
    sprintf("Max gross: $%sM", format_millions(max_gross_avg))
  )

  old_par <- par(no.readonly = TRUE)
  layout(matrix(c(1, 2), nrow = 1), widths = c(3, 1))
  par(mar = c(8, 5, 4, 2), cex.axis = 1.2, cex.lab = 1.3, cex.main = 1.5)
  bar_positions <- barplot(
    avg_millions,
    names.arg = avg_gross_df$year,
    main = "Average Movie Gross per Year",
    xlab = "Year",
    ylab = "Gross (USD, millions)",
    col = "steelblue",
    las = 2
  )
  text(
    x = bar_positions,
    y = avg_millions,
    labels = sprintf("%.1fM", avg_millions),
    pos = 3,
    cex = 1.3
  )

  if (nrow(trend_avg_df) >= 2) {
    fit_avg <- lm(gross_millions ~ year, data = trend_avg_df)
    predicted_avg <- predict(fit_avg, newdata = trend_avg_df)
    lines(bar_positions, predicted_avg, col = "darkred", lwd = 2)
    slope_avg <- coef(fit_avg)[2]
    intercept_avg <- coef(fit_avg)[1]
    avg_stats_lines <- c(
      avg_stats_lines,
      sprintf("Avg gross ≈ %.2f + %.3f × Year", intercept_avg, slope_avg)
    )
    legend(
      "topleft",
      legend = sprintf("Regression slope: %.3f mil/year", slope_avg),
      col = "darkred",
      lty = 1,
      lwd = 2,
      bty = "n"
    )
  }

  par(mar = c(2, 1, 4, 1))
  plot.new()
  title("Average Gross Stats", cex.main = 1.4)
  text(
    x = 0,
    y = seq(0.8, 0.2, length.out = length(avg_stats_lines)),
    labels = avg_stats_lines,
    adj = 0,
    cex = 2.0
  )
  layout(1)
  par(old_par)
} else {
  plot.new()
  text(0.5, 0.5, "No gross data available for average chart.", cex = 1.5)
}

invisible(dev.off())

# Budget vs Gross scatter plot

budget_gross_df <- data.frame(
  budget = budget_clean,
  gross = gross_clean,
  stringsAsFactors = FALSE
)
budget_gross_df <- budget_gross_df[!is.na(budget_gross_df$budget) & !is.na(budget_gross_df$gross), , drop = FALSE]

budget_vs_gross_path <- file.path(charts_dir, "budget_vs_gross.png")
png(budget_vs_gross_path, width = 1100, height = 850)
if (nrow(budget_gross_df) >= 3) {
  budget_millions <- budget_gross_df$budget / 1e6
  gross_millions_all <- budget_gross_df$gross / 1e6
  plot(
    budget_millions,
    gross_millions_all,
    main = "Budget vs Gross",
    xlab = "Budget (USD, millions)",
    ylab = "Gross (USD, millions)",
    pch = 19,
    col = rgb(0.2, 0.4, 0.8, 0.5)
  )
  fit_bg <- lm(gross_millions_all ~ budget_millions)
  abline(fit_bg, col = "darkred", lwd = 2)
  legend(
    "topleft",
    legend = sprintf("R-squared: %.3f", summary(fit_bg)$r.squared),
    bty = "n"
  )
} else {
  plot.new()
  text(0.5, 0.5, "Not enough budget/gross data for scatter plot.", cex = 1.2)
}
invisible(dev.off())

# Spearman scatter plot: score vs votes
score_vs_votes_df <- data.frame(
  score = score_num,
  votes = votes_num,
  stringsAsFactors = FALSE
)
score_vs_votes_df <- score_vs_votes_df[!is.na(score_vs_votes_df$score) & !is.na(score_vs_votes_df$votes), , drop = FALSE]

score_vs_votes_path <- file.path(charts_dir, "score_vs_votes.png")
png(score_vs_votes_path, width = 1100, height = 850)
if (nrow(score_vs_votes_df) >= 3) {
  plot(
    score_vs_votes_df$score,
    score_vs_votes_df$votes,
    main = "Score vs Votes (Spearman)",
    xlab = "Score",
    ylab = "Votes",
    pch = 19,
    col = rgb(0.8, 0.4, 0.2, 0.5)
  )
  lines(lowess(score_vs_votes_df$score, score_vs_votes_df$votes), col = "darkorange", lwd = 2)
  spearman_sv_val <- cor(score_vs_votes_df$score, score_vs_votes_df$votes, method = "spearman", use = "complete.obs")
  legend(
    "topleft",
    legend = sprintf("Spearman rho: %.3f", spearman_sv_val),
    bty = "n"
  )
} else {
  plot.new()
  text(0.5, 0.5, "Not enough score/votes data for scatter plot.", cex = 1.2)
}
invisible(dev.off())

# Spearman scatter plot: year vs gross
year_vs_gross_df <- data.frame(
  year = year_num,
  gross = gross_clean,
  stringsAsFactors = FALSE
)
year_vs_gross_df <- year_vs_gross_df[!is.na(year_vs_gross_df$year) & !is.na(year_vs_gross_df$gross), , drop = FALSE]

year_vs_gross_path <- file.path(charts_dir, "year_vs_gross.png")
png(year_vs_gross_path, width = 1100, height = 850)
if (nrow(year_vs_gross_df) >= 3) {
  gross_millions_year <- year_vs_gross_df$gross / 1e6
  plot(
    year_vs_gross_df$year,
    gross_millions_year,
    main = "Year vs Gross (Spearman)",
    xlab = "Year",
    ylab = "Gross (USD, millions)",
    pch = 19,
    col = rgb(0.2, 0.6, 0.8, 0.5)
  )
  lines(lowess(year_vs_gross_df$year, gross_millions_year), col = "darkorange", lwd = 2)
  spearman_yg_val <- cor(year_vs_gross_df$year, year_vs_gross_df$gross, method = "spearman", use = "complete.obs")
  legend(
    "topleft",
    legend = sprintf("Spearman rho: %.3f", spearman_yg_val),
    bty = "n"
  )
} else {
  plot.new()
  text(0.5, 0.5, "Not enough year/gross data for scatter plot.", cex = 1.2)
}
invisible(dev.off())

# Correlation diagnostics to understand linear vs. monotonic relationships in the CSV
budget_num <- budget_clean
gross_num <- gross_clean

report_correlation("Pearson (budget vs gross)", budget_num, gross_num, method = "pearson")
report_correlation("Spearman (score vs votes)", score_num, votes_num, method = "spearman")
report_correlation("Spearman (year vs gross)", year_num, gross_num, method = "spearman")

message(sprintf("Charts saved to %s", charts_dir))
