# Minimal argument handling: use first argument as CSV path, default to "movies.csv"
args <- commandArgs(trailingOnly = TRUE)
csv_path <- if (length(args) >= 1 && nzchar(args[1])) args[1] else "movies.csv"

message(sprintf("Using CSV file: %s", csv_path))

# Read data
data <- read.csv(csv_path, stringsAsFactors = FALSE)

options(scipen = 999)

year_num <- suppressWarnings(as.integer(data$year))
votes_num <- suppressWarnings(as.numeric(data$votes))
votes_for_boxplot <- votes_num
votes_for_boxplot[is.na(votes_for_boxplot) | votes_for_boxplot <= 0] <- NA

# Prepare output directory for PNG charts
charts_dir <- file.path(dirname(csv_path), "charts")
if (!dir.exists(charts_dir)) {
  dir.create(charts_dir, recursive = TRUE)
}

# 1. Ratings count bar chart
sortedRating <- sort(table(data$rating), decreasing = TRUE)
png(file.path(charts_dir, "ratings_count.png"), width = 1100, height = 850)
barplot(
  sortedRating,
  main = "Movie Ratings Count",
  xlab = "",
  ylab = "Number of Movies",
  col = "skyblue",
  las = 2
)
dev.off()

# 2. Genres count bar chart
sortedGenre <- sort(table(data$genre), decreasing = TRUE)
png(file.path(charts_dir, "genres_count.png"), width = 1100, height = 850)
barplot(
  sortedGenre,
  main = "Movie Genres Count",
  xlab = "",
  ylab = "Number of Movies",
  col = "skyblue",
  las = 2
)
dev.off()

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
dev.off()

# Highest-grossing movie per year
gross_clean <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", data$gross)))
gross_clean[is.na(gross_clean) | gross_clean <= 0] <- NA

gross_df <- data.frame(
  year = year_num,
  gross = gross_clean,
  name = data$name,
  stringsAsFactors = FALSE
)
gross_df <- gross_df[!is.na(gross_df$year) & !is.na(gross_df$gross), , drop = FALSE]

gross_plot_path <- file.path(charts_dir, "highest_grossing_per_year.png")
png(gross_plot_path, width = 1100, height = 850)

if (nrow(gross_df) > 0) {
  top_list <- lapply(split(gross_df, gross_df$year), function(df_year) {
    df_year[which.max(df_year$gross), , drop = FALSE]
  })
  top_df <- do.call(rbind, top_list)
  top_df <- top_df[order(top_df$year), , drop = FALSE]
  gross_millions <- top_df$gross / 1e6
  trend_df <- data.frame(year = top_df$year, gross_millions = gross_millions)

  format_millions <- function(x) {
    if (length(x) == 0 || all(is.na(x))) {
      return("NA")
    }
    formatted <- formatC(x, format = "f", digits = 1, big.mark = ",")
    formatted[1]
  }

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
  par(mar = c(8, 5, 4, 2))
  bar_positions <- barplot(
    gross_millions,
    names.arg = top_df$year,
    main = "Highest-Grossing Movie per Year",
    xlab = "Year",
    ylab = "Gross (USD, millions)",
    col = "seagreen",
    las = 2
  )
  text(
    bar_positions,
    gross_millions,
    labels = paste0(top_df$name, " (", sprintf("%.1f", gross_millions), "M)"),
    cex = 0.7,
    pos = 3,
    offset = 0.4,
    srt = 45,
    xpd = TRUE
  )
  fit <- lm(gross_millions ~ year, data = trend_df)
  predicted <- predict(fit, newdata = trend_df)
  lines(bar_positions, predicted, col = "darkred", lwd = 2)
  slope <- coef(fit)[2]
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
  title("Key Gross Stats")
  text(
    x = 0,
    y = seq(0.8, 0.2, length.out = length(stats_lines)),
    labels = stats_lines,
    adj = 0
  )
  layout(1)
  par(old_par)
} else {
  plot.new()
  text(0.5, 0.5, "No gross data available for chart.", cex = 1.5)
}


dev.off()

# Budget vs Gross scatter plot
budget_clean <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", data$budget)))
budget_clean[is.na(budget_clean) | budget_clean <= 0] <- NA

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
dev.off()

# Correlation diagnostics to understand linear vs. monotonic relationships in the CSV
score_num <- suppressWarnings(as.numeric(data$score))
budget_num <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", data$budget)))
budget_num[is.na(budget_num) | budget_num <= 0] <- NA
gross_num <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", data$gross)))
gross_num[is.na(gross_num) | gross_num <= 0] <- NA

# Pearson makes sense for two continuous financial metrics
pearson_pairs <- sum(!is.na(budget_num) & !is.na(gross_num))
if (pearson_pairs >= 3) {
  pearson_bg <- cor(budget_num, gross_num, use = "complete.obs", method = "pearson")
  message(sprintf("Pearson (budget vs gross, %d pairs): %.3f", pearson_pairs, pearson_bg))
} else {
  message("Not enough overlapping budget/gross data for Pearson correlation.")
}

# Spearman is better when the relationship is monotonic but not strictly linear
spearman_pairs <- sum(!is.na(score_num) & !is.na(votes_num))
if (spearman_pairs >= 3) {
  spearman_sv <- cor(score_num, votes_num, use = "complete.obs", method = "spearman")
  message(sprintf("Spearman (score vs votes, %d pairs): %.3f", spearman_pairs, spearman_sv))
} else {
  message("Not enough overlapping score/votes data for Spearman correlation.")
}

# Year and gross can trend over time with outliers, so Spearman is appropriate again
year_gross_pairs <- sum(!is.na(year_num) & !is.na(gross_num))
if (year_gross_pairs >= 3) {
  spearman_yg <- cor(year_num, gross_num, use = "complete.obs", method = "spearman")
  message(sprintf("Spearman (year vs gross, %d pairs): %.3f", year_gross_pairs, spearman_yg))
} else {
  message("Not enough overlapping year/gross data for Spearman trend check.")
}

message(sprintf("Charts saved to %s", charts_dir))
