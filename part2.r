args <- commandArgs(trailingOnly = TRUE)
csv_path <- if (length(args) >= 1 && nzchar(args[1])) args[1] else "movies.csv"

message(sprintf("Using CSV file: %s", csv_path))

if (!file.exists(csv_path)) {
  stop(sprintf("CSV file not found: %s", csv_path))
}

data <- read.csv(
  csv_path,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

options(scipen = 999)

if (is.null(getOption("repos")) ||
    is.na(getOption("repos")["CRAN"]) ||
    getOption("repos")["CRAN"] == "@CRAN@") {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

charts_dir <- file.path(dirname(normalizePath(csv_path)), "charts")
if (!dir.exists(charts_dir)) {
  dir.create(charts_dir, recursive = TRUE)
}
message(sprintf("Charts will be saved to: %s", charts_dir))

str(data)

save_base_plot <- function(filename, width = 1100, height = 850, expr) {
  plot_path <- file.path(charts_dir, filename)
  png(plot_path, width = width, height = height)
  on.exit(invisible(dev.off()), add = TRUE)
  force(expr)
  message(sprintf("Saved: %s", plot_path))
}

require_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  suppressPackageStartupMessages(
    library(pkg, character.only = TRUE)
  )
}

if ("score" %in% names(data)) {
  score_raw <- as.character(data$score)
  score_raw[is.na(score_raw)] <- ""
  score_clean <- gsub("\\s+", "", score_raw)
  score_clean <- gsub(",", ".", score_clean)
  score_num <- suppressWarnings(as.numeric(score_clean))

  bad_idx <- which(is.na(score_num) & nzchar(score_clean))
  if (length(bad_idx) > 0) {
    warning(sprintf(
      "Some score values could not be converted (showing up to 10 examples): %s",
      paste(unique(score_clean[bad_idx])[1:min(10, length(bad_idx))], collapse = ", ")
    ))
  }

  score_vals <- score_num[!is.na(score_num)]
  if (length(score_vals) > 0) {
    save_base_plot("score_histogram_base.png", expr = {
      h <- hist(
        score_vals,
        main = "Histogram of Score",
        xlab = "Score",
        ylab = "Frequency",
        col = "lightblue",
        breaks = 30,
        border = "white"
      )
      rug(score_vals)
      dens <- density(score_vals)
      lines(dens$x, dens$y * length(score_vals) * diff(h$breaks)[1], col = "red", lwd = 2)
    })
  } else {
    warning("No non-NA numeric values found in data$score for base histogram.")
  }

  if (length(score_vals) > 0) {
    require_package("ggplot2")

    df_scores <- data.frame(score = score_vals)
    df_scores$score_round <- round(df_scores$score * 2) / 2

    agg <- as.data.frame(table(score_round = df_scores$score_round), stringsAsFactors = FALSE)
    agg$score_round <- as.numeric(as.character(agg$score_round))

    dens <- density(df_scores$score)
    binwidth <- 0.5
    dens_df <- data.frame(x = dens$x, y = dens$y * length(df_scores$score) * binwidth)

    mu <- mean(df_scores$score, na.rm = TRUE)
    sigma <- sd(df_scores$score, na.rm = TRUE)
    x_grid <- seq(
      min(df_scores$score, na.rm = TRUE) - 1,
      max(df_scores$score, na.rm = TRUE) + 1,
      length.out = 512
    )
    gauss_y <- dnorm(x_grid, mean = mu, sd = sigma)
    gauss_df <- data.frame(x = x_grid, y = gauss_y * length(df_scores$score) * binwidth)

    desired_max <- max(5, ceiling(max(df_scores$score, na.rm = TRUE)))
    breaks <- seq(1, desired_max, by = 0.5)

    p <- ggplot(agg, aes(x = score_round, y = Freq)) +
      geom_col(fill = "steelblue", color = "white", width = 0.45) +
      geom_line(data = dens_df, aes(x = x, y = y, colour = "Kernel Density"), size = 0.9) +
      geom_line(data = gauss_df, aes(x = x, y = y, colour = "Gaussian Fit"), size = 1) +
      geom_text(aes(label = Freq), vjust = -0.5, size = 3) +
      geom_vline(aes(xintercept = mu, colour = "Mean"), linetype = "dashed", size = 0.8) +
      scale_x_continuous(
        breaks = breaks,
        limits = c(1, desired_max),
        labels = function(x) format(x, nsmall = ifelse(abs(x %% 1) < .Machine$double.eps^0.5, 0, 1))
      ) +
      labs(
        title = "Bar Chart: Scores (rounded to 0.5)",
        x = "Score",
        y = "Frequency",
        colour = "Legend"
      ) +
      theme_minimal() +
      scale_colour_manual(values = c(
        "Kernel Density" = "grey60",
        "Gaussian Fit" = "red",
        "Mean" = "darkgreen"
      )) +
      guides(colour = guide_legend(override.aes = list(
        linetype = c("solid", "solid", "dashed"),
        size = c(0.9, 1, 0.8)
      )))

    plot_path <- file.path(charts_dir, "score_histogram_ggplot.png")
    ggsave(plot_path, plot = p, width = 7, height = 5, dpi = 150)
    message(sprintf("Saved: %s", plot_path))
  } else {
    warning("No non-NA numeric values found in data$score for ggplot histogram.")
  }
} else {
  warning("Column 'score' not found in data.")
}

if ("director" %in% names(data)) {
  director_raw <- as.character(data$director)
  director_raw[is.na(director_raw)] <- ""
  director_raw <- trimws(director_raw)

  idx_nonempty <- which(nzchar(director_raw))
  if (length(idx_nonempty) > 0) {
    list_per_row <- strsplit(director_raw[idx_nonempty], split = "\\s*[;,/|\\\\]\\s*")
    list_per_row <- lapply(list_per_row, function(x) {
      x <- trimws(x)
      x[nzchar(x)]
    })

    n_per <- vapply(list_per_row, length, integer(1))
    keep_single <- which(n_per == 1)
    removed_films <- sum(n_per != 1)
    if (removed_films > 0) {
      message(sprintf("Excluded %d films with multiple directors.", removed_films))
    }

    if (length(keep_single) > 0) {
      directors_single <- vapply(list_per_row[keep_single], `[`, character(1), 1)

      bad_patterns <- c(
        "^directors?$", "^director$", "^regisseur$", "^regisseure?$",
        "^n/?a$", "^unknown$", "^none$"
      )
      bad_regex <- paste(bad_patterns, collapse = "|")
      keep_idx <- !grepl(bad_regex, directors_single, ignore.case = TRUE, perl = TRUE)
      if (any(!keep_idx)) {
        message(sprintf(
          "Removed placeholder director entries (%d): %s",
          sum(!keep_idx),
          paste(unique(directors_single[!keep_idx])[1:min(10, sum(!keep_idx))], collapse = ", ")
        ))
      }
      directors_single <- directors_single[keep_idx]

      if (length(directors_single) > 0) {
        dir_tab <- as.data.frame(table(director = directors_single), stringsAsFactors = FALSE)
        dir_tab <- dir_tab[order(dir_tab$Freq, decreasing = TRUE), ]

        top_n <- 20
        dir_top <- head(dir_tab, top_n)
        dir_top$director <- factor(dir_top$director, levels = rev(dir_top$director))

        require_package("ggplot2")

        p_dir <- ggplot(dir_top, aes(x = director, y = Freq)) +
          geom_col(fill = "steelblue", color = "white") +
          coord_flip() +
          geom_text(aes(label = Freq), hjust = -0.1, size = 3) +
          labs(
            title = sprintf("Top %d Directors (Film Count)", top_n),
            x = "",
            y = "Number of Films"
          ) +
          theme_minimal() +
          theme(plot.title = element_text(hjust = 0.5))

        plot_path <- file.path(charts_dir, "director_histogram.png")
        ggsave(plot_path, plot = p_dir, width = 8, height = 6, dpi = 150)
        message(sprintf("Saved: %s", plot_path))
      } else {
        warning("No non-placeholder director entries found after filtering.")
      }
    } else {
      warning("No films with exactly one director found after filtering.")
    }
  } else {
    warning("No non-empty director entries found.")
  }
} else {
  warning("Column 'director' not found in data.")
}

if ("rating" %in% names(data)) {
  rating_raw <- as.character(data$rating)
  rating_raw[is.na(rating_raw)] <- ""
  rating_raw <- trimws(rating_raw)

  ratings <- rating_raw[nzchar(rating_raw)]
  bad_patterns <- c("^n/?a$", "^unknown$", "^none$", "^na$", "^not rated$", "^rated$")
  keep_idx <- !grepl(paste(bad_patterns, collapse = "|"), ratings, ignore.case = TRUE, perl = TRUE)
  if (any(!keep_idx)) {
    message(sprintf("Removed placeholder rating entries (%d).", sum(!keep_idx)))
  }
  ratings <- ratings[keep_idx]

  if (length(ratings) > 0) {
    rating_tab <- as.data.frame(table(rating = ratings), stringsAsFactors = FALSE)
    rating_tab <- rating_tab[order(rating_tab$Freq, decreasing = TRUE), ]
    rating_tab$rating <- factor(rating_tab$rating, levels = rev(rating_tab$rating))

    require_package("ggplot2")

    p_rating <- ggplot(rating_tab, aes(x = rating, y = Freq)) +
      geom_col(fill = "darkgreen", color = "white") +
      coord_flip() +
      geom_text(aes(label = Freq), hjust = -0.1, size = 3) +
      labs(
        title = "Number of Films per Rating",
        x = "",
        y = "Number of Films"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))

    plot_path <- file.path(charts_dir, "rating_histogram.png")
    ggsave(plot_path, plot = p_rating, width = 7, height = 5, dpi = 150)
    message(sprintf("Saved: %s", plot_path))
  } else {
    warning("No valid rating entries found after filtering.")
  }
} else {
  warning("Column 'rating' not found in data.")
}

message("part2.R processing complete.")
