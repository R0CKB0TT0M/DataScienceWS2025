args <- commandArgs(trailingOnly = TRUE)
csv_path <- if (length(args) >= 1 && nzchar(args[1])) args[1] else "movies.csv"

message(sprintf("Using CSV file: %s", csv_path))

if (!file.exists(csv_path)) {
  stop(sprintf("CSV file not found: %s", csv_path))
}

movies <- read.csv(csv_path, stringsAsFactors = FALSE)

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

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  suppressPackageStartupMessages(
    library(pkg, character.only = TRUE)
  )
}

ensure_package("ggplot2")
ensure_package("dplyr")
ensure_package("stringr")



save_base_png <- function(filename, width = 1100, height = 850, expr) {
  plot_path <- file.path(charts_dir, filename)
  png(plot_path, width = width, height = height)
  on.exit(invisible(dev.off()), add = TRUE)
  force(expr)
  message(sprintf("Saved: %s", plot_path))
}

save_ggplot_png <- function(plot_obj, filename, width = 10, height = 7, dpi = 150) {
  plot_path <- file.path(charts_dir, filename)
  ggplot2::ggsave(plot_path, plot = plot_obj, width = width, height = height, dpi = dpi)
  message(sprintf("Saved: %s", plot_path))
}

clean_character <- function(vec) {
  out <- as.character(vec)
  out[is.na(out)] <- ""
  trimws(out)
}

# Rating frequency bar chart --------------------------------------------------
if ("rating" %in% names(movies)) {
  rating_raw <- clean_character(movies$rating)
  ratings <- rating_raw[nzchar(rating_raw)]
  if (length(ratings) > 0) {
    rating_tab <- as.data.frame(table(ratings), stringsAsFactors = FALSE)
    names(rating_tab) <- c("rating", "count")
    rating_tab <- rating_tab[order(rating_tab$count, decreasing = TRUE), ]
    p_rating <- ggplot(rating_tab, aes(x = reorder(rating, count), y = count)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      geom_text(aes(label = count), hjust = -0.2, size = 3) +
      labs(
        title = "Film Ratings Frequency",
        x = "",
        y = "Number of Films"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
    save_ggplot_png(p_rating, "ratings_frequency_part3.png")
  } else {
    message("No non-empty rating values available for plotting.")
  }
} else {
  message("Column 'rating' not found; skipping rating frequency chart.")
}

# Genre pie chart (all genres) -----------------------------------------------
genre_counts <- NULL
if ("genre" %in% names(movies)) {
  genre_raw <- clean_character(movies$genre)
  genres <- unlist(strsplit(genre_raw[nzchar(genre_raw)], ",\\s*"))
  genres <- genres[nzchar(genres)]
  if (length(genres) > 0) {
    genre_counts <- sort(table(genres), decreasing = TRUE)
    save_base_png("genres_pie_part3.png", width = 1000, height = 1000, expr = {
      pie(
        genre_counts,
        main = "Genre Distribution",
        col = rainbow(length(genre_counts)),
        labels = paste(names(genre_counts), genre_counts, sep = ": ")
      )
    })
  } else {
    message("No parsed genre values available for plotting.")
  }
} else {
  message("Column 'genre' not found; skipping genre charts.")
}

if (!is.null(genre_counts) && length(genre_counts) > 0) {
  top_n <- min(8, length(genre_counts))
  top_genres <- head(genre_counts, top_n)
  percentages <- round(100 * top_genres / sum(top_genres))
  save_base_png("genres_top8_pie_part3.png", width = 1000, height = 1000, expr = {
    pie(
      top_genres,
      main = sprintf("Top %d Genres (%% of Top Total)", top_n),
      col = rainbow(length(top_genres)),
      labels = paste0(names(top_genres), " (", percentages, "%)")
    )
    legend(
      "topright",
      legend = paste(names(top_genres), ":", top_genres),
      fill = rainbow(length(top_genres)),
      cex = 0.9,
      bty = "n"
    )
  })
}

# Title length histogram ------------------------------------------------------
if ("name" %in% names(movies)) {
  title_lengths <- nchar(movies$name)
  title_lengths <- title_lengths[!is.na(title_lengths)]
  if (length(title_lengths) > 0) {
    save_base_png("title_length_hist_part3.png", expr = {
      hist(
        title_lengths,
        main = "Histogram of Movie Title Lengths",
        xlab = "Number of Characters",
        ylab = "Frequency",
        col = "skyblue",
        border = "white"
      )
    })
  } else {
    message("No valid title lengths available for histogram.")
  }
} else {
  message("Column 'name' not found; skipping title length histogram.")
}

# Movies per year (from 'year' column) ---------------------------------------
if ("year" %in% names(movies)) {
  year_counts <- movies %>%
    mutate(year_num = suppressWarnings(as.integer(year))) %>%
    filter(!is.na(year_num)) %>%
    count(year_num, name = "movie_count") %>%
    arrange(year_num)
  if (nrow(year_counts) > 0) {
    p_years <- ggplot(year_counts, aes(x = year_num, y = movie_count)) +
      geom_col(fill = "steelblue") +
      labs(
        title = "Number of Films per Year",
        x = "Year",
        y = "Number of Films"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    save_ggplot_png(p_years, "movies_per_year_part3.png", width = 12, height = 6)
  } else {
    message("No valid numeric years available for movies-per-year chart.")
  }
} else {
  message("Column 'year' not found; skipping movies-per-year chart.")
}

# Top 10 release years based on 'released' column -----------------------------
if ("released" %in% names(movies)) {
  release_years <- movies %>%
    mutate(release_year = str_extract(released, "\\d{4}")) %>%
    filter(!is.na(release_year)) %>%
    count(release_year, name = "movie_count") %>%
    arrange(desc(movie_count)) %>%
    slice_head(n = 10)
  if (nrow(release_years) > 0) {
    p_release_years <- ggplot(release_years, aes(x = reorder(release_year, movie_count), y = movie_count)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      geom_text(aes(label = movie_count), hjust = -0.2, size = 3) +
      labs(
        title = "Top 10 Years with Most Releases (from 'released' column)",
        x = "Year",
        y = "Number of Films"
      ) +
      theme_minimal()
    save_ggplot_png(p_release_years, "top_release_years_part3.png")
  } else {
    message("Could not extract any four-digit years from 'released' column.")
  }

  release_days <- movies %>%
    mutate(day_only = str_extract(released, "^[A-Za-z]+ \\d{1,2}, \\d{4}")) %>%
    filter(!is.na(day_only)) %>%
    count(day_only, name = "movie_count") %>%
    arrange(desc(movie_count)) %>%
    slice_head(n = 10)
  if (nrow(release_days) > 0) {
    p_release_days <- ggplot(release_days, aes(x = reorder(day_only, movie_count), y = movie_count)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      geom_text(aes(label = movie_count), hjust = -0.2, size = 3) +
      labs(
        title = "Top 10 Release Dates",
        x = "Date",
        y = "Number of Films"
      ) +
      theme_minimal()
    save_ggplot_png(p_release_days, "top_release_days_part3.png")
  } else {
    message("Could not extract formatted dates from 'released' column for day-level chart.")
  }
} else {
  message("Column 'released' not found; skipping release-based charts.")
}

message(sprintf("Finished generating part3 charts in %s", charts_dir))
