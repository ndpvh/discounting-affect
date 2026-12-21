################################################################################
# PURPOSE:
#
# Plot the between-subject nonstationarity results: the slope of affect on each
# stimulus at every time point, with the linear and quadratic fits of slope on
# time. One figure per dataset and outcome, one panel per predictor.
#
# Reads the outputs of 15_nonstationarity_between.R
# (analysis/results/nonstationarity/between/) and writes the figures to
# analysis/results/nonstationarity/between/visualization/.
#
# Datasets whose slopes could not be estimated (VANHASBROECK_2022, where every
# participant saw the same stimulus sequence) are skipped.
################################################################################


config_file <- if (file.exists(file.path("analysis", "_config.R"))) {
  file.path("analysis", "_config.R")
} else if (file.exists("_config.R")) {
  "_config.R"
} else {
  stop("Could not find analysis/_config.R. Run from the repository root.")
}
source(config_file)
source(file.path(PATHS$analysis, "_helpers.R"))
rm(config_file)

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("This script needs ggplot2: install.packages(\"ggplot2\")")
}
library(ggplot2)

datasets <- commandArgs(trailingOnly = TRUE)
if (length(datasets) == 0L) {
  datasets <- RAW_DATASETS
}

unknown <- setdiff(datasets, RAW_DATASETS)
if (length(unknown) > 0L) {
  stop("Unknown dataset(s): ", paste(unknown, collapse = ", "))
}

input_dir <- file.path(PATHS$results, "nonstationarity", "between")

visualization_root <- if (!is.null(PATHS$visualization)) {
  PATHS$visualization
} else {
  file.path(PATHS$analysis, "visualization")
}

output_dir <- file.path(input_dir, "visualization")
ensure_dir(output_dir)

trends_path <- file.path(input_dir, "between_trends.csv")
if (!file.exists(trends_path)) {
  stop("Could not find ", trends_path, ". Run 15_nonstationarity_between.R first.")
}
trends <- read.csv(trends_path, stringsAsFactors = FALSE)

message("Datasets:         ", paste(datasets, collapse = ", "))
message("Input directory:  ", normalizePath(input_dir, mustWork = FALSE))
message("Output directory: ", normalizePath(output_dir, mustWork = FALSE))


################################################################################
# STYLE
################################################################################

COL_POINT <- "#666666"   # secondary ink: the observed slopes
COL_ERROR <- "#c2c2c2"   # axis grey: SE bars
COL_ZERO <- "#c2c2c2"    # reference line at 0
COL_GRID <- "#e7e7e7"
COL_TEXT <- "#191919"
COL_TEXT_2 <- "#666666"
COL_LINEAR <- "#257de0"    # series 1
COL_QUADRATIC <- "#f47230" # series 2 (dashed as well, so colour is not the
# only cue)

theme_slopes <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.background = element_rect(fill = "white", colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = COL_GRID, linewidth = 0.3),
      axis.text = element_text(colour = COL_TEXT_2),
      axis.title = element_text(colour = COL_TEXT_2),
      plot.title = element_text(colour = COL_TEXT, face = "bold"),
      plot.subtitle = element_text(colour = COL_TEXT_2),
      strip.text = element_text(colour = COL_TEXT, face = "bold", hjust = 0),
      legend.position = "top",
      legend.justification = "left",
      legend.text = element_text(colour = COL_TEXT_2)
    )
}

fmt_p <- function(p) {
  ifelse(is.na(p), "NA", ifelse(p < 0.001, "<.001", sprintf("%.3f", p)))
}


################################################################################
# PLOT
################################################################################

for (dataset_name in datasets) {
  slopes_path <- file.path(
    input_dir, paste0(dataset_name, "_between_slopes.csv")
  )
  
  if (!file.exists(slopes_path)) {
    message("No slopes file for ", dataset_name, "; skipping.")
    next
  }
  
  slopes <- read.csv(slopes_path, stringsAsFactors = FALSE)
  slopes <- slopes[is.finite(slopes$slope), , drop = FALSE]
  
  if (nrow(slopes) == 0L) {
    message(dataset_name, ": no estimable slopes; skipping.")
    next
  }
  
  x_label <- if (dataset_name == "NIEMEIJER_2022") {
    "Time point (beep number)"
  } else {
    "Time point (trial)"
  }
  
  for (outcome in unique(slopes$outcome)) {
    df <- slopes[slopes$outcome == outcome, , drop = FALSE]
    df$predictor <- factor(df$predictor, levels = unique(df$predictor))
    n_panels <- nlevels(df$predictor)
    
    # Bootstrap p-values from between_trends.csv, written in each panel.
    lab <- trends[trends$dataset == dataset_name & trends$outcome == outcome, ,
                  drop = FALSE]
    labels <- data.frame(
      predictor = factor(lab$predictor, levels = levels(df$predictor)),
      label = sprintf(
        "linear trend p = %s | curvature p = %s (bootstrap)",
        fmt_p(lab$boot_p), fmt_p(lab$boot_quad_p)
      )
    )
    
    p <- ggplot(df, aes(x = time, y = slope)) +
      geom_hline(yintercept = 0, colour = COL_ZERO, linewidth = 0.4) +
      geom_linerange(
        aes(ymin = slope - se, ymax = slope + se),
        colour = COL_ERROR, linewidth = 0.4
      ) +
      geom_point(colour = COL_POINT, size = 1.3) +
      geom_smooth(
        aes(colour = "Linear", linetype = "Linear"),
        method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.9
      ) +
      geom_smooth(
        aes(colour = "Quadratic", linetype = "Quadratic"),
        method = "lm", formula = y ~ x + I(x^2), se = FALSE, linewidth = 0.9
      ) +
      scale_colour_manual(
        values = c(Linear = COL_LINEAR, Quadratic = COL_QUADRATIC),
        name = NULL
      ) +
      scale_linetype_manual(
        values = c(Linear = "solid", Quadratic = "dashed"),
        name = NULL
      ) +
      facet_wrap(~ predictor, ncol = 1, scales = "free_y") +
      labs(
        title = paste(dataset_name, "-", outcome),
        subtitle = paste0(
          "Slope of affect on the stimulus at each time point (",
          "+/- 1 SE) with OLS fits of slope on time"
        ),
        x = x_label,
        y = "Slope"
      ) +
      theme_slopes()
    
    if (nrow(labels) > 0L) {
      p <- p + geom_text(
        data = labels,
        aes(x = -Inf, y = Inf, label = label),
        inherit.aes = FALSE,
        hjust = -0.02, vjust = 1.5, size = 3, colour = COL_TEXT_2
      )
    }
    
    file_name <- paste0(
      gsub("[^A-Za-z0-9_]+", "_", paste(dataset_name, outcome, sep = "_")),
      "_slope_over_time.png"
    )
    path <- file.path(output_dir, file_name)
    
    ggsave(
      path, p,
      width = 9, height = 2.8 * n_panels + 1,
      dpi = 300, bg = "white"
    )
    message("Saved: ", path)
  }
}

message("\nFiles in ", output_dir, ":")
print(list.files(output_dir))