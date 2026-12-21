################################################################################
# PURPOSE:
#
# Plot the within-person first-block comparison. For each participant, the
# difference between the slope in the first block (first WINDOW datapoints) and
# the slope in the rest of the session. Positive = first block stronger.
#
# Reads the output of 15_nonstationarity_within.R and writes one PNG per
# dataset and outcome in
# analysis/results/nonstationarity/within/visualization/.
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

library(ggplot2)

input_dir <- file.path(PATHS$results, "nonstationarity", "within")
output_dir <- file.path(input_dir, "visualization")
ensure_dir(output_dir)

LEVEL_PRIMACY <- "Primacy (significant, first block stronger)"
LEVEL_OTHER <- "Not counted"

files <- list.files(input_dir, pattern = "_within_participants\\.csv$",
                    full.names = TRUE)
if (length(files) == 0L) {
  stop("No *_within_participants.csv files found in: ", input_dir)
}

for (file in files) {
  d <- read.csv(file, stringsAsFactors = FALSE)
  dataset <- d$dataset[1]
  
  if (!all(c("first_block_diff", "primacy_first_block") %in% names(d))) {
    message("Skipping ", dataset,
            ": no first-block columns. Rerun 15_nonstationarity_within.R.")
    next
  }
  
  # Keep participants with an estimable first-block difference and a direction
  d <- d[is.finite(d$first_block_diff) & is.finite(d$mean_slope) &
           d$mean_slope != 0, ]
  if (nrow(d) == 0L) {
    message("Skipping ", dataset, ": no estimable first-block differences.")
    next
  }
  
  # Positive = first block stronger, in the direction of the person's own slope
  d$signed_diff <- d$first_block_diff * sign(d$mean_slope)
  d$counted <- factor(
    ifelse(as.logical(d$primacy_first_block) %in% TRUE, LEVEL_PRIMACY, LEVEL_OTHER),
    levels = c(LEVEL_PRIMACY, LEVEL_OTHER)
  )
  
  for (outcome in unique(d$outcome)) {
    o <- d[d$outcome == outcome, ]
    
    summ <- do.call(rbind, lapply(split(o, o$predictor), function(x) {
      data.frame(
        predictor = x$predictor[1],
        med = median(x$signed_diff),
        label = sprintf("n = %d | primacy = %.1f%% | median difference = %.3f",
                        nrow(x), 100 * mean(x$counted == LEVEL_PRIMACY),
                        median(x$signed_diff)),
        stringsAsFactors = FALSE
      )
    }))
    
    p <- ggplot(o, aes(x = signed_diff, fill = counted)) +
      geom_histogram(bins = 40, colour = "white", linewidth = 0.2) +
      geom_vline(xintercept = 0, colour = "grey40") +
      geom_vline(data = summ, aes(xintercept = med),
                 colour = "#f47230", linetype = "dashed", linewidth = 0.8) +
      geom_text(data = summ, aes(x = -Inf, y = Inf, label = label),
                inherit.aes = FALSE, hjust = -0.02, vjust = 1.5,
                size = 3.2, colour = "grey35") +
      facet_wrap(~predictor, ncol = 1, scales = "free") +
      scale_fill_manual(values = c("#257de0", "grey75"), name = NULL,
                        drop = FALSE) +
      labs(
        title = paste(dataset, "-", outcome),
        subtitle = paste0("Per participant: slope in the first block minus slope ",
                          "in the rest (positive = first block stronger). ",
                          "Chance level for primacy is about 2.5%."),
        x = "First-block slope minus rest slope",
        y = "Participants"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "top",
        legend.justification = "left",
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"),
        strip.text = element_text(face = "bold", hjust = 0),
        panel.grid.minor = element_blank()
      )
    
    n_pred <- length(unique(o$predictor))
    out_file <- file.path(output_dir,
                          paste0(dataset, "_", outcome, "_first_block.png"))
    ggsave(out_file, p, width = 8, height = 2 + 2.5 * n_pred,
           dpi = 300, bg = "white")
    message("Wrote ", out_file)
  }
}