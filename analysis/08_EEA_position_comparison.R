library(data.table)
library(ggplot2)
library(dplyr)

# this script follows the same position comparison as 03_mice_imputation.R and the plots of 05_plots_position.R
# on the Wisconsin standardised enzyme data, but without imputation
source("analysis/07_EEA_data_tests.R")

# S09_K_C1 has no data, lme does not accept NA values
data_std_EEA_model <- data_std_EEA[sample != "S09_K_C1"]

## POSITION COMPARISON
# create the objects necessary to save all the results
models_position_comparison_EEA <- list()
output_position_EEA <- data.table()

# run the loop for all the enzymes
for(i in seq_along(enzymes)){

  models_position_comparison_EEA[[enzymes[[i]]]] <- experiment_lmer(response_col = enzymes[[i]], y = "day", fixed_factor = "position",
                                                                    random_factor = "chainID", data = data_std_EEA_model)

  # Apply the position contrasts
  lp <- position_comparison(models_position_comparison_EEA[[enzymes[[i]]]], data = data_std_EEA_model)

  output_position_EEA <- rbind(output_position_EEA, cbind("ER" = enzymes[[i]], as.data.table(summary(lp))))
}

write.csv(output_position_EEA, "output/position_comparison_table_EEA.csv")

### BOXPLOTS WITH P VALUES ###
# add the significant p values from the output_position_EEA object (in pairs)
significant_p_values_position_EEA <- output_position_EEA %>%
  filter(p.value < 0.05) %>%
  mutate(enzyme = factor(ER, levels = c("gly.median", "xyl.median", "nag.median", "pho.median",
                                        "cbh.median", "ldopa.median", "pep.median"),
                         labels = c("Glu", "Xyl", "NAG", "Pho", "Cbh", "Pox", "Pep")))

# Function to safely determine the maximum y position for a given enzyme and column position
safe_max <- function(enzyme_val, position_val) {
  max_val <- max(data_std_EEA_long$median_value[data_std_EEA_long$enzyme == enzyme_val & data_std_EEA_long$position == position_val], na.rm = TRUE)
  if (is.finite(max_val)) {
    return(max_val * 1.05)
  } else {
    return(0) # Default position if no valid max value is found
  }
}

output_position_EEA_transformed <- significant_p_values_position_EEA |>
  mutate(
    # Determine the y positions for the start and end of each line
    y_max = mapply(function(enzyme_val, contrast_val) {
      max(
        safe_max(enzyme_val, gsub(" - .*", "", contrast_val)),
        safe_max(enzyme_val, gsub(".* - ", "", contrast_val))
      )
    }, enzyme, contrast),

    # Determine the x positions for the start and end of each line
    x_start = as.numeric(factor(gsub(" - .*", "", contrast), levels = levels(data_std_EEA_long$position))),
    x_end = as.numeric(factor(gsub(".* - ", "", contrast), levels = levels(data_std_EEA_long$position))),
    p_symbol = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ ""
    ),
    # shift the lines onto the dodged boxes of each sampling date (pd width 0.8, 4 dates)
    x_start_jittered = case_when(
      day == "S09" ~ x_start - 0.3,
      day == "S13" ~ x_start - 0.1,
      day == "S16" ~ x_start + 0.1,
      day == "S19" ~ x_start + 0.3
    ),
    x_end_jittered = case_when(
      day == "S09" ~ x_end - 0.3,
      day == "S13" ~ x_end - 0.1,
      day == "S16" ~ x_end + 0.1,
      day == "S19" ~ x_end + 0.3
    ),
    sample_date = factor(day, levels = c("S09", "S13", "S16", "S19"),
                         labels = c("0", "03", "10", "17"))
  ) |>
  tidyr::separate(contrast, into = c("group1", "group2"), sep = " - ")

enzyme_plot_wisconsin_with_p <- enzyme_plot_wisconsin +
  ggpubr::stat_pvalue_manual(data = output_position_EEA_transformed, label = "p_symbol", y.position = "y_max",
                             step.increase = 0.1, step.group.by = "ER",
                             xmin = "x_start_jittered", xmax = "x_end_jittered",
                             color = "sample_date", show.legend = TRUE) +
  geom_text(data = facet_labels, aes(x = -Inf, y = Inf, label = label, group = enzyme),
            inherit.aes = FALSE, hjust = -0.3, vjust = 1.7, size = 4)

pdf('output/plots/enzyme_wisconsin_position_with_p.pdf', width = 7, height = 8)
plot(enzyme_plot_wisconsin_with_p)
dev.off()
