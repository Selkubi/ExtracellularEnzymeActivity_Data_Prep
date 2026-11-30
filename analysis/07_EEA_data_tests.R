library(data.table)
library(ggplot2)
library(dplyr)

source("analysis/01_EEA_Data_import.R")

if(!dir.exists("output/plots")) {dir.create("output/plots")}

enzymes <- setdiff(names(data_raw_EEA), "sample")

# Negative medians are below the detection limit, treat them as missing
data_std_EEA <- copy(data_raw_EEA)
data_std_EEA[, (enzymes) := lapply(.SD, function(x) replace(x, x < 0, NA)), .SDcols = enzymes]
# The missing Cbh medians are below the detection limit, set them to 0 (S09_K_C1 stays NA)
data_std_EEA[sample != "S09_K_C1" & is.na(cbh.median), cbh.median := 0]

### WISCONSIN DOUBLE STANDARDISATION ###
# 1. each enzyme is divided by its maximum so that every enzyme ranges between 0 and 1
data_std_EEA[, (enzymes) := lapply(.SD, function(x) x / max(x, na.rm = TRUE)), .SDcols = enzymes]
# 2. each sample is divided by its row sum so that the enzymes of a sample add up to 1
data_std_EEA[, (enzymes) := .SD / rowSums(.SD, na.rm = TRUE), .SDcols = enzymes]

# Same factor columns as ER_data in 02_mixed_model_anova.R and 04_plots_time.R
data_std_EEA[, c("day", "chainID", "position") := tstrsplit(data_std_EEA$sample, "_")]
data_std_EEA[, c("day")] <- as.factor(data_std_EEA$day)
data_std_EEA[, "columnID" := c(1:nrow(data_std_EEA))]
data_std_EEA[, c("position")] <- as.factor(data_std_EEA$position)
data_std_EEA[, c("chainID")] <- as.factor(data_std_EEA$chainID)

data_std_EEA[, c("sample_date", "replicate", "col_no") := tstrsplit(sample, "_")]
data_std_EEA$sample_date <- factor(data_std_EEA$sample_date,
                                   levels = c("S09", "S13", "S16", "S19"),
                                   labels = c("0", "03", "10", "17"))
data_std_EEA$col_no <- factor(data_std_EEA$col_no,
                              levels = c("C1", "C2", "C3"),
                              labels = c("Col1", "Col2", "Col3"))

### BOXPLOTS ###
# Rearranging dataframes for the facet plots
data_std_EEA_long <- data_std_EEA |>
  tidyr::pivot_longer(
    cols = all_of(enzymes),
    names_to = "enzyme",
    values_to = "median_value"
  ) |>
  filter(!is.na(median_value)) |>
  mutate(enzyme = factor(enzyme, levels = c("gly.median", "xyl.median", "nag.median", "pho.median",
                                            "cbh.median", "ldopa.median", "pep.median"),
                         labels = c("Glu", "Xyl", "NAG", "Pho", "Cbh", "Pox", "Pep")),
         position = factor(position, levels = c("C1", "C2", "C3"),
                           labels = c("C1", "C2", "C3")))

# setting the dodge distance
pd <- position_dodge(width = 0.8)

enzyme_plot_wisconsin <- ggplot(data_std_EEA_long, aes(x = position, y = median_value, color = sample_date, shape = sample_date)) +
  facet_wrap(~enzyme, nrow = 4, scale = "free",
             strip.position = "left", axes = "all", axis.labels = "all_y") +
  geom_boxplot(position = pd, outlier.shape = NA) +
  geom_point(size = 1.5, position = pd, alpha = 0.3) +
  theme_boxplot() + xlab("Column position") + ylab("Wisconsin standardised activity") + scale_shape_manual(values = c(15, 16, 17, 18)) +
  color_sample_date() + labs(color  = "Sampling Date", shape = "Sampling Date") + theme(legend.position = "right")

facet_labels <- data.frame(
  enzyme = factor(levels(data_std_EEA_long$enzyme), levels = levels(data_std_EEA_long$enzyme)),
  label = paste0("(", letters[1:7], ")")
)

enzyme_all_wisconsin <- enzyme_plot_wisconsin +
  geom_text(data = facet_labels, aes(x = -Inf, y = Inf, label = label, group = enzyme),
            inherit.aes = FALSE, hjust = -0.3, vjust = 1.7, size = 4)

pdf('output/plots/enzyme_wisconsin_position.pdf', width = 7, height = 8)
plot(enzyme_all_wisconsin)
dev.off()
