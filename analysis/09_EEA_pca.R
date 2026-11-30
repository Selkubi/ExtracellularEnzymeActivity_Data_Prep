library(data.table)
library(ggplot2)
library(dplyr)

# PCA of the Wisconsin standardised enzyme data
source("analysis/07_EEA_data_tests.R")

# S09_K_C1 has no data, prcomp does not accept NA values
data_pca_EEA <- data_std_EEA[sample != "S09_K_C1"]

# The Wisconsin standardisation already puts the enzymes on the same scale, so the PCA is only centered
pca_EEA <- prcomp(data_pca_EEA[, ..enzymes], center = TRUE, scale. = FALSE)
summary(pca_EEA)

variance_explained <- round(100 * summary(pca_EEA)$importance[2, 1:2], 1)

### PCA PLOT ###
pca_scores_EEA <- cbind(data_pca_EEA[, .(sample, sample_date, position)], pca_EEA$x[, 1:2])

pca_loadings_EEA <- data.frame(enzyme = factor(rownames(pca_EEA$rotation),
                                               levels = c("gly.median", "xyl.median", "nag.median", "pho.median",
                                                          "cbh.median", "ldopa.median", "pep.median"),
                                               labels = c("Glu", "Xyl", "NAG", "Pho", "Cbh", "Pox", "Pep")),
                               pca_EEA$rotation[, 1:2])

### PCA LOADINGS PLOT ###
pca_loadings_plot_EEA <- ggplot(pca_loadings_EEA) +
  geom_hline(yintercept = 0, colour = "#999", linetype = 2) +
  geom_vline(xintercept = 0, colour = "#999", linetype = 2) +
  geom_segment(aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"), colour = "grey40", linewidth = 1) +
  geom_text(aes(x = PC1 * 1.15, y = PC2 * 1.15, label = enzyme), colour = "grey20", size = 3.5) +
  theme_boxplot() +
  labs(x = paste0("PC1 (", variance_explained[1], "%)"), y = paste0("PC2 (", variance_explained[2], "%)")) +
  coord_fixed(clip = "off")

pdf('output/plots/enzyme_wisconsin_pca_loadings.pdf', width = 5.5, height = 5.5)
plot(pca_loadings_plot_EEA)
dev.off()

### PCA BIPLOT ###
# scale the loading arrows to the range of the sample scores
arrow_scale <- 0.9 * max(abs(pca_EEA$x[, 1:2])) / max(abs(pca_EEA$rotation[, 1:2]))

pca_plot_EEA <- ggplot(pca_scores_EEA, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, colour = "#999", linetype = 2) +
  geom_vline(xintercept = 0, colour = "#999", linetype = 2) +
  geom_segment(data = pca_loadings_EEA, aes(x = 0, y = 0, xend = PC1 * arrow_scale, yend = PC2 * arrow_scale),
               arrow = arrow(length = unit(0.2, "cm")), colour = "grey40") +
  ggrepel::geom_text_repel(data = pca_loadings_EEA, aes(x = PC1 * arrow_scale, y = PC2 * arrow_scale, label = enzyme),
                           colour = "grey20", size = 3.5) +
  geom_point(aes(color = sample_date, shape = position), size = 2.5) +
  theme_boxplot() + color_sample_date() + scale_shape_manual(values = c(15, 16, 17)) +
  labs(x = paste0("PC1 (", variance_explained[1], "%)"), y = paste0("PC2 (", variance_explained[2], "%)"),
       color = "Sampling Date", shape = "Column position") +
  coord_fixed() + theme(legend.position = "right")

pdf('output/plots/enzyme_wisconsin_pca.pdf', width = 7, height = 5.5)
plot(pca_plot_EEA)
dev.off()

### PCA PLOT WITH CHAIN ARROWS ###
# Arrows per chain from C1 to C2 to C3, like the arrow builder of the reservoir PCA but not averaged
pca_arrows_EEA <- cbind(data_pca_EEA[, .(chainID, sample_date, position)], pca_EEA$x[, 1:2])
setorder(pca_arrows_EEA, chainID, position)
pca_arrows_EEA[, `:=`(x_start = PC1, y_start = PC2,
                      x_end = shift(PC1, type = "lead"), y_end = shift(PC2, type = "lead"),
                      segment = paste0(position, "to", shift(position, type = "lead"))), by = chainID]
# the last column of each chain has no next point (chain K has no C1, so it only has the C2 to C3 arrow)
pca_arrows_EEA <- pca_arrows_EEA[!is.na(x_end)]

pca_arrows_plot_EEA <- ggplot(pca_scores_EEA, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, colour = "#999", linetype = 2) +
  geom_vline(xintercept = 0, colour = "#999", linetype = 2) +
  geom_segment(data = pca_arrows_EEA, aes(x = x_start, y = y_start, xend = x_end, yend = y_end, color = sample_date),
               arrow = arrow(length = unit(0.15, "cm"), type = "closed"), linewidth = 0.6) +
  geom_point(aes(color = sample_date, shape = position), size = 2.5) +
  theme_boxplot() + color_sample_date() + scale_shape_manual(values = c(15, 16, 17)) +
  labs(x = paste0("PC1 (", variance_explained[1], "%)"), y = paste0("PC2 (", variance_explained[2], "%)"),
       color = "Sampling Date", shape = "Column position") +
  coord_fixed() + theme(legend.position = "right")

pdf('output/plots/enzyme_wisconsin_pca_arrows.pdf', width = 7, height = 5.5)
plot(pca_arrows_plot_EEA)
dev.off()

### PCA PLOT WITH DAY AVERAGED ARROWS ###
# Average the scores of the same day and column, the error bars are the standard error
avg_pca_scores_EEA <- pca_scores_EEA[, .(PC1_mean = mean(PC1), PC2_mean = mean(PC2),
                                         PC1_se = sd(PC1) / sqrt(.N), PC2_se = sd(PC2) / sqrt(.N)),
                                     by = .(sample_date, position)]

# Build arrows: C1 -> C2 -> C3 for each day
average_arrow_data_EEA <- avg_pca_scores_EEA[, .(
  x_start = c(PC1_mean[position == "C1"], PC1_mean[position == "C2"]),
  y_start = c(PC2_mean[position == "C1"], PC2_mean[position == "C2"]),
  x_end   = c(PC1_mean[position == "C2"], PC1_mean[position == "C3"]),
  y_end   = c(PC2_mean[position == "C2"], PC2_mean[position == "C3"]),
  segment = c("1to2", "2to3")
), by = sample_date]

pca_average_arrows_plot_EEA <- ggplot(avg_pca_scores_EEA, aes(x = PC1_mean, y = PC2_mean, color = sample_date)) +
  geom_hline(yintercept = 0, colour = "#999", linetype = 2) +
  geom_vline(xintercept = 0, colour = "#999", linetype = 2) +
  geom_errorbar(aes(xmin = PC1_mean - PC1_se, xmax = PC1_mean + PC1_se), alpha = 0.2) +
  geom_errorbar(aes(ymin = PC2_mean - PC2_se, ymax = PC2_mean + PC2_se), alpha = 0.2) +
  geom_segment(data = average_arrow_data_EEA, aes(x = x_start, y = y_start, xend = x_end, yend = y_end),
               arrow = arrow(length = unit(0.15, "cm"), type = "closed"), linewidth = 1) +
  geom_point(aes(shape = position), size = 2.5) +
  theme_boxplot() + color_sample_date() + scale_shape_manual(values = c(15, 16, 17)) +
  labs(x = paste0("PC1 (", variance_explained[1], "%)"), y = paste0("PC2 (", variance_explained[2], "%)"),
       color = "Sampling Date", shape = "Column position") +
  coord_fixed() + theme(legend.position = "right")

pdf('output/plots/enzyme_wisconsin_pca_average_arrows.pdf', width = 7, height = 5.5)
plot(pca_average_arrows_plot_EEA)
dev.off()

## Grouped figure: loadings | biplot (top), chain arrows | day averaged arrows (bottom)
combined_pca_plot_EEA <- ggpubr::ggarrange(pca_loadings_plot_EEA, pca_plot_EEA,
                                           pca_arrows_plot_EEA, pca_average_arrows_plot_EEA,
                                           ncol = 2, nrow = 2, labels = c("(a)", "(b)", "(c)", "(d)"),
                                           common.legend = TRUE, legend = "right",
                                           legend.grob = ggpubr::get_legend(pca_plot_EEA))

pdf('output/plots/enzyme_wisconsin_pca_combined.pdf', width = 12, height = 10)
plot(combined_pca_plot_EEA)
dev.off()
