library(tidyr)
# library(remotes)
# install_github("connor-reid-tiffany/omu")
library(omu)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(ggrepel)
library(dplyr)
library(stringr)
# import metadata.txt file
metadata <- read.csv("metadata.txt", sep = "\t", check.names = FALSE)
# add a column to the metadata file that has the biological condition. The first 5 samples are WT and the last 10 are MUT
metadata$bio <- c(rep("WT", 5), rep("MUT", 10))
# change the SAMPLE_NAME column to "Sample" for use in omu package
metadata <- rename(metadata, Sample = SAMPLE_NAME)
metadata
metadatafr <- metadata

# metadatafr <- read.csv("metadata_proper.csv", check.names = FALSE)

ok_brad <- read.csv("ok_brad.csv", check.names = FALSE)
ok_brad$Metabolite <- as.factor(ok_brad$Metabolite)
ok_brad$KEGG <- as.factor(ok_brad$KEGG)
ok_brad$Subclass_1 <- as.factor(ok_brad$Subclass_1)
ok_brad$Class <- as.factor(ok_brad$Class)
# change below threshold values to NA
ok_brad[ok_brad == 0] <- NA
# removes rows with NA values
df2 <- ok_brad[rowSums(is.na(ok_brad[, 3:17])) < 1, ]
df2_stats <- omu_summary(
  count_data = df2,
  metadata = metadatafr,
  numerator = "MUT", denominator = "WT",
  response_variable = "Metabolite",
  Factor = "bio", log_transform = TRUE,
  p_adjust = "BH", test_type = "welch"
)

df2_stats_counts <- count_fold_changes(
  count_data = df2_stats,
  column = "Subclass_1", sig_threshold = 0.05,
  keep_unknowns = FALSE
)
df2_stats_counts

class_df2 <- plot_bar(
  fc_data = df2_stats_counts,
  fill = c("dodgerblue2", "firebrick2"),
  size = c(1, 1)
) +
  labs(x = "Class") +
  # change y axis title to "N of Significant Changes"
  ylab("N of Significant Changes") +
  theme(
    panel.grid = element_blank(),
    plot.margin = unit(c(1, 1, 1, 7), "cm"),
    # remove x axis title
    axis.title.x = element_blank(),
    # remove legend title
    legend.title = element_blank(),
    # transparent background
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background = element_rect(fill = "transparent", color = NA),

    # remove legend background
    legend.background = element_rect(fill = "transparent", colour = NA),
    # change y axis title to bold
    axis.title.y = element_text(size = 20, face = "bold"),
    # change x axis elements to bold
    axis.text.x = element_text(size = 10, face = "bold"),
  )

class_df2
# save the barplot as pdf, transparent background, high resolution
ggsave("class_df2.png",
  plot = class_df2, device = "png",
  width = 45, height = 20, units = "cm", dpi = 1000, bg = "transparent"
)

classes <- unlist(unique(df2_stats$Class))
classes

strpattern <- as.character(classes)
# c(as.character(classes[1]),as.character(classes[3]), as.character(classes[6]))
strpattern
# count the needed levels of a factor
number <- length(strpattern)
# repeat the given colors enough times
alpha <- rep(1, length.out = number + 2)
alpha0 <- rep(0, length.out = number + 2)
color <- rep("black", length.out = number + 2)
shape <- rep(21, length.out = number + 2)
fill <- brewer.pal(name = "Set2", 8)

metabolites_to_plot <- c(
  "pyruvate", "maltotetrasose", "maltotriose",
  "nicotinate adenine dinucleotide (NAAD+)",
  "phosphoenolpyruvate (PEP)", "carnitine",
  "glucose", "acetylcarnitine", "N-acetylhistidine",
  "3-phosphoglycerate", "glycerol 3-phosphate",
  "glutamine"
)
alpha_f <- function(df) {
  ifelse(df$padj >= .05, 0.5, 1)
}
sigsd <- df2_stats[df2_stats$padj <= 0.05, ]
regd <- df2_stats[df2_stats$padj > 0.05, ]

volcf <- function(count_data, column, size, strpattern, fill, sig_threshold, alpha, shape,
                  color) {
  log2FoldChange <- padj <- Metabolite <- NULL
  data2 <- count_data
  data2[, column] <- sapply(data2[, column], function(x) replace(x, x %in% strpattern, NA))
  data2[, column] <- factor(data2[, column])
  to_remove <- levels(data2[, column])
  count_data[, column] <- sapply(count_data[, column], function(x) replace(x, x %in% to_remove, NA))
  factor <- count_data[, column]
  factor <- str_replace_na(factor, replacement = "NA")
  count_data[, column] <- factor(count_data[, column])
  count_data[sapply(count_data, is.character)] <- lapply(
    count_data[sapply(count_data, is.character)],
    as.factor
  )
  volcano_plot <- ggplot(count_data, aes(
    x = log2FoldChange, y = -log10(padj),
    text = paste("Metabolite:", Metabolite)
  )) +
    geom_point(size = size, aes(
      fill = factor(factor), alpha = ifelse(padj <= .05, 1, 0.5),
      shape = factor(factor)
    )) +
    scale_fill_manual(values = fill) +
    geom_hline(aes(yintercept = -log10(sig_threshold)), linetype = "dashed") +
    scale_alpha_identity() +
    scale_shape_manual(values = shape) +
    scale_color_manual(values = color)
}

# in df2_stats, find the metabolites for which padj < .005 & abs(log2FoldChange) > 1.5
# nrow(df2_stats[df2_stats$padj < .05 & abs(df2_stats$log2FoldChange) > 0, ])


Volcano_Plot_2 <- volcf(
  count_data = df2_stats, size = 2, column = "Class", sig_threshold = .05,
  # alpha = c(unlist(alpha)),
  strpattern = c(unlist(strpattern)),
  fill = c(unlist((fill))),
  color = c(unlist(color)),
  shape = c(unlist(shape))
) + geom_label_repel(
  aes(
    # label metabolites that are significant and have a log2FoldChange > 1,
    # but do not label any metabolites that start with 1 (they look ugly on the plot and don't add enough information)
    label = ifelse(padj < .01 & abs(log2FoldChange) > 1 &
      !grepl("^1", Metabolite),
    as.character(Metabolite), ""
    )

    # label = ifelse(padj < .01 & abs(log2FoldChange) > 1, as.character(Metabolite), "")
  ),
  box.padding = .1,
  point.padding = 0,
  label.padding = 0.1,
  segment.color = "grey50",
  size = 1.5,
  label.size = 0.1,
  min.segment.length = 0.1
) +
  geom_label_repel(
    aes(label = ifelse(
      is.element(Metabolite, metabolites_to_plot),
      as.character(Metabolite), ""
    )),
    box.padding = .1,
    point.padding = 0,
    label.padding = 0.1,
    segment.color = "grey50",
    size = 1.5,
    label.size = 0.1,
  ) +
  # x axis from -2 to 2
  xlim(-2, 2) +
  theme_bw() +
  theme(
    panel.grid = element_blank(), legend.title = element_blank(),
    # legend.background = element_rect(fill = "transparent"),
    panel.background = element_rect(fill = "transparent"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "transparent", color = NA),
    axis.title = element_text(face = "bold", size = 7),
    legend.text = element_text(face = "bold", size = 5),
    legend.spacing.x = unit(0.01, "cm"),
    legend.spacing.y = unit(0.01, "cm"),
    legend.direction = "horizontal",
    legend.margin = margin(0, 0, 0, 0),
    legend.key = element_rect(fill = "transparent", color = NA),
    legend.box = "horizontal",
    legend.box.margin = margin(0, 0, 0, 0),
    legend.box.background = element_rect(fill = "transparent", color = NA),
    legend.box.spacing = unit(0.001, "cm"),
    # position legend in the bottom left corner
    legend.position = "top",
    # add bounding box around the entire legend
    legend.background = element_rect(
      color = "black", # Border color
      linewidth = .25, # Border size
      fill = "transparent" # No background color
    ),
    axis.text = element_text(face = "bold", size = 5),
  )
Volcano_Plot_2
# save plot as png, transparent background, highest resolution
ggsave(
  filename = "Volcano_Plot_2.png", plot = Volcano_Plot_2, width = 7, height = 4,
  units = "in", dpi = 1000, bg = "transparent"
)

count_data_df2 <- count_data_df2[, c("Subclass_1", "Significant_Changes", "neg")]
color_f <- c("dodgerblue2", "firebrick2", "darkgoldenrod")

df2_log <- df2
df2_log <- log(df2_log[, 3:17])
df2_log <- cbind(df2[, 1:2], df2_log)
df2_log <- df2_log[rowSums(is.na(df2_log[, 3:17])) < 1, ]

PCA_data <- function(count_data, metadata, variable, color, response_variable) {
  rownames(count_data) <- count_data[, response_variable]
  count_data[, response_variable] <- NULL
  data_Int <- count_data[sapply(count_data, function(x) is.numeric(x))]
  # Transform for 'normalization' and T test
  data_Transpose <- as.data.frame(t(data_Int))
  data_Transpose <- as.data.frame(cbind(Sample = rownames(data_Transpose), data_Transpose))
  data_Transpose[, variable] <- metadata[, variable][match(metadata$Sample, data_Transpose$Sample)]
  data_Numeric <- data_Transpose[, !names(data_Transpose) %in% c(variable, "Sample")]
  data_Numeric <- data.frame(lapply(data_Numeric, function(x) as.numeric(as.character(x))), check.names = F, row.names = rownames(data_Numeric))
  return(prcomp(data_Numeric))
}
PCA_plot_fola <- function(count_data, metadata, variable, color, response_variable) {
  rownames(count_data) <- count_data[, response_variable]
  count_data[, response_variable] <- NULL
  data_Int <- count_data[sapply(count_data, function(x) is.numeric(x))]
  # Transform for 'normalization' and T test
  data_Transpose <- as.data.frame(t(data_Int))
  data_Transpose <- as.data.frame(cbind(Sample = rownames(data_Transpose), data_Transpose))
  data_Transpose[, variable] <- metadata[, variable][match(metadata$Sample, data_Transpose$Sample)]
  data_Numeric <- data_Transpose[, !names(data_Transpose) %in% c(variable, "Sample")]
  data_Numeric <- data.frame(lapply(data_Numeric, function(x) as.numeric(as.character(x))), check.names = F, row.names = rownames(data_Numeric))

  Plot <- autoplot(prcomp(data_Numeric),
    data = data_Transpose, colour = color,
    frame = TRUE, frame.type = "norm"
  )
  return(Plot)
}
PCA_data2 <- PCA_data(
  count_data = df2_log,
  metadata = metadatafr,
  variable = "PLOT_NAME", color = "PLOT_NAME",
  response_variable = "Metabolite"
)
PCA_df2 <- PCA_plot_fola(
  count_data = df2_log,
  metadata = metadatafr,
  variable = "PLOT_NAME", color = "PLOT_NAME",
  response_variable = "Metabolite"
) + theme_bw() +
  theme(
    panel.grid = element_blank(), legend.title = element_blank(),
    legend.background = element_rect(fill = "transparent"),
    legend.position = c(0.85, 0.2),
    panel.background = element_rect(fill = "transparent"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "transparent", color = NA),
    axis.title = element_text(face = "bold"),
    legend.text = element_text(face = "bold", size = 7),
    # increase legend key size
    legend.key.size = unit(0.5, "cm"),
    # increase axis label text size
    axis.text = element_text(face = "bold", size = 5),
    # increase x axis label text size
    axis.title.x = element_text(face = "bold", size = 7),
    # increase y axis label text size
    axis.title.y = element_text(face = "bold", size = 7)
  ) +
  scale_fill_manual(values = color_f) +
  scale_color_manual(values = color_f)

PCA_df2
# save plot as png, transparent background, highest resolution
ggsave(
  filename = "PCA_df2.png", plot = PCA_df2, width = 6.4, height = 3.5,
  units = "in", dpi = 1000, bg = "transparent"
)


# save csv file
write.csv(PCA_data2$x, file = "PCA_data2.csv")
write.csv(PCA_data2$rotation, file = "PCA_data2_rotation.csv")
write.csv(PCA_data2$center, file = "PCA_data2_center.csv")
write.csv(PCA_data2$scale, file = "PCA_data2_scale.csv")
write.csv(PCA_data2$sdev, file = "PCA_data2_sdev.csv")



heatmap_class <- plot_heatmap(
  count_data = df2,
  metadata = metadatafr,
  Factor = "PLOT_NAME",
  response_variable = "Metabolite",
  log_transform = TRUE,
  high_color = "white",
  low_color = "midnightblue",
  aggregate_by = "Subclass_1"
) + theme(
  axis.text.x = element_text(angle = 30, hjust = 1, vjust = 1, size = 6),
  axis.text.y = element_text(size = 6)
)
heatmap_class
df1_glyc <- subset(df2, Subclass_1 == "Glycolysis, Gluconeogenesis, and Pyruvate Metabolism")
boxplot_class <- plot_boxplot(
  count_data = df1_glyc, metadata = metadatafr,
  log_transform = TRUE, Factor = "PLOT_NAME",
  response_variable = "Metabolite",
  fill_list = c("firebrick2", "dodgerblue2", "darkgoldenrod1")
)
boxplot_class
