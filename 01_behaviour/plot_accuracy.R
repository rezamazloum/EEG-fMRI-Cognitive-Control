repo <- normalizePath(".", mustWork=TRUE)
stopifnot(dir.exists(file.path(repo,"data")))
dir.create(file.path(repo,"outputs","behaviour"),recursive=TRUE,showWarnings=FALSE)
setwd(file.path(repo,"outputs","behaviour"))
set.seed(1)
# ============================================================
# Accuracy violin plots
# Equal spacing between all conditions
# Violin + individual subjects + boxplot + mean + median
# ============================================================

library(tidyverse)
library(ggplot2)
library(viridis)

# ------------------------------------------------------------
# 1. Read CSV file
# ------------------------------------------------------------

file_path <- file.path(repo, "data", "behaviour", "Accuracy.csv")

Accuracy <- read.csv(
  file_path,
  header = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("NA", "NaN", ""),
  check.names = FALSE
)

# Check that the file was read correctly
print(names(Accuracy))
print(dim(Accuracy))
head(Accuracy)


# ------------------------------------------------------------
# 2. Convert from wide to long format
# ------------------------------------------------------------

data_long <- Accuracy %>%
  pivot_longer(
    cols = c(
      Supraliminal_Go,
      Subliminal_Go,
      Supraliminal_NOGO,
      Subliminal_NOGO,
      Catch
    ),
    names_to = "TrialType",
    values_to = "Accuracy"
  ) %>%
  filter(!is.na(Accuracy))


# ------------------------------------------------------------
# 3. Define equal x positions
# ------------------------------------------------------------

position_map <- c(
  "Supraliminal_Go"   = 1,
  "Subliminal_Go"     = 2,
  "Supraliminal_NOGO" = 3,
  "Subliminal_NOGO"   = 4,
  "Catch"              = 5
)

data_long <- data_long %>%
  mutate(
    x_pos = unname(position_map[TrialType])
  )


# ------------------------------------------------------------
# 4. Descriptive statistics
# ------------------------------------------------------------

summary_accuracy <- data_long %>%
  group_by(TrialType, x_pos) %>%
  summarise(
    N      = n(),
    Mean   = mean(Accuracy, na.rm = TRUE),
    SD     = sd(Accuracy, na.rm = TRUE),
    Median = median(Accuracy, na.rm = TRUE),
    Q1     = quantile(Accuracy, 0.25, na.rm = TRUE),
    Q3     = quantile(Accuracy, 0.75, na.rm = TRUE),
    Min    = min(Accuracy, na.rm = TRUE),
    Max    = max(Accuracy, na.rm = TRUE),
    .groups = "drop"
  )

print(summary_accuracy)


# ------------------------------------------------------------
# 5. Colors
# ------------------------------------------------------------

plot_colors <- viridis(
  5,
  option = "D",
  begin = 0.05,
  end = 0.95
)

names(plot_colors) <- c(
  "Supraliminal_Go",
  "Subliminal_Go",
  "Supraliminal_NOGO",
  "Subliminal_NOGO",
  "Catch"
)


# ------------------------------------------------------------
# 6. Create plot
# ------------------------------------------------------------

p_accuracy <- ggplot(
  data_long,
  aes(
    x = x_pos,
    y = Accuracy,
    group = TrialType,
    fill = TrialType
  )
) +
  
  # ----------------------------------------------------------
# Violin = full distribution
# ----------------------------------------------------------
geom_violin(
  width = 0.80,
  trim = FALSE,
  alpha = 0.65,
  color = "black",
  linewidth = 0.4
) +
  
  # ----------------------------------------------------------
# Individual participant data points
# ----------------------------------------------------------
geom_jitter(
  aes(x = x_pos),
  width = 0.07,
  height = 0,
  size = 1.5,
  alpha = 0.40,
  color = "black"
) +
  
  # ----------------------------------------------------------
# Boxplot
# White box = interquartile range
# Whiskers = 1.5 x IQR
# ----------------------------------------------------------
geom_boxplot(
  aes(x = x_pos),
  width = 0.16,
  fill = "white",
  alpha = 0.75,
  color = "black",
  linewidth = 0.5,
  outlier.shape = NA
) +
  
  # ----------------------------------------------------------
# Mean = red horizontal line
# ----------------------------------------------------------
stat_summary(
  aes(x = x_pos),
  fun = mean,
  geom = "crossbar",
  width = 0.20,
  color = "red",
  linewidth = 0.8,
  fatten = 0
) +
  
  # ----------------------------------------------------------
# Median = black horizontal line
# ----------------------------------------------------------
stat_summary(
  aes(x = x_pos),
  fun = median,
  geom = "crossbar",
  width = 0.20,
  color = "black",
  linewidth = 0.9,
  fatten = 0
) +
  
  # ----------------------------------------------------------
# Colors
# ----------------------------------------------------------
scale_fill_manual(
  values = plot_colors
) +
  
  # ----------------------------------------------------------
# X axis
# ----------------------------------------------------------
scale_x_continuous(
  breaks = c(1, 2, 3, 4, 5),
  labels = c(
    "Supraliminal",
    "Subliminal",
    "Supraliminal",
    "Subliminal",
    "Catch"
  ),
  limits = c(0.5, 5.5),
  expand = expansion(mult = c(0, 0))
) +
  
  # ----------------------------------------------------------
# Y axis
# ----------------------------------------------------------
scale_y_continuous(
  limits = c(0, 103),
  breaks = c(0, 25, 50, 75, 100),
  expand = expansion(mult = c(0, 0))
) +
  
  labs(
    x = NULL,
    y = "Accuracy (%)"
  ) +
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------
theme_classic(base_size = 14) +
  
  theme(
    legend.position = "none",
    
    axis.text.x = element_text(
      face = "bold",
      size = 12,
      angle = 0,
      vjust = 0.5
    ),
    
    axis.text.y = element_text(
      face = "bold",
      size = 12
    ),
    
    axis.title.y = element_text(
      face = "bold",
      size = 14,
      margin = margin(r = 10)
    ),
    
    axis.line = element_line(
      color = "black",
      linewidth = 0.6
    ),
    
    axis.ticks = element_line(
      color = "black"
    ),
    
    plot.margin = margin(
      t = 20,
      r = 20,
      b = 95,
      l = 20
    )
  ) +
  
  # ----------------------------------------------------------
# Bracket + label for Go
# ----------------------------------------------------------
annotate(
  "segment",
  x = 0.95,
  xend = 2.05,
  y = -5,
  yend = -5,
  linewidth = 0.5
) +
  
  annotate(
    "segment",
    x = 0.95,
    xend = 0.95,
    y = -5,
    yend = -3.5,
    linewidth = 0.5
  ) +
  
  annotate(
    "segment",
    x = 2.05,
    xend = 2.05,
    y = -5,
    yend = -3.5,
    linewidth = 0.5
  ) +
  
  annotate(
    "text",
    x = 1.5,
    y = -10,
    label = "Go",
    fontface = "bold",
    size = 5.2
  ) +
  
  # ----------------------------------------------------------
# Bracket + label for No-Go
# ----------------------------------------------------------
annotate(
  "segment",
  x = 2.95,
  xend = 4.05,
  y = -5,
  yend = -5,
  linewidth = 0.5
) +
  
  annotate(
    "segment",
    x = 2.95,
    xend = 2.95,
    y = -5,
    yend = -3.5,
    linewidth = 0.5
  ) +
  
  annotate(
    "segment",
    x = 4.05,
    xend = 4.05,
    y = -5,
    yend = -3.5,
    linewidth = 0.5
  ) +
  
  annotate(
    "text",
    x = 3.5,
    y = -10,
    label = "No-Go",
    fontface = "bold",
    size = 5.2
  ) +
  
  # ----------------------------------------------------------
# Main x-axis title
# ----------------------------------------------------------
annotate(
  "text",
  x = 3,
  y = -16,
  label = "Trial Type",
  fontface = "bold",
  size = 5.5
) +
  
  # Allow annotations below x-axis
  coord_cartesian(
    ylim = c(0, 103),
    clip = "off"
  )


# ------------------------------------------------------------
# 7. Display plot
# ------------------------------------------------------------

print(p_accuracy)


# ------------------------------------------------------------
# 8. Save PNG
# ------------------------------------------------------------

ggsave(
  filename = "Accuracy_Violin_EqualSpacing.png",
  plot = p_accuracy,
  width = 9,
  height = 6.5,
  units = "in",
  dpi = 600
)


# ------------------------------------------------------------
# 9. Save PDF
# ------------------------------------------------------------

ggsave(
  filename = "Accuracy_Violin_EqualSpacing.pdf",
  plot = p_accuracy,
  width = 9,
  height = 6.5,
  units = "in"
)

writeLines(capture.output(sessionInfo()), "plot_accuracy_session.txt")
