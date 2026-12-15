repo <- normalizePath(".", mustWork=TRUE)
stopifnot(dir.exists(file.path(repo,"data")))
dir.create(file.path(repo,"outputs","behaviour"),recursive=TRUE,showWarnings=FALSE)
setwd(file.path(repo,"outputs","behaviour"))
set.seed(1)
# ============================================================
# D-PRIME VIOLIN PLOT
#
# Conditions:
#   dPrime_Supraliminal
#   dPrime_Subliminal
#
# Plot includes:
#   - Violin distribution
#   - Individual participant points
#   - Within-subject connecting lines
#   - Boxplot (IQR)
#   - Mean (red line)
#   - Median (black line)
#
# Colors:
#   Supraliminal = Blue
#   Subliminal   = Orange
# ============================================================


# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------

library(tidyverse)
library(ggplot2)


# ------------------------------------------------------------
# 2. Read CSV file
# ------------------------------------------------------------

file_path <- file.path(repo, "data", "behaviour", "dPrime.csv")

dprime <- read.csv(
  file_path,
  header = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("NA", "NaN", ""),
  check.names = FALSE
)


# Check data
print(names(dprime))
print(dim(dprime))
head(dprime)


# ------------------------------------------------------------
# 3. Convert columns to numeric
# ------------------------------------------------------------

dprime$dPrime_Supraliminal <- as.numeric(
  dprime$dPrime_Supraliminal
)

dprime$dPrime_Subliminal <- as.numeric(
  dprime$dPrime_Subliminal
)


# ------------------------------------------------------------
# 4. Convert from wide to long format
# ------------------------------------------------------------

dprime_long <- dprime %>%
  
  pivot_longer(
    cols = c(
      dPrime_Supraliminal,
      dPrime_Subliminal
    ),
    names_to = "Condition",
    values_to = "dPrime"
  ) %>%
  
  filter(
    !is.na(dPrime)
  )


# ------------------------------------------------------------
# 5. Define condition order
# ------------------------------------------------------------

dprime_long$Condition <- factor(
  dprime_long$Condition,
  levels = c(
    "dPrime_Supraliminal",
    "dPrime_Subliminal"
  )
)


# ------------------------------------------------------------
# 6. Define x positions
# ------------------------------------------------------------

position_map <- c(
  "dPrime_Supraliminal" = 1,
  "dPrime_Subliminal"   = 2
)

dprime_long <- dprime_long %>%
  
  mutate(
    x_pos = unname(
      position_map[as.character(Condition)]
    )
  )


# ------------------------------------------------------------
# 7. Descriptive statistics
# ------------------------------------------------------------

summary_dprime <- dprime_long %>%
  
  group_by(
    Condition,
    x_pos
  ) %>%
  
  summarise(
    N = n(),
    
    Mean = mean(
      dPrime,
      na.rm = TRUE
    ),
    
    SD = sd(
      dPrime,
      na.rm = TRUE
    ),
    
    Median = median(
      dPrime,
      na.rm = TRUE
    ),
    
    Q1 = quantile(
      dPrime,
      0.25,
      na.rm = TRUE
    ),
    
    Q3 = quantile(
      dPrime,
      0.75,
      na.rm = TRUE
    ),
    
    Min = min(
      dPrime,
      na.rm = TRUE
    ),
    
    Max = max(
      dPrime,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


print(summary_dprime)


# ------------------------------------------------------------
# 8. Colors
#
# Blue   = Supraliminal
# Orange = Subliminal
# ------------------------------------------------------------

plot_colors <- c(
  "dPrime_Supraliminal" = "#4C78A8",
  "dPrime_Subliminal"   = "#F58518"
)


# ------------------------------------------------------------
# 9. Create plot
# ------------------------------------------------------------

p_dprime <- ggplot(
  dprime_long,
  aes(
    x = x_pos,
    y = dPrime
  )
) +
  
  # ----------------------------------------------------------
# Violin = distribution
# ----------------------------------------------------------

geom_violin(
  aes(
    group = Condition,
    fill = Condition
  ),
  width = 0.80,
  trim = FALSE,
  alpha = 0.65,
  color = "black",
  linewidth = 0.4
) +
  
  
  # ----------------------------------------------------------
# Connect the SAME participant between conditions
#
# Lines are drawn before points/boxplots so they remain
# visually in the background.
# ----------------------------------------------------------

geom_line(
  aes(
    group = SubjectID
  ),
  color = "grey40",
  linewidth = 0.45,
  alpha = 0.45
) +
  
  
  # ----------------------------------------------------------
# Individual participant values
# ----------------------------------------------------------

geom_point(
  aes(
    fill = Condition
  ),
  shape = 21,
  size = 2.2,
  stroke = 0.35,
  color = "black",
  alpha = 0.80
) +
  
  
  # ----------------------------------------------------------
# Boxplot
#
# White box = IQR
# Whiskers = 1.5 x IQR
# ----------------------------------------------------------

geom_boxplot(
  aes(
    group = Condition
  ),
  width = 0.16,
  fill = "white",
  alpha = 0.80,
  color = "black",
  linewidth = 0.5,
  outlier.shape = NA
) +
  
  
  # ----------------------------------------------------------
# Mean = red horizontal line
# ----------------------------------------------------------

stat_summary(
  aes(
    group = Condition
  ),
  fun = mean,
  geom = "crossbar",
  width = 0.20,
  color = "red",
  linewidth = 0.9,
  fatten = 0
) +
  
  
  # ----------------------------------------------------------
# Median = black horizontal line
# ----------------------------------------------------------

stat_summary(
  aes(
    group = Condition
  ),
  fun = median,
  geom = "crossbar",
  width = 0.20,
  color = "black",
  linewidth = 0.9,
  fatten = 0
) +
  
  
  # ----------------------------------------------------------
# Manual colors
# ----------------------------------------------------------

scale_fill_manual(
  values = plot_colors
) +
  
  
  # ----------------------------------------------------------
# X axis
# ----------------------------------------------------------

scale_x_continuous(
  breaks = c(
    1,
    2
  ),
  
  labels = c(
    "Supraliminal",
    "Subliminal"
  ),
  
  limits = c(
    0.5,
    2.5
  ),
  
  expand = expansion(
    mult = c(
      0,
      0
    )
  )
) +
  
  
  # ----------------------------------------------------------
# Y axis
# ----------------------------------------------------------

scale_y_continuous(
  expand = expansion(
    mult = c(
      0.03,
      0.05
    )
  )
) +
  
  
  # ----------------------------------------------------------
# Axis labels
# ----------------------------------------------------------

labs(
  x = "Condition",
  y = expression(d^minute)
) +
  
  
  # ----------------------------------------------------------
# Theme
# ----------------------------------------------------------

theme_classic(
  base_size = 14
) +
  
  theme(
    
    legend.position = "none",
    
    axis.text.x = element_text(
      face = "bold",
      size = 12
    ),
    
    axis.text.y = element_text(
      face = "bold",
      size = 12
    ),
    
    axis.title.x = element_text(
      face = "bold",
      size = 14,
      margin = margin(
        t = 10
      )
    ),
    
    axis.title.y = element_text(
      face = "bold",
      size = 14,
      margin = margin(
        r = 10
      )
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
      b = 20,
      l = 20
    )
  )


# ------------------------------------------------------------
# 10. Display plot
# ------------------------------------------------------------

print(p_dprime)


# ------------------------------------------------------------
# 11. Save PNG
# ------------------------------------------------------------

ggsave(
  filename = "dPrime_Violin_Paired.png",
  plot = p_dprime,
  width = 6.5,
  height = 6,
  units = "in",
  dpi = 600
)


# ------------------------------------------------------------
# 12. Save PDF
# ------------------------------------------------------------

ggsave(
  filename = "dPrime_Violin_Paired.pdf",
  plot = p_dprime,
  width = 6.5,
  height = 6,
  units = "in"
)


# ------------------------------------------------------------
# 13. Save descriptive statistics
# ------------------------------------------------------------

write.csv(
  summary_dprime,
  "dPrime_DescriptiveStatistics.csv",
  row.names = FALSE
)












writeLines(capture.output(sessionInfo()), "plot_dprime_session.txt")
