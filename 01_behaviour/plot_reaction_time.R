repo <- normalizePath(".", mustWork=TRUE)
stopifnot(dir.exists(file.path(repo,"data")))
dir.create(file.path(repo,"outputs","behaviour"),recursive=TRUE,showWarnings=FALSE)
setwd(file.path(repo,"outputs","behaviour"))
set.seed(1)
# ============================================================
# Subject-level Mean Reaction Time violin plots
#
# Conditions:
#   Responded_Supraliminal_Go
#   Responded_Subliminal_Go
#   Responded_Supraliminal_NoGo
#   Responded_Subliminal_NoGo
#   Responded_Catch
#
# Each dot = one participant's mean reaction time
#
# Violin + individual subjects + boxplot + mean + median
# ============================================================

library(tidyverse)
library(ggplot2)
library(viridis)


# ------------------------------------------------------------
# 1. Read subject-level CSV file
# ------------------------------------------------------------

file_path <- file.path(repo, "outputs", "behaviour", "ReactionTime_Visit1_AllSubjects_SubjectSummary_Long.csv")

RT <- read.csv(
  file_path,
  header = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("NA", "NaN", ""),
  check.names = FALSE
)


# ------------------------------------------------------------
# 2. Check data
# ------------------------------------------------------------

print(names(RT))
print(dim(RT))
head(RT)


# ------------------------------------------------------------
# 3. Clean data
# ------------------------------------------------------------

RT <- RT %>%
  mutate(
    SubjectID = as.character(SubjectID),
    Group = as.character(Group),
    Condition = as.character(Condition),
    MeanReactionTime_ms = as.numeric(MeanReactionTime_ms)
  ) %>%
  filter(
    !is.na(SubjectID),
    !is.na(Condition),
    !is.na(MeanReactionTime_ms)
  )


# ------------------------------------------------------------
# 4. Define condition order
#
# Go:
#   Supraliminal
#   Subliminal
#
# No-Go:
#   Supraliminal
#   Subliminal
#
# Catch
# ------------------------------------------------------------

condition_order <- c(
  "Responded_Supraliminal_Go",
  "Responded_Subliminal_Go",
  "Responded_Supraliminal_NoGo",
  "Responded_Subliminal_NoGo",
  "Responded_Catch"
)

RT$Condition <- factor(
  RT$Condition,
  levels = condition_order
)


# ------------------------------------------------------------
# 5. Make sure each subject has only one value per condition
# ------------------------------------------------------------

duplicate_check <- RT %>%
  count(SubjectID, Condition) %>%
  filter(n > 1)

if (nrow(duplicate_check) > 0) {
  warning("Some subjects have more than one row for a condition.")
  print(duplicate_check)
}


# ------------------------------------------------------------
# 6. Define equal x positions
# ------------------------------------------------------------

position_map <- c(
  "Responded_Supraliminal_Go"   = 1,
  "Responded_Subliminal_Go"     = 2,
  "Responded_Supraliminal_NoGo" = 3,
  "Responded_Subliminal_NoGo"   = 4,
  "Responded_Catch"              = 5
)

RT <- RT %>%
  mutate(
    x_pos = unname(
      position_map[as.character(Condition)]
    )
  )


# ------------------------------------------------------------
# 7. Check conditions and number of subjects
# ------------------------------------------------------------

cat("\nNumber of observations per condition:\n")
print(
  RT %>%
    count(Condition)
)

cat("\nNumber of unique subjects:\n")
print(
  n_distinct(RT$SubjectID)
)

cat("\nAny unrecognized conditions?\n")
print(
  sum(is.na(RT$x_pos))
)


# ------------------------------------------------------------
# 8. Descriptive statistics across subjects
# ------------------------------------------------------------

summary_RT <- RT %>%
  group_by(Condition, x_pos) %>%
  summarise(
    N = n(),
    
    Mean = mean(
      MeanReactionTime_ms,
      na.rm = TRUE
    ),
    
    SD = sd(
      MeanReactionTime_ms,
      na.rm = TRUE
    ),
    
    Median = median(
      MeanReactionTime_ms,
      na.rm = TRUE
    ),
    
    Q1 = quantile(
      MeanReactionTime_ms,
      0.25,
      na.rm = TRUE
    ),
    
    Q3 = quantile(
      MeanReactionTime_ms,
      0.75,
      na.rm = TRUE
    ),
    
    Min = min(
      MeanReactionTime_ms,
      na.rm = TRUE
    ),
    
    Max = max(
      MeanReactionTime_ms,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(summary_RT)


# ------------------------------------------------------------
# 9. Colors
#
# Same general color scheme as accuracy figure
# ------------------------------------------------------------

plot_colors <- viridis(
  5,
  option = "D",
  begin = 0.05,
  end = 0.95
)

names(plot_colors) <- condition_order


# ------------------------------------------------------------
# 10. Create plot
# ------------------------------------------------------------

p_RT <- ggplot(
  RT,
  aes(
    x = x_pos,
    y = MeanReactionTime_ms,
    group = Condition,
    fill = Condition
  )
) +
  
  # ----------------------------------------------------------
# Violin = distribution of subject mean RTs
# ----------------------------------------------------------

geom_violin(
  width = 0.80,
  trim = FALSE,
  alpha = 0.65,
  color = "black",
  linewidth = 0.4
) +
  
  # ----------------------------------------------------------
# Individual subjects
# Each dot = one participant
# ----------------------------------------------------------

geom_jitter(
  aes(x = x_pos),
  width = 0.07,
  height = 0,
  size = 1.5,
  alpha = 0.45,
  color = "black"
) +
  
  # ----------------------------------------------------------
# Boxplot
#
# White box = Q1-Q3
# Whiskers = up to 1.5 x IQR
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
#
# Equal spacing between all violins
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
  
  expand = expansion(
    mult = c(0, 0)
  )
) +
  
  # ----------------------------------------------------------
# Y axis
# ----------------------------------------------------------

scale_y_continuous(
  expand = expansion(
    mult = c(0.02, 0.05)
  )
) +
  
  # ----------------------------------------------------------
# Labels
# ----------------------------------------------------------

labs(
  x = NULL,
  y = "Mean Reaction Time (ms)"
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
# Go group label
# ----------------------------------------------------------

annotate(
  "text",
  x = 1.5,
  y = -Inf,
  label = "Go",
  fontface = "bold",
  size = 5.2,
  vjust = 4.2
) +
  
  # ----------------------------------------------------------
# No-Go group label
# ----------------------------------------------------------

annotate(
  "text",
  x = 3.5,
  y = -Inf,
  label = "No-Go",
  fontface = "bold",
  size = 5.2,
  vjust = 4.2
) +
  
  # ----------------------------------------------------------
# X-axis title
# ----------------------------------------------------------

annotate(
  "text",
  x = 3,
  y = -Inf,
  label = "Trial Type",
  fontface = "bold",
  size = 5.5,
  vjust = 7
) +
  
  coord_cartesian(
    clip = "off"
  )


# ------------------------------------------------------------
# 11. Display plot
# ------------------------------------------------------------

print(p_RT)


# ------------------------------------------------------------
# 12. Save PNG
# ------------------------------------------------------------

ggsave(
  filename = "ReactionTime_SubjectMeans_Violin.png",
  plot = p_RT,
  width = 9,
  height = 6.5,
  units = "in",
  dpi = 600
)


# ------------------------------------------------------------
# 13. Save PDF
# ------------------------------------------------------------

ggsave(
  filename = "ReactionTime_SubjectMeans_Violin.pdf",
  plot = p_RT,
  width = 9,
  height = 6.5,
  units = "in"
)


writeLines(capture.output(sessionInfo()), "plot_reaction_time_session.txt")
