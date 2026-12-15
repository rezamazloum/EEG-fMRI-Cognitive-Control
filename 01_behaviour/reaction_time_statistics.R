repo <- normalizePath(".", mustWork=TRUE)
stopifnot(dir.exists(file.path(repo,"data")))
dir.create(file.path(repo,"outputs","behaviour"),recursive=TRUE,showWarnings=FALSE)
setwd(file.path(repo,"outputs","behaviour"))
set.seed(1)
# ============================================================
# REACTION TIME STATISTICAL ANALYSIS
#
# Primary analysis:
# 2 x 2 repeated-measures ANOVA
#
# Within-subject factors:
#   Condition: Supraliminal vs Subliminal
#   Stimulus:  Go vs No-Go
#
# Catch trials are summarized separately.
#
# Compatible with older R versions:
# NO emmeans package required
# ============================================================


# ============================================================
# 0. LOAD PACKAGES
# ============================================================

library(tidyverse)
library(afex)
library(rstatix)
library(writexl)


# ============================================================
# 1. GENERAL SETTINGS
# ============================================================

afex_options(type = 3)

ALPHA <- 0.05
LOW_TRIAL_THRESHOLD <- 5


# ============================================================
# 2. FILE PATHS
# ============================================================

mean_file <- file.path(repo, "outputs", "behaviour", "ReactionTime_Visit1_AllSubjects_SubjectMeans.csv")

summary_file <- file.path(repo, "outputs", "behaviour", "ReactionTime_Visit1_AllSubjects_SubjectSummary_Long.csv")


# ============================================================
# 3. READ SUBJECT-MEAN DATA
# ============================================================

RT_wide <- read.csv(
  mean_file,
  header = TRUE,
  stringsAsFactors = FALSE,
  na.strings = c("NA", "NaN", ""),
  check.names = FALSE
)

cat("\n========================================\n")
cat("INPUT DATA\n")
cat("========================================\n")

print(names(RT_wide))
print(dim(RT_wide))
print(head(RT_wide))


# ============================================================
# 4. CONVERT SUBJECT-MEAN DATA TO LONG FORMAT
# ============================================================

RT_long <- RT_wide %>%
  
  pivot_longer(
    cols = c(
      Responded_Supraliminal_Go,
      Responded_Subliminal_Go,
      Responded_Supraliminal_NoGo,
      Responded_Subliminal_NoGo,
      Responded_Catch
    ),
    names_to = "TrialType",
    values_to = "MeanRT"
  ) %>%
  
  mutate(
    
    Condition = case_when(
      grepl("Supraliminal", TrialType) ~ "Supraliminal",
      grepl("Subliminal", TrialType)   ~ "Subliminal",
      grepl("Catch", TrialType)        ~ "Catch"
    ),
    
    Stimulus = case_when(
      grepl("_Go$", TrialType)   ~ "Go",
      grepl("_NoGo$", TrialType) ~ "NoGo",
      grepl("Catch", TrialType)  ~ "Catch"
    )
  )


# ============================================================
# 5. SET FACTOR ORDER
# ============================================================

RT_long$Condition <- factor(
  RT_long$Condition,
  levels = c(
    "Supraliminal",
    "Subliminal",
    "Catch"
  )
)

RT_long$Stimulus <- factor(
  RT_long$Stimulus,
  levels = c(
    "Go",
    "NoGo",
    "Catch"
  )
)


# ============================================================
# 6. BASIC DATA CHECKS
# ============================================================

cat("\n========================================\n")
cat("BASIC DATA CHECKS\n")
cat("========================================\n")

cat("\nUnique subjects:\n")
print(length(unique(RT_long$SubjectID)))

cat("\nObservations per trial type:\n")
print(
  RT_long %>%
    count(TrialType)
)

cat("\nMissing mean RT values:\n")
print(
  RT_long %>%
    summarise(
      Missing = sum(is.na(MeanRT))
    )
)


# ============================================================
# 7. DESCRIPTIVE STATISTICS
# ============================================================

descriptive_RT <- RT_long %>%
  
  group_by(TrialType) %>%
  
  summarise(
    
    N = sum(!is.na(MeanRT)),
    
    Mean = mean(
      MeanRT,
      na.rm = TRUE
    ),
    
    SD = sd(
      MeanRT,
      na.rm = TRUE
    ),
    
    SEM = SD / sqrt(N),
    
    Median = median(
      MeanRT,
      na.rm = TRUE
    ),
    
    Q1 = quantile(
      MeanRT,
      0.25,
      na.rm = TRUE
    ),
    
    Q3 = quantile(
      MeanRT,
      0.75,
      na.rm = TRUE
    ),
    
    Min = min(
      MeanRT,
      na.rm = TRUE
    ),
    
    Max = max(
      MeanRT,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


cat("\n========================================\n")
cat("DESCRIPTIVE STATISTICS\n")
cat("========================================\n")

print(descriptive_RT)


# ============================================================
# 8. CREATE 2 x 2 FACTORIAL DATASET
#
# Catch is excluded from the factorial ANOVA
# ============================================================

RT_factorial <- RT_long %>%
  
  filter(
    Condition != "Catch",
    Stimulus != "Catch"
  ) %>%
  
  droplevels()


RT_factorial$Condition <- factor(
  RT_factorial$Condition,
  levels = c(
    "Supraliminal",
    "Subliminal"
  )
)

RT_factorial$Stimulus <- factor(
  RT_factorial$Stimulus,
  levels = c(
    "Go",
    "NoGo"
  )
)


# ============================================================
# 9. COMPLETE-CASE CHECK
#
# Conventional repeated-measures ANOVA requires all four cells
# per participant.
# ============================================================

complete_check <- RT_factorial %>%
  
  filter(
    !is.na(MeanRT)
  ) %>%
  
  count(
    SubjectID
  )


cat("\n========================================\n")
cat("NUMBER OF AVAILABLE CELLS PER SUBJECT\n")
cat("========================================\n")

print(
  table(
    complete_check$n
  )
)


complete_subjects <- complete_check %>%
  
  filter(
    n == 4
  ) %>%
  
  pull(
    SubjectID
  )


RT_complete <- RT_factorial %>%
  
  filter(
    SubjectID %in% complete_subjects,
    !is.na(MeanRT)
  )


cat("\nNumber of complete subjects used in primary ANOVA:\n")

print(
  length(
    unique(
      RT_complete$SubjectID
    )
  )
)


# ============================================================
# 10. NORMALITY BY CELL
# ============================================================

normality_cells <- RT_complete %>%
  
  group_by(
    Condition,
    Stimulus
  ) %>%
  
  shapiro_test(
    MeanRT
  )


cat("\n========================================\n")
cat("SHAPIRO-WILK NORMALITY BY CELL\n")
cat("========================================\n")

print(normality_cells)


# ============================================================
# 11. CREATE WIDE FORMAT FOR PAIRED COMPARISONS
# ============================================================

RT_pairs <- RT_complete %>%
  
  select(
    SubjectID,
    Condition,
    Stimulus,
    MeanRT
  ) %>%
  
  unite(
    "Cell",
    Condition,
    Stimulus,
    sep = "_"
  ) %>%
  
  pivot_wider(
    names_from = Cell,
    values_from = MeanRT
  )


# ============================================================
# 12. CALCULATE PAIRED DIFFERENCE SCORES
# ============================================================

RT_pairs <- RT_pairs %>%
  
  mutate(
    
    Diff_Supra_Sub_Go =
      Supraliminal_Go -
      Subliminal_Go,
    
    Diff_Supra_Sub_NoGo =
      Supraliminal_NoGo -
      Subliminal_NoGo,
    
    Diff_Go_NoGo_Supra =
      Supraliminal_Go -
      Supraliminal_NoGo,
    
    Diff_Go_NoGo_Sub =
      Subliminal_Go -
      Subliminal_NoGo
  )


# ============================================================
# 13. SHAPIRO-WILK NORMALITY OF DIFFERENCE SCORES
# ============================================================

normality_differences <- data.frame(
  
  Comparison = c(
    "Supraliminal vs Subliminal - Go",
    "Supraliminal vs Subliminal - NoGo",
    "Go vs NoGo - Supraliminal",
    "Go vs NoGo - Subliminal"
  ),
  
  W = c(
    
    unname(
      shapiro.test(
        RT_pairs$Diff_Supra_Sub_Go
      )$statistic
    ),
    
    unname(
      shapiro.test(
        RT_pairs$Diff_Supra_Sub_NoGo
      )$statistic
    ),
    
    unname(
      shapiro.test(
        RT_pairs$Diff_Go_NoGo_Supra
      )$statistic
    ),
    
    unname(
      shapiro.test(
        RT_pairs$Diff_Go_NoGo_Sub
      )$statistic
    )
  ),
  
  p = c(
    
    shapiro.test(
      RT_pairs$Diff_Supra_Sub_Go
    )$p.value,
    
    shapiro.test(
      RT_pairs$Diff_Supra_Sub_NoGo
    )$p.value,
    
    shapiro.test(
      RT_pairs$Diff_Go_NoGo_Supra
    )$p.value,
    
    shapiro.test(
      RT_pairs$Diff_Go_NoGo_Sub
    )$p.value
  )
)


cat("\n========================================\n")
cat("NORMALITY OF PAIRED DIFFERENCE SCORES\n")
cat("========================================\n")

print(normality_differences)


# ============================================================
# 14. 2 x 2 REPEATED-MEASURES ANOVA
# ============================================================

RT_complete$SubjectID <- factor(
  RT_complete$SubjectID
)


anova_RT <- afex::aov_ez(
  
  id = "SubjectID",
  
  dv = "MeanRT",
  
  data = RT_complete,
  
  within = c(
    "Condition",
    "Stimulus"
  ),
  
  type = 3,
  
  anova_table = list(
    correction = "GG",
    es = "pes"
  ),
  
  return = "afex_aov"
)


cat("\n========================================\n")
cat("2 x 2 REPEATED-MEASURES ANOVA\n")
cat("========================================\n")

print(anova_RT)


# ============================================================
# 15. EXTRACT ANOVA TABLE
# ============================================================

anova_table <- as.data.frame(
  anova_RT$anova_table
)

anova_table$Effect <- rownames(
  anova_table
)

rownames(
  anova_table
) <- NULL


anova_table <- anova_table %>%
  select(
    Effect,
    everything()
  )


cat("\n========================================\n")
cat("ANOVA TABLE\n")
cat("========================================\n")

print(anova_table)


# ============================================================
# 16. FUNCTION FOR PAIRED T-TEST + COHEN'S dz
# ============================================================

paired_stats <- function(
    x,
    y,
    comparison_name
) {
  
  keep <- complete.cases(
    x,
    y
  )
  
  x <- x[keep]
  y <- y[keep]
  
  
  test <- t.test(
    x,
    y,
    paired = TRUE,
    alternative = "two.sided"
  )
  
  
  difference <- x - y
  
  
  # Cohen's dz for paired observations
  cohens_dz <- mean(
    difference
  ) / sd(
    difference
  )
  
  
  data.frame(
    
    Comparison = comparison_name,
    
    N = length(x),
    
    Mean_1 = mean(
      x
    ),
    
    SD_1 = sd(
      x
    ),
    
    Mean_2 = mean(
      y
    ),
    
    SD_2 = sd(
      y
    ),
    
    MeanDifference = mean(
      difference
    ),
    
    SD_Difference = sd(
      difference
    ),
    
    t = unname(
      test$statistic
    ),
    
    df = unname(
      test$parameter
    ),
    
    p = test$p.value,
    
    Cohen_dz = cohens_dz,
    
    CI_low =
      test$conf.int[1],
    
    CI_high =
      test$conf.int[2]
  )
}


# ============================================================
# 17. PLANNED PAIRED T-TESTS
# ============================================================

paired_results <- bind_rows(
  
  paired_stats(
    RT_pairs$Supraliminal_Go,
    RT_pairs$Subliminal_Go,
    "Supraliminal vs Subliminal - Go"
  ),
  
  paired_stats(
    RT_pairs$Supraliminal_NoGo,
    RT_pairs$Subliminal_NoGo,
    "Supraliminal vs Subliminal - NoGo"
  ),
  
  paired_stats(
    RT_pairs$Supraliminal_Go,
    RT_pairs$Supraliminal_NoGo,
    "Go vs NoGo - Supraliminal"
  ),
  
  paired_stats(
    RT_pairs$Subliminal_Go,
    RT_pairs$Subliminal_NoGo,
    "Go vs NoGo - Subliminal"
  )
)


# FDR correction across all four planned tests
paired_results$p_FDR <- p.adjust(
  paired_results$p,
  method = "BH"
)


cat("\n========================================\n")
cat("PAIRED T-TESTS + COHEN'S dz\n")
cat("========================================\n")

print(paired_results)


# ============================================================
# 18. WILCOXON SIGNED-RANK ROBUSTNESS TESTS
# ============================================================

wilcox_1 <- wilcox.test(
  RT_pairs$Supraliminal_Go,
  RT_pairs$Subliminal_Go,
  paired = TRUE,
  exact = FALSE
)

wilcox_2 <- wilcox.test(
  RT_pairs$Supraliminal_NoGo,
  RT_pairs$Subliminal_NoGo,
  paired = TRUE,
  exact = FALSE
)

wilcox_3 <- wilcox.test(
  RT_pairs$Supraliminal_Go,
  RT_pairs$Supraliminal_NoGo,
  paired = TRUE,
  exact = FALSE
)

wilcox_4 <- wilcox.test(
  RT_pairs$Subliminal_Go,
  RT_pairs$Subliminal_NoGo,
  paired = TRUE,
  exact = FALSE
)


wilcoxon_results <- data.frame(
  
  Comparison = c(
    "Supraliminal vs Subliminal - Go",
    "Supraliminal vs Subliminal - NoGo",
    "Go vs NoGo - Supraliminal",
    "Go vs NoGo - Subliminal"
  ),
  
  V = c(
    unname(wilcox_1$statistic),
    unname(wilcox_2$statistic),
    unname(wilcox_3$statistic),
    unname(wilcox_4$statistic)
  ),
  
  p = c(
    wilcox_1$p.value,
    wilcox_2$p.value,
    wilcox_3$p.value,
    wilcox_4$p.value
  )
)


wilcoxon_results$p_FDR <- p.adjust(
  wilcoxon_results$p,
  method = "BH"
)


cat("\n========================================\n")
cat("WILCOXON ROBUSTNESS TESTS\n")
cat("========================================\n")

print(wilcoxon_results)


# ============================================================
# 19. CATCH TRIAL DESCRIPTIVE STATISTICS
# ============================================================

catch_stats <- RT_long %>%
  
  filter(
    TrialType == "Responded_Catch"
  ) %>%
  
  summarise(
    
    N = sum(
      !is.na(
        MeanRT
      )
    ),
    
    Mean = mean(
      MeanRT,
      na.rm = TRUE
    ),
    
    SD = sd(
      MeanRT,
      na.rm = TRUE
    ),
    
    Median = median(
      MeanRT,
      na.rm = TRUE
    ),
    
    Q1 = quantile(
      MeanRT,
      0.25,
      na.rm = TRUE
    ),
    
    Q3 = quantile(
      MeanRT,
      0.75,
      na.rm = TRUE
    ),
    
    Min = min(
      MeanRT,
      na.rm = TRUE
    ),
    
    Max = max(
      MeanRT,
      na.rm = TRUE
    )
  )


cat("\n========================================\n")
cat("CATCH TRIAL DESCRIPTIVE STATISTICS\n")
cat("========================================\n")

print(catch_stats)


# ============================================================
# 20. SENSITIVITY ANALYSIS
#
# Require >=5 valid trials in ALL four factorial conditions
# ============================================================

sensitivity_anova_table <- NULL

sensitivity_n <- NA


if (file.exists(summary_file)) {
  
  RT_summary <- read.csv(
    summary_file,
    header = TRUE,
    stringsAsFactors = FALSE,
    na.strings = c(
      "NA",
      "NaN",
      ""
    ),
    check.names = FALSE
  )
  
  
  RT_sensitivity <- RT_summary %>%
    
    filter(
      
      Condition %in% c(
        "Responded_Supraliminal_Go",
        "Responded_Subliminal_Go",
        "Responded_Supraliminal_NoGo",
        "Responded_Subliminal_NoGo"
      ),
      
      NumberOfTrials >=
        LOW_TRIAL_THRESHOLD,
      
      !is.na(
        MeanReactionTime_ms
      )
    ) %>%
    
    mutate(
      
      Awareness = case_when(
        
        grepl(
          "Supraliminal",
          Condition
        ) ~ "Supraliminal",
        
        grepl(
          "Subliminal",
          Condition
        ) ~ "Subliminal"
      ),
      
      Stimulus = case_when(
        
        grepl(
          "_Go$",
          Condition
        ) ~ "Go",
        
        grepl(
          "_NoGo$",
          Condition
        ) ~ "NoGo"
      )
    )
  
  
  # Subjects need all 4 cells after trial-count criterion
  sensitivity_subjects <- RT_sensitivity %>%
    
    count(
      SubjectID
    ) %>%
    
    filter(
      n == 4
    ) %>%
    
    pull(
      SubjectID
    )
  
  
  RT_sensitivity_complete <- RT_sensitivity %>%
    
    filter(
      SubjectID %in%
        sensitivity_subjects
    )
  
  
  sensitivity_n <- length(
    unique(
      RT_sensitivity_complete$SubjectID
    )
  )
  
  
  cat("\n========================================\n")
  cat("SENSITIVITY ANALYSIS\n")
  cat(">= 5 VALID TRIALS PER CONDITION\n")
  cat("========================================\n")
  
  cat(
    "Number of subjects retained:",
    sensitivity_n,
    "\n"
  )
  
  
  if (
    sensitivity_n >= 5
  ) {
    
    RT_sensitivity_complete$SubjectID <-
      factor(
        RT_sensitivity_complete$SubjectID
      )
    
    
    RT_sensitivity_complete$Awareness <-
      factor(
        RT_sensitivity_complete$Awareness,
        levels = c(
          "Supraliminal",
          "Subliminal"
        )
      )
    
    
    RT_sensitivity_complete$Stimulus <-
      factor(
        RT_sensitivity_complete$Stimulus,
        levels = c(
          "Go",
          "NoGo"
        )
      )
    
    
    sensitivity_anova <- afex::aov_ez(
      
      id = "SubjectID",
      
      dv = "MeanReactionTime_ms",
      
      data =
        RT_sensitivity_complete,
      
      within = c(
        "Awareness",
        "Stimulus"
      ),
      
      type = 3,
      
      anova_table = list(
        correction = "GG",
        es = "pes"
      ),
      
      return = "afex_aov"
    )
    
    
    cat("\nSensitivity ANOVA:\n")
    print(
      sensitivity_anova
    )
    
    
    sensitivity_anova_table <-
      as.data.frame(
        sensitivity_anova$anova_table
      )
    
    
    sensitivity_anova_table$Effect <-
      rownames(
        sensitivity_anova_table
      )
    
    
    rownames(
      sensitivity_anova_table
    ) <- NULL
    
    
    sensitivity_anova_table <-
      sensitivity_anova_table %>%
      select(
        Effect,
        everything()
      )
    
  } else {
    
    warning(
      paste(
        "Too few subjects remain for",
        "the >=5-trial sensitivity ANOVA."
      )
    )
    
  }
  
}


# ============================================================
# 21. EXPORT MAIN RESULTS TO EXCEL
# ============================================================

results_list <- list(
  
  Descriptive_RT =
    descriptive_RT,
  
  ANOVA =
    anova_table,
  
  Paired_Tests =
    paired_results,
  
  Wilcoxon =
    wilcoxon_results,
  
  Normality_Cells =
    normality_cells,
  
  Normality_Differences =
    normality_differences,
  
  Catch_Descriptive =
    catch_stats
)


if (
  !is.null(
    sensitivity_anova_table
  )
) {
  
  results_list$Sensitivity_ANOVA <-
    sensitivity_anova_table
}


write_xlsx(
  results_list,
  "ReactionTime_StatisticalResults.xlsx"
)


# ============================================================
# 22. EXPORT INDIVIDUAL CSV FILES
# ============================================================

write.csv(
  descriptive_RT,
  "ReactionTime_Descriptive.csv",
  row.names = FALSE
)


write.csv(
  anova_table,
  "ReactionTime_ANOVA.csv",
  row.names = FALSE
)


write.csv(
  paired_results,
  "ReactionTime_PairedTests.csv",
  row.names = FALSE
)


write.csv(
  wilcoxon_results,
  "ReactionTime_Wilcoxon.csv",
  row.names = FALSE
)


write.csv(
  normality_cells,
  "ReactionTime_Normality_Cells.csv",
  row.names = FALSE
)


write.csv(
  normality_differences,
  "ReactionTime_Normality_Differences.csv",
  row.names = FALSE
)


write.csv(
  catch_stats,
  "ReactionTime_Catch_Descriptive.csv",
  row.names = FALSE
)


if (
  !is.null(
    sensitivity_anova_table
  )
) {
  
  write.csv(
    sensitivity_anova_table,
    "ReactionTime_Sensitivity_ANOVA.csv",
    row.names = FALSE
  )
  
}


# ============================================================
# 23. FINAL SUMMARY
# ============================================================

cat("\n========================================\n")
cat("REACTION TIME ANALYSIS COMPLETE\n")
cat("========================================\n")

cat("\nPrimary sample size:\n")

print(
  length(
    unique(
      RT_complete$SubjectID
    )
  )
)


cat("\nSensitivity sample size (>=5 trials per cell):\n")
print(
  sensitivity_n
)


cat("\nMain output file:\n")
cat("ReactionTime_StatisticalResults.xlsx\n")


cat("\nFor manuscript reporting, inspect:\n")
cat("1. Descriptive_RT\n")
cat("2. ANOVA\n")
cat("3. Paired_Tests\n")
cat("4. Wilcoxon\n")
cat("5. Sensitivity_ANOVA\n")








writeLines(capture.output(sessionInfo()), "reaction_time_statistics_session.txt")
