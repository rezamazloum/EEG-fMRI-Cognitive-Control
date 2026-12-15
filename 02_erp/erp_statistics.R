# ============================================================
# COMPLETE ERP STATISTICAL ANALYSIS AT FCz
#
# BrainVision Analyzer Area Information Export
#
# Components:
#   N1 = 0-150 ms
#   P2 = 150-230 ms
#   N2 = 230-360 ms
#   P3 = 360-500 ms
#
# Conditions:
#   WG_Correct  = Responded Supraliminal Go
#   WNG_Correct = Inhibited Supraliminal No-Go
#   SG_Correct  = Responded Subliminal Go
#   SNG_Error   = Responded Subliminal No-Go
#
# Analyses:
#   1. Read Analyzer txt files
#   2. Extract FCz only
#   3. Create clean combined datasets
#   4. Descriptive statistics
#   5. Shapiro-Wilk tests
#   6. 2 x 2 repeated-measures ANOVA for each ERP component
#   7. Partial eta-squared
#   8. Planned paired post-hoc tests
#   9. FDR correction
#  10. Cohen's dz
#  11. Wilcoxon robustness tests
#  12. Export all results to Excel and CSV
#
# No emmeans package required.
# Compatible with older R versions.
# ============================================================


# ============================================================
# 0. LOAD REQUIRED PACKAGES
# ============================================================

library(afex)
library(writexl)

# afex ANOVA settings
afex_options(type = 3)


# ============================================================
# 1. GENERAL SETTINGS
# ============================================================

ALPHA <- 0.05

input_folder <- file.path("data", "erp")

output_folder <- file.path(
  "outputs",
  "erp"
)

if (!dir.exists(output_folder)) {
  dir.create(output_folder, recursive=TRUE)
}


# ============================================================
# 2. ERP FILES AND TIME WINDOWS
# ============================================================

erp_files <- c(
  N1 = "N1.txt",
  P2 = "P2.txt",
  N2 = "N2.txt",
  P3 = "P3.txt"
)

erp_windows <- data.frame(
  Component = c(
    "N1",
    "P2",
    "N2",
    "P3"
  ),
  Start_ms = c(
    0,
    150,
    230,
    360
  ),
  End_ms = c(
    150,
    230,
    360,
    500
  ),
  stringsAsFactors = FALSE
)


# ============================================================
# 3. EXACT FCz COLUMN NAMES FROM ANALYZER
# ============================================================

FCZ_COLUMNS <- c(
  "FCz-Ave_WG_Correct",
  "FCz-Ave_WNG_Correct",
  "FCz-Ave_SG_Correct",
  "FCz-Ave_SNG_Error"
)


# Clean names used in statistical analysis
clean_condition_names <- c(
  "Supra_Go",
  "Supra_NoGo",
  "Sub_Go",
  "Sub_NoGo"
)


# ============================================================
# 4. FUNCTION TO READ ANALYZER EXPORT
# ============================================================

read_analyzer_erp <- function(
    file_path,
    component_name
) {
  
  cat("\n========================================\n")
  cat("Reading:", component_name, "\n")
  cat(file_path, "\n")
  cat("========================================\n")
  
  
  # Analyzer export is whitespace-delimited.
  # sep="" means one or more spaces/tabs are treated as separator.
  dat <- read.table(
    file_path,
    header = TRUE,
    sep = "",
    stringsAsFactors = FALSE,
    check.names = FALSE,
    quote = "",
    comment.char = "",
    fill = TRUE
  )
  
  
  cat("Rows:", nrow(dat), "\n")
  cat("Columns:", ncol(dat), "\n")
  
  
  # ----------------------------------------------------------
  # Verify subject column
  # ----------------------------------------------------------
  
  if (!("File" %in% names(dat))) {
    
    stop(
      paste(
        'Column "File" was not found in',
        file_path
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # Verify FCz columns
  # ----------------------------------------------------------
  
  missing_columns <- FCZ_COLUMNS[
    !(FCZ_COLUMNS %in% names(dat))
  ]
  
  if (length(missing_columns) > 0) {
    
    cat("\nAvailable FCz-like columns:\n")
    
    print(
      grep(
        "^FCz",
        names(dat),
        value = TRUE
      )
    )
    
    stop(
      paste(
        "Missing expected FCz column(s):",
        paste(
          missing_columns,
          collapse = ", "
        )
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # Extract subject ID + four FCz conditions
  # ----------------------------------------------------------
  
  out <- dat[
    ,
    c(
      "File",
      FCZ_COLUMNS
    )
  ]
  
  
  names(out) <- c(
    "SubjectID",
    clean_condition_names
  )
  
  
  # ----------------------------------------------------------
  # Clean participant names
  #
  # VP006_Out_GNG -> VP006
  # ----------------------------------------------------------
  
  out$SubjectID <- sub(
    "_Out_GNG.*$",
    "",
    out$SubjectID
  )
  
  
  stopifnot(!anyDuplicated(out$SubjectID))
  # Convert all ERP amplitudes to numeric
  for (v in clean_condition_names) {
    
    out[[v]] <- as.numeric(
      out[[v]]
    )
  }
  
  
  # Add ERP component
  out$Component <- component_name
  
  
  # Put columns in preferred order
  out <- out[
    ,
    c(
      "SubjectID",
      "Component",
      "Supra_Go",
      "Supra_NoGo",
      "Sub_Go",
      "Sub_NoGo"
    )
  ]
  
  
  return(out)
}


# ============================================================
# 5. READ ALL FOUR ERP FILES
# ============================================================

erp_list <- list()

for (component in names(erp_files)) {
  
  current_file <- file.path(
    input_folder,
    erp_files[component]
  )
  
  if (!file.exists(current_file)) {
    
    stop(
      paste(
        "File does not exist:",
        current_file
      )
    )
  }
  
  
  erp_list[[component]] <- read_analyzer_erp(
    current_file,
    component
  )
}


# ============================================================
# 6. COMBINE ALL COMPONENTS
# ============================================================

ERP_wide <- do.call(
  rbind,
  erp_list
)

rownames(ERP_wide) <- NULL


cat("\n========================================\n")
cat("COMBINED ERP DATA\n")
cat("========================================\n")

print(
  head(ERP_wide)
)

cat("\nUnique participants:\n")

print(
  length(
    unique(
      ERP_wide$SubjectID
    )
  )
)


# ============================================================
# 7. SAVE CLEAN WIDE DATA
# ============================================================

write.csv(
  ERP_wide,
  file.path(
    output_folder,
    "ERP_FCz_AllComponents_Wide.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 8. CONVERT WIDE DATA TO LONG FORMAT
#
# Base R implementation for compatibility with R 3.6.3
# ============================================================

make_long <- function(df) {
  
  rows <- list()
  
  counter <- 1
  
  for (i in seq_len(nrow(df))) {
    
    rows[[counter]] <- data.frame(
      SubjectID = df$SubjectID[i],
      Component = df$Component[i],
      Condition = "Supraliminal",
      Stimulus = "Go",
      TrialOutcome = "Responded",
      ERPAmplitude = df$Supra_Go[i],
      stringsAsFactors = FALSE
    )
    
    counter <- counter + 1
    
    
    rows[[counter]] <- data.frame(
      SubjectID = df$SubjectID[i],
      Component = df$Component[i],
      Condition = "Supraliminal",
      Stimulus = "NoGo",
      TrialOutcome = "Inhibited",
      ERPAmplitude = df$Supra_NoGo[i],
      stringsAsFactors = FALSE
    )
    
    counter <- counter + 1
    
    
    rows[[counter]] <- data.frame(
      SubjectID = df$SubjectID[i],
      Component = df$Component[i],
      Condition = "Subliminal",
      Stimulus = "Go",
      TrialOutcome = "Responded",
      ERPAmplitude = df$Sub_Go[i],
      stringsAsFactors = FALSE
    )
    
    counter <- counter + 1
    
    
    rows[[counter]] <- data.frame(
      SubjectID = df$SubjectID[i],
      Component = df$Component[i],
      Condition = "Subliminal",
      Stimulus = "NoGo",
      TrialOutcome = "Responded",
      ERPAmplitude = df$Sub_NoGo[i],
      stringsAsFactors = FALSE
    )
    
    counter <- counter + 1
  }
  
  
  long <- do.call(
    rbind,
    rows
  )
  
  
  return(long)
}


ERP_long <- make_long(
  ERP_wide
)


# Set factor levels
ERP_long$SubjectID <- factor(
  ERP_long$SubjectID
)

ERP_long$Component <- factor(
  ERP_long$Component,
  levels = c(
    "N1",
    "P2",
    "N2",
    "P3"
  )
)

ERP_long$Condition <- factor(
  ERP_long$Condition,
  levels = c(
    "Supraliminal",
    "Subliminal"
  )
)

ERP_long$Stimulus <- factor(
  ERP_long$Stimulus,
  levels = c(
    "Go",
    "NoGo"
  )
)


# Save clean long-format dataset
write.csv(
  ERP_long,
  file.path(
    output_folder,
    "ERP_FCz_AllComponents_Long.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 9. BASIC DATA QUALITY CHECK
# ============================================================

cat("\n========================================\n")
cat("DATA QUALITY CHECK\n")
cat("========================================\n")


cat("\nNumber of subjects per component:\n")

print(
  with(
    ERP_wide,
    table(Component)
  )
)


cat("\nMissing values by component/condition:\n")

for (component in c("N1", "P2", "N2", "P3")) {
  
  tmp <- ERP_wide[
    ERP_wide$Component == component,
  ]
  
  cat("\n", component, "\n")
  
  print(
    colSums(
      is.na(
        tmp[
          ,
          clean_condition_names
        ]
      )
    )
  )
}


# ============================================================
# 10. DESCRIPTIVE STATISTICS FUNCTION
# ============================================================

descriptive_function <- function(x) {
  
  x <- x[
    !is.na(x)
  ]
  
  data.frame(
    N = length(x),
    Mean = mean(x),
    SD = sd(x),
    SEM = sd(x) / sqrt(length(x)),
    Median = median(x),
    Q1 = as.numeric(
      quantile(
        x,
        0.25
      )
    ),
    Q3 = as.numeric(
      quantile(
        x,
        0.75
      )
    ),
    Min = min(x),
    Max = max(x)
  )
}


# ============================================================
# 11. DESCRIPTIVE STATISTICS FOR ALL ERP CELLS
# ============================================================

descriptive_list <- list()

counter <- 1


for (
  component in c(
    "N1",
    "P2",
    "N2",
    "P3"
  )
) {
  
  for (
    condition in c(
      "Supraliminal",
      "Subliminal"
    )
  ) {
    
    for (
      stimulus in c(
        "Go",
        "NoGo"
      )
    ) {
      
      values <- ERP_long$ERPAmplitude[
        ERP_long$Component == component &
          ERP_long$Condition == condition &
          ERP_long$Stimulus == stimulus
      ]
      
      
      tmp <- descriptive_function(
        values
      )
      
      
      tmp$Component <- component
      tmp$Condition <- condition
      tmp$Stimulus <- stimulus
      
      
      descriptive_list[[counter]] <- tmp
      
      counter <- counter + 1
    }
  }
}


ERP_descriptive <- do.call(
  rbind,
  descriptive_list
)


ERP_descriptive <- ERP_descriptive[
  ,
  c(
    "Component",
    "Condition",
    "Stimulus",
    "N",
    "Mean",
    "SD",
    "SEM",
    "Median",
    "Q1",
    "Q3",
    "Min",
    "Max"
  )
]


rownames(
  ERP_descriptive
) <- NULL


cat("\n========================================\n")
cat("ERP DESCRIPTIVE STATISTICS\n")
cat("========================================\n")

print(
  ERP_descriptive
)


# ============================================================
# 12. SHAPIRO-WILK NORMALITY BY CELL
# ============================================================

normality_cells <- data.frame()


for (
  component in c(
    "N1",
    "P2",
    "N2",
    "P3"
  )
) {
  
  for (
    condition in c(
      "Supraliminal",
      "Subliminal"
    )
  ) {
    
    for (
      stimulus in c(
        "Go",
        "NoGo"
      )
    ) {
      
      values <- ERP_long$ERPAmplitude[
        ERP_long$Component == component &
          ERP_long$Condition == condition &
          ERP_long$Stimulus == stimulus
      ]
      
      
      values <- values[
        !is.na(values)
      ]
      
      
      test <- shapiro.test(
        values
      )
      
      
      normality_cells <- rbind(
        normality_cells,
        data.frame(
          Component = component,
          Condition = condition,
          Stimulus = stimulus,
          W = unname(
            test$statistic
          ),
          p = test$p.value
        )
      )
    }
  }
}


cat("\n========================================\n")
cat("NORMALITY BY ERP CELL\n")
cat("========================================\n")

print(
  normality_cells
)


# ============================================================
# 13. PAIRED TEST FUNCTION
#
# Includes:
#   paired t-test
#   mean difference
#   95% CI
#   Cohen's dz
# ============================================================

paired_test_function <- function(
    x,
    y,
    comparison_name,
    component_name
) {
  
  complete <- complete.cases(
    x,
    y
  )
  
  x <- x[
    complete
  ]
  
  y <- y[
    complete
  ]
  
  
  difference <- x - y
  
  
  test <- t.test(
    x,
    y,
    paired = TRUE,
    alternative = "two.sided"
  )
  
  
  dz <- mean(
    difference
  ) / sd(
    difference
  )
  
  
  result <- data.frame(
    
    Component =
      component_name,
    
    Comparison =
      comparison_name,
    
    N =
      length(x),
    
    Mean_1 =
      mean(x),
    
    SD_1 =
      sd(x),
    
    Mean_2 =
      mean(y),
    
    SD_2 =
      sd(y),
    
    MeanDifference =
      mean(difference),
    
    SD_Difference =
      sd(difference),
    
    t =
      unname(
        test$statistic
      ),
    
    df =
      unname(
        test$parameter
      ),
    
    p =
      test$p.value,
    
    CI_low =
      test$conf.int[1],
    
    CI_high =
      test$conf.int[2],
    
    Cohen_dz =
      dz,
    
    stringsAsFactors =
      FALSE
  )
  
  
  return(result)
}


# ============================================================
# 14. NORMALITY OF PAIRED DIFFERENCE SCORES
# ============================================================

normality_difference_list <- list()
counter <- 1


# ============================================================
# 15. ANOVA + POST-HOC ANALYSIS FOR EACH ERP COMPONENT
# ============================================================

anova_results <- list()
posthoc_results <- list()
wilcoxon_results <- list()


for (component in c("N1", "P2", "N2", "P3")) {
  
  cat("\n\n")
  cat("################################################\n")
  cat("ERP COMPONENT:", component, "\n")
  cat("################################################\n")
  
  
  # ----------------------------------------------------------
  # Select current component
  # ----------------------------------------------------------
  
  current_long <- ERP_long[
    ERP_long$Component == component &
      !is.na(ERP_long$ERPAmplitude),
  ]
  
  
  # ----------------------------------------------------------
  # Identify participants with all four cells
  # ----------------------------------------------------------
  
  subject_counts <- table(
    current_long$SubjectID
  )
  
  complete_subjects <- names(
    subject_counts[
      subject_counts == 4
    ]
  )
  
  current_long <- current_long[
    as.character(current_long$SubjectID) %in%
      complete_subjects,
  ]
  
  current_long$SubjectID <- droplevels(
    current_long$SubjectID
  )
  
  
  cat(
    "Complete participants:",
    length(complete_subjects),
    "\n"
  )
  
  
  # ==========================================================
  # 15A. 2 x 2 repeated-measures ANOVA
  # ==========================================================
  
  current_anova <- afex::aov_ez(
    
    id = "SubjectID",
    
    dv = "ERPAmplitude",
    
    data = current_long,
    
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
  
  
  cat("\nANOVA:\n")
  print(current_anova)
  
  
  # ----------------------------------------------------------
  # Extract ANOVA table
  # ----------------------------------------------------------
  
  tmp_anova <- as.data.frame(
    current_anova$anova_table
  )
  
  tmp_anova$Effect <- rownames(
    tmp_anova
  )
  
  rownames(tmp_anova) <- NULL
  
  tmp_anova$Component <- component
  
  
  # Put Component and Effect first
  tmp_anova <- tmp_anova[
    ,
    c(
      "Component",
      "Effect",
      setdiff(
        names(tmp_anova),
        c(
          "Component",
          "Effect"
        )
      )
    )
  ]
  
  
  anova_results[[component]] <- tmp_anova
  
  
  # ==========================================================
  # 15B. Prepare wide data for paired comparisons
  # ==========================================================
  
  current_wide <- ERP_wide[
    ERP_wide$Component == component &
      ERP_wide$SubjectID %in% complete_subjects,
  ]
  
  
  # Safety check
  cat(
    "Rows in current_wide:",
    nrow(current_wide),
    "\n"
  )
  
  
  # ==========================================================
  # 15C. Normality of paired difference scores
  # ==========================================================
  
  difference_sets <- list(
    
    "Supraliminal NoGo vs Go" =
      current_wide$Supra_NoGo -
      current_wide$Supra_Go,
    
    "Subliminal NoGo vs Go" =
      current_wide$Sub_NoGo -
      current_wide$Sub_Go,
    
    "Supraliminal vs Subliminal - Go" =
      current_wide$Supra_Go -
      current_wide$Sub_Go,
    
    "Supraliminal vs Subliminal - NoGo" =
      current_wide$Supra_NoGo -
      current_wide$Sub_NoGo
  )
  
  
  for (comparison_name in names(difference_sets)) {
    
    # CORRECT syntax:
    diff_values <- difference_sets[[comparison_name]]
    
    diff_values <- diff_values[
      !is.na(diff_values)
    ]
    
    
    # Shapiro-Wilk requires at least 3 observations
    if (length(diff_values) >= 3) {
      
      sh <- shapiro.test(
        diff_values
      )
      
      current_W <- unname(
        sh$statistic
      )
      
      current_p <- sh$p.value
      
    } else {
      
      current_W <- NA
      current_p <- NA
      
    }
    
    
    normality_difference_list[[counter]] <- data.frame(
      
      Component = component,
      
      Comparison = comparison_name,
      
      W = current_W,
      
      p = current_p,
      
      stringsAsFactors = FALSE
    )
    
    
    counter <- counter + 1
  }
  
  
  # ==========================================================
  # 15D. Planned paired t-tests
  # ==========================================================
  
  current_posthoc <- rbind(
    
    paired_test_function(
      current_wide$Supra_NoGo,
      current_wide$Supra_Go,
      "Supraliminal NoGo vs Go",
      component
    ),
    
    paired_test_function(
      current_wide$Sub_NoGo,
      current_wide$Sub_Go,
      "Subliminal NoGo vs Go",
      component
    ),
    
    paired_test_function(
      current_wide$Supra_Go,
      current_wide$Sub_Go,
      "Supraliminal vs Subliminal - Go",
      component
    ),
    
    paired_test_function(
      current_wide$Supra_NoGo,
      current_wide$Sub_NoGo,
      "Supraliminal vs Subliminal - NoGo",
      component
    )
  )
  
  
  # ----------------------------------------------------------
  # FDR correction within each ERP component
  # ----------------------------------------------------------
  
  current_posthoc$p_FDR <- p.adjust(
    current_posthoc$p,
    method = "BH"
  )
  
  
  posthoc_results[[component]] <-
    current_posthoc
  
  
  cat("\nPaired post-hoc tests:\n")
  print(current_posthoc)
  
  
  # ==========================================================
  # 15E. Wilcoxon robustness tests
  # ==========================================================
  
  wilcox_1 <- wilcox.test(
    current_wide$Supra_NoGo,
    current_wide$Supra_Go,
    paired = TRUE,
    exact = FALSE
  )
  
  wilcox_2 <- wilcox.test(
    current_wide$Sub_NoGo,
    current_wide$Sub_Go,
    paired = TRUE,
    exact = FALSE
  )
  
  wilcox_3 <- wilcox.test(
    current_wide$Supra_Go,
    current_wide$Sub_Go,
    paired = TRUE,
    exact = FALSE
  )
  
  wilcox_4 <- wilcox.test(
    current_wide$Supra_NoGo,
    current_wide$Sub_NoGo,
    paired = TRUE,
    exact = FALSE
  )
  
  
  current_wilcox <- data.frame(
    
    Component = rep(
      component,
      4
    ),
    
    Comparison = c(
      "Supraliminal NoGo vs Go",
      "Subliminal NoGo vs Go",
      "Supraliminal vs Subliminal - Go",
      "Supraliminal vs Subliminal - NoGo"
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
    ),
    
    stringsAsFactors = FALSE
  )
  
  
  current_wilcox$p_FDR <- p.adjust(
    current_wilcox$p,
    method = "BH"
  )
  
  
  wilcoxon_results[[component]] <-
    current_wilcox
  
  
  cat("\nWilcoxon robustness checks:\n")
  print(current_wilcox)
  
}


# ============================================================
# 16. COMBINE ANOVA RESULTS
# ============================================================

ERP_ANOVA <- do.call(
  rbind,
  anova_results
)

rownames(ERP_ANOVA) <- NULL


# ============================================================
# 17. COMBINE POST-HOC RESULTS
# ============================================================

ERP_PostHoc <- do.call(
  rbind,
  posthoc_results
)

rownames(ERP_PostHoc) <- NULL


# ============================================================
# 18. COMBINE WILCOXON RESULTS
# ============================================================

ERP_Wilcoxon <- do.call(
  rbind,
  wilcoxon_results
)

rownames(ERP_Wilcoxon) <- NULL


# ============================================================
# 19. COMBINE NORMALITY RESULTS
# ============================================================

ERP_Normality_Differences <- do.call(
  rbind,
  normality_difference_list
)

rownames(
  ERP_Normality_Differences
) <- NULL


# ============================================================
# 20. ADD SIGNIFICANCE LABELS
# ============================================================

significance_label <- function(p) {
  
  if (is.na(p)) {
    return("")
  }
  
  if (p < 0.001) {
    return("***")
  }
  
  if (p < 0.01) {
    return("**")
  }
  
  if (p < 0.05) {
    return("*")
  }
  
  return("n.s.")
}


ERP_ANOVA$Significance <- sapply(
  ERP_ANOVA$`Pr(>F)`,
  significance_label
)


ERP_PostHoc$Significance_FDR <- sapply(
  ERP_PostHoc$p_FDR,
  significance_label
)


ERP_Wilcoxon$Significance_FDR <- sapply(
  ERP_Wilcoxon$p_FDR,
  significance_label
)


# ============================================================
# 21. PRINT FINAL RESULTS
# ============================================================

cat("\n\n========================================\n")
cat("FINAL ERP ANOVA RESULTS\n")
cat("========================================\n")

print(
  ERP_ANOVA
)


cat("\n\n========================================\n")
cat("FINAL ERP POST-HOC RESULTS\n")
cat("========================================\n")

print(
  ERP_PostHoc
)


cat("\n\n========================================\n")
cat("NORMALITY OF DIFFERENCE SCORES\n")
cat("========================================\n")

print(
  ERP_Normality_Differences
)


cat("\n\n========================================\n")
cat("WILCOXON ROBUSTNESS RESULTS\n")
cat("========================================\n")

print(
  ERP_Wilcoxon
)


# ============================================================
# 22. SIGNIFICANT POST-HOC RESULTS ONLY
# ============================================================

ERP_PostHoc_Significant <- ERP_PostHoc[
  !is.na(ERP_PostHoc$p_FDR) &
    ERP_PostHoc$p_FDR < ALPHA,
]


cat("\n\n========================================\n")
cat("SIGNIFICANT FDR-CORRECTED POST-HOC TESTS\n")
cat("========================================\n")

print(
  ERP_PostHoc_Significant
)


# ============================================================
# 23. SAVE CSV FILES
# ============================================================

write.csv(
  ERP_descriptive,
  file.path(
    output_folder,
    "ERP_DescriptiveStatistics.csv"
  ),
  row.names = FALSE
)


write.csv(
  normality_cells,
  file.path(
    output_folder,
    "ERP_Normality_Cells.csv"
  ),
  row.names = FALSE
)


write.csv(
  ERP_Normality_Differences,
  file.path(
    output_folder,
    "ERP_Normality_DifferenceScores.csv"
  ),
  row.names = FALSE
)


write.csv(
  ERP_ANOVA,
  file.path(
    output_folder,
    "ERP_RepeatedMeasures_ANOVA.csv"
  ),
  row.names = FALSE
)


write.csv(
  ERP_PostHoc,
  file.path(
    output_folder,
    "ERP_Paired_PostHoc_All.csv"
  ),
  row.names = FALSE
)


write.csv(
  ERP_PostHoc_Significant,
  file.path(
    output_folder,
    "ERP_Paired_PostHoc_Significant.csv"
  ),
  row.names = FALSE
)


write.csv(
  ERP_Wilcoxon,
  file.path(
    output_folder,
    "ERP_Wilcoxon_Robustness.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 24. SAVE MASTER EXCEL WORKBOOK
# ============================================================

excel_results <- list(
  
  ERP_Wide_Data =
    ERP_wide,
  
  ERP_Long_Data =
    ERP_long,
  
  ERP_Descriptive =
    ERP_descriptive,
  
  ANOVA =
    ERP_ANOVA,
  
  PostHoc_All =
    ERP_PostHoc,
  
  PostHoc_Significant =
    ERP_PostHoc_Significant,
  
  Wilcoxon =
    ERP_Wilcoxon,
  
  Normality_Cells =
    normality_cells,
  
  Normality_Differences =
    ERP_Normality_Differences,
  
  ERP_Time_Windows =
    erp_windows
)


writexl::write_xlsx(
  
  excel_results,
  
  file.path(
    output_folder,
    "ERP_FCz_Complete_StatisticalResults.xlsx"
  )
)


# ============================================================
# 25. SAVE R OBJECTS
# ============================================================

save(
  
  ERP_wide,
  ERP_long,
  ERP_descriptive,
  ERP_ANOVA,
  ERP_PostHoc,
  ERP_PostHoc_Significant,
  ERP_Wilcoxon,
  normality_cells,
  ERP_Normality_Differences,
  
  file = file.path(
    output_folder,
    "ERP_FCz_Complete_StatisticalResults.RData"
  )
)


# ============================================================
# 26. FINAL MESSAGE
# ============================================================

cat("\n\n========================================\n")
cat("ERP ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("========================================\n")


cat(
  "\nOutput folder:\n",
  output_folder,
  "\n"
)


cat(
  "\nMain Excel result file:\n",
  file.path(
    output_folder,
    "ERP_FCz_Complete_StatisticalResults.xlsx"
  ),
  "\n"
)
writeLines(capture.output(sessionInfo()), file.path(output_folder,"session.txt"))
