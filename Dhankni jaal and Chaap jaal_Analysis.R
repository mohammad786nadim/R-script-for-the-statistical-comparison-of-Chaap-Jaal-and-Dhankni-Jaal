# ============================================================
# MASTER SCRIPT: CHAAP JAAL AND DHANKNI JAAL
# Descriptive statistics and normality assessment
# Compatible with wide-format and long-format datasets
# ============================================================


# 1. SET WORKING DIRECTORY AND IMPORT DATA
# ------------------------------------------------------------

setwd("C:/Users/dell/Desktop/Falling gears")

data <- read.csv(
  "Data_Chaap jaal and Dhankni jaal.csv",
  header = TRUE,
  check.names = FALSE
)

# Remove unnecessary spaces from column names
names(data) <- trimws(names(data))

# View original dataset
View(data)

# Check data structure
str(data)

# Check column names
colnames(data)

# Check total number of rows
nrow(data)

# Check missing values
colSums(is.na(data))


# 2. DEFINE VARIABLES AND GROUPS
# ------------------------------------------------------------

gears <- c("Chaap jaal", "Dhankni jaal")

parameters <- c(
  "Weight",
  "Mesh",
  "Crafts",
  "Manpower"
)

parameter_labels <- c(
  Weight = "Weight of gear (kg)",
  Mesh = "Mesh size (mm)",
  Crafts = "Number of crafts",
  Manpower = "Crew members",
  Additional_Mesh = "Additional panel mesh (mm)"
)


# 3. IDENTIFY DATA FORMAT AND RESTRUCTURE
# ------------------------------------------------------------

# If the dataset is in long format

if ("Gear" %in% names(data)) {
  
  cat("Long-format dataset detected.\n")
  
  stopifnot(all(parameters %in% names(data)))
  
  data$Gear <- trimws(as.character(data$Gear))
  
  analysis_data <- do.call(
    rbind,
    lapply(parameters, function(parameter) {
      
      data.frame(
        Gear = data$Gear,
        Parameter = parameter,
        Value = data[[parameter]]
      )
      
    })
  )
  
} else {
  
  # If the dataset is in wide format
  
  cat("Wide-format dataset detected.\n")
  
  # Define column names for each parameter
  
  column_map <- data.frame(
    
    Parameter = c(
      "Weight", "Weight",
      "Mesh", "Mesh",
      "Crafts", "Crafts",
      "Manpower", "Manpower",
      "Additional_Mesh"
    ),
    
    Gear = c(
      "Chaap jaal", "Dhankni jaal",
      "Chaap jaal", "Dhankni jaal",
      "Chaap jaal", "Dhankni jaal",
      "Chaap jaal", "Dhankni jaal",
      "Chaap jaal"
    ),
    
    Column = c(
      "Weight of Chaap jaal (kg)",
      "Weight of Dhankni jaal (kg)",
      "Mesh size of Chaap jaal (mm)",
      "Mesh size of Dhankni jaal (mm)",
      "Number of crafts required for Chaap jaal",
      "Number of crafts required for Dhankni jaal",
      "Crew members required for Chaap jaal",
      "Crew members required for Dhankni jaal",
      "Additional panel mesh of Chaap jaal (mm)"
    )
  )
  
  # Check the eight essential columns
  
  missing_columns <- setdiff(
    column_map$Column[1:8],
    names(data)
  )
  
  if (length(missing_columns) > 0) {
    
    stop(
      paste(
        "The following columns were not found:",
        paste(missing_columns, collapse = "\n")
      )
    )
  }
  
  # Retain available columns
  # Additional panel mesh is optional
  
  column_map <- column_map[
    column_map$Column %in% names(data),
  ]
  
  # Convert wide format into analytical long format
  
  analysis_data <- do.call(
    rbind,
    lapply(seq_len(nrow(column_map)), function(i) {
      
      data.frame(
        Gear = column_map$Gear[i],
        Parameter = column_map$Parameter[i],
        Value = data[[column_map$Column[i]]]
      )
      
    })
  )
}


# 4. CLEAN AND VERIFY ANALYTICAL DATA
# ------------------------------------------------------------

analysis_data$Value <- as.numeric(
  as.character(analysis_data$Value)
)

analysis_data <- analysis_data[
  analysis_data$Gear %in% gears &
    is.finite(analysis_data$Value),
]

# Identify available parameters

parameters <- unique(analysis_data$Parameter)

# Arrange gear names

analysis_data$Gear <- factor(
  analysis_data$Gear,
  levels = gears
)

# View restructured data

View(analysis_data)

# Check sample size for each parameter and gear

table(
  analysis_data$Parameter,
  analysis_data$Gear
)


# 5. DESCRIPTIVE STATISTICS AND NORMALITY TEST
# ------------------------------------------------------------

results <- data.frame()

for (parameter in parameters) {
  
  for (gear in gears) {
    
    x <- analysis_data$Value[
      analysis_data$Parameter == parameter &
        analysis_data$Gear == gear
    ]
    
    x <- x[is.finite(x)]
    
    # Skip unavailable parameter-gear combinations
    
    if (length(x) == 0) {
      next
    }
    
    # Shapiro-Wilk normality test
    
    W <- NA_real_
    p_value <- NA_real_
    
    if (
      length(x) >= 3 &&
      length(x) <= 5000 &&
      length(unique(x)) > 1
    ) {
      
      normality <- shapiro.test(x)
      
      W <- unname(normality$statistic)
      
      p_value <- normality$p.value
    }
    
    # Interpretation of normality
    
    interpretation <- if (is.na(p_value)) {
      
      "Not assessed"
      
    } else if (p_value > 0.05) {
      
      "No significant departure from normality"
      
    } else {
      
      "Significant departure from normality"
    }
    
    # Calculate descriptive statistics
    
    temp <- data.frame(
      
      Parameter = parameter,
      Gear = gear,
      N = length(x),
      Mean = mean(x),
      SD = sd(x),
      SE = sd(x) / sqrt(length(x)),
      Minimum = min(x),
      Maximum = max(x),
      Median = median(x),
      Q1 = unname(quantile(x, 0.25)),
      Q3 = unname(quantile(x, 0.75)),
      IQR = IQR(x),
      Shapiro_W = W,
      p_value = p_value,
      Normality = interpretation
    )
    
    results <- rbind(results, temp)
  }
}

# Display complete statistical results

print(results, row.names = FALSE)

View(results)


# 6. DESCRIPTIVE STATISTICS TABLE
# ------------------------------------------------------------

descriptive_stats <- results[, c(
  
  "Parameter",
  "Gear",
  "N",
  "Mean",
  "SD",
  "SE",
  "Minimum",
  "Maximum",
  "Median",
  "Q1",
  "Q3",
  "IQR"
)]

print(descriptive_stats, row.names = FALSE)

View(descriptive_stats)


# 7. SHAPIRO-WILK NORMALITY TEST TABLE
# ------------------------------------------------------------

normality_results <- results[, c(
  
  "Parameter",
  "Gear",
  "N",
  "Shapiro_W",
  "p_value",
  "Normality"
)]

print(normality_results, row.names = FALSE)

View(normality_results)


# 8. PUBLICATION-READY MEAN +/- SD TABLE
# ------------------------------------------------------------

summary_table <- data.frame(
  Parameter = unname(parameter_labels[parameters])
)

for (gear in gears) {
  
  temp <- results[results$Gear == gear, ]
  
  temp <- temp[
    match(parameters, temp$Parameter),
  ]
  
  summary_table[[gear]] <- ifelse(
    
    is.na(temp$Mean),
    
    "Not applicable",
    
    sprintf(
      "%.2f \u00B1 %.2f",
      temp$Mean,
      temp$SD
    )
  )
}

print(summary_table, row.names = FALSE)

View(summary_table)


# 9. PUBLICATION-READY NORMALITY TABLE
# ------------------------------------------------------------

normality_table <- data.frame(
  Parameter = unname(parameter_labels[parameters])
)

for (gear in gears) {
  
  temp <- results[results$Gear == gear, ]
  
  temp <- temp[
    match(parameters, temp$Parameter),
  ]
  
  normality_table[[paste(gear, "W")]] <-
    round(temp$Shapiro_W, 4)
  
  normality_table[[paste(gear, "p-value")]] <-
    format.pval(
      temp$p_value,
      digits = 4,
      eps = 2.2e-16
    )
}

print(normality_table, row.names = FALSE)

View(normality_table)


# 10. CREATE OUTPUT FOLDER
# ------------------------------------------------------------

dir.create(
  "Statistical_Results",
  showWarnings = FALSE
)


# 11. HISTOGRAMS - INDIVIDUAL PLOTS
# ------------------------------------------------------------

par(mfrow = c(1, 1), mar = c(5, 5, 4, 2))

for (parameter in parameters) {
  
  for (gear in gears) {
    
    x <- analysis_data$Value[
      analysis_data$Parameter == parameter &
        analysis_data$Gear == gear
    ]
    
    if (length(x) == 0) {
      next
    }
    
    hist(
      x,
      main = paste(parameter, "-", gear),
      xlab = parameter_labels[parameter],
      ylab = "Frequency",
      col = "lightblue",
      border = "black",
      breaks = "Sturges"
    )
  }
}


# 12. NORMAL Q-Q PLOTS - INDIVIDUAL PLOTS
# ------------------------------------------------------------

par(mfrow = c(1, 1), mar = c(5, 5, 4, 2))

for (parameter in parameters) {
  
  for (gear in gears) {
    
    x <- analysis_data$Value[
      analysis_data$Parameter == parameter &
        analysis_data$Gear == gear
    ]
    
    if (length(x) < 2) {
      next
    }
    
    qqnorm(
      x,
      main = paste(parameter, "-", gear),
      pch = 19,
      col = "steelblue"
    )
    
    qqline(
      x,
      col = "red",
      lwd = 2
    )
  }
}


# 13. COMPARATIVE BOXPLOTS - INDIVIDUAL PLOTS
# ------------------------------------------------------------

par(mfrow = c(1, 1), mar = c(5, 5, 4, 2))

for (parameter in parameters) {
  
  subset_data <- analysis_data[
    analysis_data$Parameter == parameter,
  ]
  
  if (nrow(subset_data) == 0) {
    next
  }
  
  subset_data$Gear <- droplevels(
    subset_data$Gear
  )
  
  boxplot(
    Value ~ Gear,
    data = subset_data,
    main = parameter_labels[parameter],
    xlab = "Fishing gear",
    ylab = parameter_labels[parameter],
    col = c("lightblue", "lightgreen"),
    border = "black",
    outline = TRUE
  )
}


# CONFIRM PLOT GENERATION
# ------------------------------------------------------------

cat("\nAll individual plots generated successfully.\n")

cat("Use the Plots panel in RStudio to view and export.\n")


# 14. EXPORT STATISTICAL RESULTS
# ------------------------------------------------------------

write.csv(
  results,
  "Statistical_Results/01_Complete_Results.csv",
  row.names = FALSE
)

write.csv(
  descriptive_stats,
  "Statistical_Results/02_Descriptive_Statistics.csv",
  row.names = FALSE
)

write.csv(
  normality_results,
  "Statistical_Results/03_Shapiro_Wilk_Results.csv",
  row.names = FALSE
)

write.csv(
  summary_table,
  "Statistical_Results/04_Mean_SD_Table.csv",
  row.names = FALSE
)

write.csv(
  normality_table,
  "Statistical_Results/05_Normality_Table.csv",
  row.names = FALSE
)


# 15. R VERSION AND SESSION INFORMATION
# ------------------------------------------------------------

R.version.string

sessionInfo()

capture.output(
  sessionInfo(),
  file = "Statistical_Results/06_Session_Information.txt"
)


# 16. CONFIRM COMPLETION
# ------------------------------------------------------------

cat("\nAnalysis completed successfully.\n")

cat(
  "\nResults saved in:\n",
  file.path(getwd(), "Statistical_Results"),
  "\n"
)


# ============================================================
# 17. MANN-WHITNEY U TEST (WILCOXON RANK-SUM TEST)
# Comparison between Chaap jaal and Dhankni jaal
# ============================================================

# Define parameters for comparison

comparison_parameters <- c(
  "Weight",
  "Mesh",
  "Crafts",
  "Manpower"
)

# Create an empty results table

mann_whitney_results <- data.frame()

# Perform Mann-Whitney U test for each parameter

for (parameter in comparison_parameters) {
  
  # Extract Chaap jaal observations
  
  x <- analysis_data$Value[
    analysis_data$Parameter == parameter &
      analysis_data$Gear == "Chaap jaal"
  ]
  
  # Extract Dhankni jaal observations
  
  y <- analysis_data$Value[
    analysis_data$Parameter == parameter &
      analysis_data$Gear == "Dhankni jaal"
  ]
  
  # Remove missing and non-finite values
  
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  
  # Check sample size
  
  if (length(x) < 2 || length(y) < 2) {
    next
  }
  
  # Mann-Whitney U test
  
  test <- wilcox.test(
    x,
    y,
    alternative = "two.sided",
    paired = FALSE,
    exact = FALSE,
    correct = TRUE
  )
  
  # Extract Mann-Whitney U statistic
  # R reports this statistic as W
  
  U <- unname(test$statistic)
  
  # Extract p-value
  
  p_value <- test$p.value
  
  # Calculate mean difference
  
  mean_difference <- mean(x) - mean(y)
  
  # Calculate Cliff's delta effect size
  
  cliffs_delta <- (2 * U / (length(x) * length(y))) - 1
  
  # Interpret effect size
  
  effect_size <- if (abs(cliffs_delta) < 0.147) {
    
    "Negligible"
    
  } else if (abs(cliffs_delta) < 0.33) {
    
    "Small"
    
  } else if (abs(cliffs_delta) < 0.474) {
    
    "Medium"
    
  } else {
    
    "Large"
  }
  
  # Interpret statistical significance
  
  significance <- if (is.na(p_value)) {
    
    "Not assessed"
    
  } else if (p_value < 0.001) {
    
    "***"
    
  } else if (p_value < 0.01) {
    
    "**"
    
  } else if (p_value < 0.05) {
    
    "*"
    
  } else {
    
    "ns"
  }
  
  # Combine statistical results
  
  temp <- data.frame(
    
    Parameter = parameter,
    
    N_Chaap = length(x),
    N_Dhankni = length(y),
    
    Mean_Chaap = mean(x),
    SD_Chaap = sd(x),
    
    Mean_Dhankni = mean(y),
    SD_Dhankni = sd(y),
    
    Median_Chaap = median(x),
    Median_Dhankni = median(y),
    
    Mean_Difference = mean_difference,
    
    Mann_Whitney_U = U,
    
    p_value = p_value,
    
    Cliffs_Delta = cliffs_delta,
    
    Effect_Size = effect_size,
    
    Significance = significance,
    
    Interpretation = ifelse(
      is.na(p_value),
      "Not assessed",
      ifelse(
        p_value < 0.05,
        "Significant difference",
        "No significant difference"
      )
    )
  )
  
  mann_whitney_results <- rbind(
    mann_whitney_results,
    temp
  )
}


# 18. ADJUST P-VALUES FOR MULTIPLE COMPARISONS
# ------------------------------------------------------------

# Holm correction

mann_whitney_results$Adjusted_p_value <- p.adjust(
  mann_whitney_results$p_value,
  method = "holm"
)

# Interpret adjusted p-values

mann_whitney_results$Adjusted_Interpretation <- ifelse(
  
  is.na(mann_whitney_results$Adjusted_p_value),
  
  "Not assessed",
  
  ifelse(
    mann_whitney_results$Adjusted_p_value < 0.05,
    "Significant difference",
    "No significant difference"
  )
)

# Display complete results

print(
  mann_whitney_results,
  row.names = FALSE
)

View(mann_whitney_results)


# 19. PUBLICATION-READY COMPARISON TABLE
# ------------------------------------------------------------

comparison_table <- data.frame(
  
  Parameter = unname(
    parameter_labels[mann_whitney_results$Parameter]
  ),
  
  Chaap_jaal = sprintf(
    "%.2f \u00B1 %.2f",
    mann_whitney_results$Mean_Chaap,
    mann_whitney_results$SD_Chaap
  ),
  
  Dhankni_jaal = sprintf(
    "%.2f \u00B1 %.2f",
    mann_whitney_results$Mean_Dhankni,
    mann_whitney_results$SD_Dhankni
  ),
  
  Mean_Difference = round(
    mann_whitney_results$Mean_Difference,
    2
  ),
  
  U = mann_whitney_results$Mann_Whitney_U,
  
  p_value = format.pval(
    mann_whitney_results$p_value,
    digits = 4,
    eps = 2.2e-16
  ),
  
  Adjusted_p_value = format.pval(
    mann_whitney_results$Adjusted_p_value,
    digits = 4,
    eps = 2.2e-16
  ),
  
  Cliffs_Delta = round(
    mann_whitney_results$Cliffs_Delta,
    4
  ),
  
  Effect_Size = mann_whitney_results$Effect_Size,
  
  Interpretation =
    mann_whitney_results$Adjusted_Interpretation
)

print(comparison_table, row.names = FALSE)

View(comparison_table)


# 20. EXPORT MANN-WHITNEY U TEST RESULTS
# ------------------------------------------------------------

write.csv(
  mann_whitney_results,
  "Statistical_Results/07_Mann_Whitney_U_Results.csv",
  row.names = FALSE
)

write.csv(
  comparison_table,
  "Statistical_Results/08_Statistical_Comparison_Table.csv",
  row.names = FALSE
)


# 21. CONFIRM COMPLETION
# ------------------------------------------------------------

cat("\nMann-Whitney U tests completed successfully.\n")

cat("\nResults exported to:\n")

cat(
  file.path(getwd(), "Statistical_Results"),
  "\n"
)

# ============================================================
# END OF MANN-WHITNEY U TEST ANALYSIS
# ============================================================

