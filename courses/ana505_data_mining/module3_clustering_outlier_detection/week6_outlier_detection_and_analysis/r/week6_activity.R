# ==============================================================================
# Week 6 Activity: Outlier Detection and Analysis
# ==============================================================================
# Objective : 1. Identify outliers in sales.csv using IQR and Boxplots.
#             2. Analyze the impact of outliers on summary statistics & shape.
#             3. Handle outliers via Winsorization (boundary capping) and
#                compare with deletion and log transformation.
# Dataset   : ../datasets/sales.csv
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Setup & Helper Functions
# ------------------------------------------------------------------------------
DATA_PATH <- if (file.exists("../datasets/sales.csv")) {
  "../datasets/sales.csv"
} else {
  "courses/ana505_data_mining/module3_clustering_outlier_detection/week6_outlier_detection_and_analysis/datasets/sales.csv"
}

stopifnot("Dataset file sales.csv not found." = file.exists(DATA_PATH))

# Sample skewness matching pandas Series.skew() (adjusted Fisher-Pearson)
calc_skewness <- function(x) {
  n <- length(x)
  m <- mean(x)
  s <- sd(x)
  (n / ((n - 1) * (n - 2))) * sum(((x - m) / s)^3)
}

# Reusable summary helper for any numeric sales vector
summarize_sales <- function(x) {
  c(
    Count    = length(x),
    Mean     = mean(x),
    Median   = median(x),
    Std_Dev  = sd(x),
    Min      = min(x),
    Max      = max(x),
    IQR      = IQR(x),
    Skewness = calc_skewness(x)
  )
}

# Helper for category / region breakdown tables
group_summary <- function(values, groups) {
  agg <- aggregate(
    values,
    by = groups,
    FUN = function(x) c(
      mean = mean(x), median = median(x), std = sd(x),
      min = min(x), max = max(x), count = length(x)
    )
  )
  stats_mat <- round(agg$x, 2)
  out <- cbind(agg[setdiff(names(agg), "x")], as.data.frame(stats_mat))
  out
}

# ------------------------------------------------------------------------------
# 1. Dataset Preparation & Exploratory Data Analysis (EDA)
# ------------------------------------------------------------------------------
df <- read.csv(DATA_PATH, stringsAsFactors = FALSE)

cat("=================================================================\n")
cat("1.A Dataset Structure & Content\n")
cat("=================================================================\n")
cat(sprintf("Shape         : %d rows x %d columns\n", nrow(df), ncol(df)))
cat(sprintf("Duplicate rows: %d\n", sum(duplicated(df))))
cat(sprintf("Unique IDs    : %d\n\n", length(unique(df$TransactionID))))

structure_df <- data.frame(
  Column        = names(df),
  Data_Type     = sapply(df, function(col) class(col)[1]),
  Missing_Count = sapply(df, function(col) sum(is.na(col))),
  Unique_Values = sapply(df, function(col) length(unique(col))),
  row.names     = NULL
)
print(structure_df, row.names = FALSE)

cat("\nFirst 10 rows of the dataset:\n")
print(head(df, 10), row.names = FALSE)

cat("\n=================================================================\n")
cat("1.B Summary Statistics & Categorical Breakdown\n")
cat("=================================================================\n")
cat("\nSummary statistics (Numeric Columns):\n")
print(summary(df[, c("TransactionID", "Sales")]))

cat("\nSales breakdown by Product Category:\n")
cat_summary <- group_summary(df$Sales, list(Product_Category = df$Product_Category))
cat_summary <- cat_summary[order(-cat_summary$mean), ]
print(cat_summary, row.names = FALSE)

cat("\nSales breakdown by Region:\n")
reg_summary <- group_summary(df$Sales, list(Region = df$Region))
reg_summary <- reg_summary[order(-reg_summary$mean), ]
print(reg_summary, row.names = FALSE)

cat("\nSales breakdown by Region and Product Category:\n")
reg_cat_summary <- group_summary(
  df$Sales,
  list(Region = df$Region, Product_Category = df$Product_Category)
)
reg_cat_summary <- reg_cat_summary[order(reg_cat_summary$Region, -reg_cat_summary$mean), ]
print(reg_cat_summary, row.names = FALSE)

# --- Plot 1: 2x2 EDA Grid -----------------------------------------------------
mean_val   <- mean(df$Sales)
median_val <- median(df$Sales)
reg_order  <- c("West", "South", "East", "North")
cat_order  <- c("Clothing", "Electronics", "Furniture", "Groceries")
pal_4      <- c("#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3")

par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1.5))

# Panel 1: Histogram + Density curve of Sales
h <- hist(
  df$Sales, breaks = 25, freq = TRUE, col = "#2b6cb0", border = "white",
  main = "Raw Distribution of Sales", xlab = "Sales Amount ($)", ylab = "Transaction Count"
)
dens <- density(df$Sales)
scale_factor <- max(h$counts) / max(dens$y)
lines(dens$x, dens$y * scale_factor, col = "#1a365d", lwd = 2)
abline(v = mean_val, col = "#e53e3e", lty = 2, lwd = 2)
abline(v = median_val, col = "#11a357", lty = 1, lwd = 2)
legend(
  "topright",
  legend = c(sprintf("Mean = $%.2f", mean_val), sprintf("Median = $%.2f", median_val)),
  col = c("#e53e3e", "#11a357"), lty = c(2, 1), lwd = 2, bg = "white", cex = 0.85
)

# Panel 2: Mean Sales by Region
reg_means <- tapply(df$Sales, df$Region, mean)[reg_order]
barplot(
  reg_means, col = pal_4, ylim = c(0, 8500),
  main = "Mean Sales by Region", xlab = "Region", ylab = "Mean Sales ($)"
)
abline(h = mean_val, col = "#e53e3e", lty = 2, lwd = 2)
legend("topright", legend = sprintf("Overall Mean: $%.2f", mean_val),
       col = "#e53e3e", lty = 2, lwd = 2, bg = "white", cex = 0.8)

# Panel 3: Mean Sales by Product Category
cat_means <- tapply(df$Sales, df$Product_Category, mean)[cat_order]
barplot(
  cat_means, col = pal_4, ylim = c(0, 8500),
  main = "Mean Sales by Category", xlab = "Product Category", ylab = "Mean Sales ($)"
)
abline(h = mean_val, col = "#e53e3e", lty = 2, lwd = 2)
legend("topright", legend = sprintf("Overall Mean: $%.2f", mean_val),
       col = "#e53e3e", lty = 2, lwd = 2, bg = "white", cex = 0.8)

# Panel 4: Mean Sales by Region and Category
reg_cat_mat <- tapply(df$Sales, list(df$Product_Category, df$Region), mean)[cat_order, reg_order]
barplot(
  reg_cat_mat, beside = TRUE, col = pal_4, ylim = c(0, 8500),
  main = "Mean Sales by Region & Category", xlab = "Region", ylab = "Mean Sales ($)"
)
abline(h = mean_val, col = "#e53e3e", lty = 2, lwd = 2)
legend("topright", legend = cat_order, fill = pal_4, bg = "white", cex = 0.75, ncol = 2)

# ------------------------------------------------------------------------------
# 2. Identifying Outliers (IQR Method & Boxplots)
# ------------------------------------------------------------------------------
q1 <- as.numeric(quantile(df$Sales, 0.25))
q2 <- median(df$Sales)
q3 <- as.numeric(quantile(df$Sales, 0.75))
iqr_val <- q3 - q1

lower_bound <- q1 - 1.5 * iqr_val
upper_bound <- q3 + 1.5 * iqr_val

df$is_lower_outlier <- df$Sales < lower_bound
df$is_upper_outlier <- df$Sales > upper_bound
df$is_outlier_iqr   <- df$is_lower_outlier | df$is_upper_outlier

outlier_df <- df[df$is_outlier_iqr, ]
outlier_df <- outlier_df[order(outlier_df$Sales), ]
outlier_df$outlier_type <- ifelse(outlier_df$is_lower_outlier, "lower_tail", "upper_tail")
outlier_df$distance_from_bound <- ifelse(
  outlier_df$is_lower_outlier,
  outlier_df$Sales - lower_bound,
  outlier_df$Sales - upper_bound
)

cat("\n=================================================================\n")
cat("2.A IQR Outlier Detection Summary\n")
cat("=================================================================\n")
cat(sprintf("Q1  = $%.2f\n", q1))
cat(sprintf("Q2  = $%.2f\n", q2))
cat(sprintf("Q3  = $%.2f\n", q3))
cat(sprintf("IQR = $%.2f\n", iqr_val))
cat("-----------------------------------------------------------------\n")
cat(sprintf("Lower Bound = $%.2f\n", lower_bound))
cat(sprintf("Upper Bound = $%.2f\n", upper_bound))
cat("-----------------------------------------------------------------\n")
cat(sprintf("Lower potential outliers: %d\n", sum(df$is_lower_outlier)))
cat(sprintf("Upper potential outliers: %d\n", sum(df$is_upper_outlier)))
cat(sprintf(
  "Total IQR outliers      : %d out of %d transactions (%.2f%%)\n",
  nrow(outlier_df), nrow(df), nrow(outlier_df) / nrow(df) * 100
))

cat("\nDetected Outlier Transactions:\n")
print(
  outlier_df[, c("TransactionID", "Sales", "Product_Category", "Region", "outlier_type", "distance_from_bound")],
  row.names = FALSE
)

# Outlier concentration by Region and Product Category
cat("\n=================================================================\n")
cat("2.B Outlier Concentration (Region & Product Category)\n")
cat("=================================================================\n")

build_concentration <- function(col_name) {
  total_tbl <- table(df[[col_name]])
  out_tbl   <- table(factor(outlier_df[[col_name]], levels = names(total_tbl)))
  res <- data.frame(
    Segment            = names(total_tbl),
    Total_Transactions = as.integer(total_tbl),
    Outlier_Count      = as.integer(out_tbl),
    Outlier_Rate_Pct   = round(as.integer(out_tbl) / as.integer(total_tbl) * 100, 2)
  )
  names(res)[1] <- col_name
  res[order(-res$Outlier_Count), ]
}

cat("\nBy Region:\n")
print(build_concentration("Region"), row.names = FALSE)

cat("\nBy Product Category:\n")
print(build_concentration("Product_Category"), row.names = FALSE)

# --- Plot 2: Annotated Boxplot & Ranked Outlier Bars --------------------------
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))

# Left panel: Vertical boxplot with jittered points and bounds
boxplot(
  df$Sales, col = "#bee3f8", border = "#2b6cb0", lwd = 2, outpch = NA,
  ylim = c(1500, 19000), main = "Sales Boxplot & IQR Fences", ylab = "Sales ($)"
)
set.seed(42)
normal_mask <- !df$is_outlier_iqr
points(rnorm(sum(normal_mask), 1, 0.04), df$Sales[normal_mask],
       pch = 16, cex = 0.7, col = adjustcolor("#4a5568", alpha.f = 0.45))
points(rnorm(sum(!normal_mask), 1, 0.02), df$Sales[!normal_mask],
       pch = 21, cex = 1.2, bg = "#e53e3e", col = "black")
abline(h = upper_bound, col = "#dd6b20", lty = 2, lwd = 1.6)
abline(h = lower_bound, col = "#805ad5", lty = 2, lwd = 1.6)
abline(h = mean_val, col = "#c53030", lty = 3, lwd = 1.8)
legend(
  "topright",
  legend = c(
    "Normal Transactions", "IQR Outliers (n=12)",
    sprintf("Upper Bound ($%.0f)", upper_bound),
    sprintf("Lower Bound ($%.0f)", lower_bound),
    sprintf("Mean ($%.0f)", mean_val)
  ),
  pch = c(16, 21, NA, NA, NA), lty = c(NA, NA, 2, 2, 3), lwd = c(NA, NA, 1.6, 1.6, 1.8),
  col = c("#4a5568", "black", "#dd6b20", "#805ad5", "#c53030"),
  pt.bg = c(NA, "#e53e3e", NA, NA, NA), bg = "white", cex = 0.75
)

# Right panel: Horizontal ranked bars of all 12 outliers
par(mar = c(4.5, 8.5, 3, 1.5))
bar_cols <- ifelse(outlier_df$outlier_type == "lower_tail", "#805ad5", "#e53e3e")
bar_labels <- sprintf("ID %d (%s-%s)", outlier_df$TransactionID,
                      substr(outlier_df$Product_Category, 1, 4), outlier_df$Region)
bp_pos <- barplot(
  outlier_df$Sales, horiz = TRUE, names.arg = bar_labels, las = 1,
  col = adjustcolor(bar_cols, alpha.f = 0.65), border = "black",
  xlim = c(0, 21000), main = "All IQR Outliers Ranked by Sales",
  xlab = "Sales Amount ($)", cex.names = 0.75
)
rect(q1, 0, q3, max(bp_pos) + 1, col = adjustcolor("#bee3f8", alpha.f = 0.35), border = NA)
abline(v = lower_bound, col = "#805ad5", lty = 2, lwd = 1.6)
abline(v = upper_bound, col = "#dd6b20", lty = 2, lwd = 1.6)
text(outlier_df$Sales + 400, bp_pos, labels = sprintf("$%.0f", outlier_df$Sales),
     pos = 4, cex = 0.75, font = 2)

# --- Plot 3: Boxplots by Product Category & Region ----------------------------
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5))

boxplot(
  Sales ~ Product_Category, data = df, col = pal_4,
  main = "Sales & Outliers by Category", xlab = "Product Category", ylab = "Sales Amount (USD)",
  pch = 16, col.axis = "grey20"
)
abline(h = lower_bound, col = "#805ad5", lty = 2, lwd = 1.5)
abline(h = upper_bound, col = "#dd6b20", lty = 2, lwd = 1.5)
legend("topright",
       legend = c(sprintf("Global UB ($%.0f)", upper_bound), sprintf("Global LB ($%.0f)", lower_bound)),
       col = c("#dd6b20", "#805ad5"), lty = 2, lwd = 1.5, bg = "white", cex = 0.8)

df$Region_Ord <- factor(df$Region, levels = reg_order)
boxplot(
  Sales ~ Region_Ord, data = df, col = pal_4,
  main = "Sales & Outliers by Region", xlab = "Region", ylab = "Sales Amount (USD)",
  pch = 16
)
abline(h = lower_bound, col = "#805ad5", lty = 2, lwd = 1.5)
abline(h = upper_bound, col = "#dd6b20", lty = 2, lwd = 1.5)
legend("topright",
       legend = c(sprintf("Global UB ($%.0f)", upper_bound), sprintf("Global LB ($%.0f)", lower_bound)),
       col = c("#dd6b20", "#805ad5"), lty = 2, lwd = 1.5, bg = "white", cex = 0.8)

# ------------------------------------------------------------------------------
# 3. Analyzing Impact of Outliers
# ------------------------------------------------------------------------------
df_removed <- df[!df$is_outlier_iqr, ]

stats_before <- summarize_sales(df$Sales)
stats_after  <- summarize_sales(df_removed$Sales)

impact_table <- data.frame(
  Statistic        = names(stats_before),
  Before_n200      = round(stats_before, 2),
  After_n188       = round(stats_after, 2),
  Absolute_Change  = round(stats_after - stats_before, 2),
  Percent_Change   = round((stats_after - stats_before) / stats_before * 100, 2),
  row.names        = NULL
)

cat("\n===========================================================================\n")
cat("3. Impact of Removing IQR Outliers on Sales Summary Statistics\n")
cat("===========================================================================\n")
print(impact_table, row.names = FALSE)

# --- Plot 4: Summary Bar Comparison & KDE Density Shift -----------------------
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1.5))

metrics <- c("Mean", "Median", "Std_Dev")
bar_mat <- rbind(stats_before[metrics], stats_after[metrics])
bp_imp <- barplot(
  bar_mat, beside = TRUE, col = c("#fc8181", "#68d391"), ylim = c(0, 6500),
  main = "Location & Spread Before vs. After Removal", ylab = "USD ($)"
)
text(bp_imp, bar_mat + 180, labels = sprintf("$%.0f", bar_mat), cex = 0.8, font = 2)
legend("topright", legend = c("Before Removal (n=200)", "After Removal (n=188)"),
       fill = c("#fc8181", "#68d391"), bg = "white", cex = 0.85)

d_before <- density(df$Sales)
d_after  <- density(df_removed$Sales)
plot(
  d_after, col = "#2f855a", lwd = 2, xlim = c(0, 20000),
  main = "Density Curve Shift Before vs. After Removal",
  xlab = "Sales Amount (USD)", ylab = "Density"
)
polygon(d_after, col = adjustcolor("#38a169", alpha.f = 0.30), border = "#2f855a", lwd = 2)
polygon(d_before, col = adjustcolor("#e53e3e", alpha.f = 0.25), border = "#e53e3e", lwd = 2)
abline(v = stats_before["Mean"], col = "#c53030", lty = 2, lwd = 1.6)
abline(v = stats_after["Mean"], col = "#2f855a", lty = 2, lwd = 1.6)
legend(
  "topright",
  legend = c(
    sprintf("Before (skew=%.2f)", stats_before["Skewness"]),
    sprintf("After (skew=%.2f)", stats_after["Skewness"]),
    sprintf("Mean Before ($%.0f)", stats_before["Mean"]),
    sprintf("Mean After ($%.0f)", stats_after["Mean"])
  ),
  col = c("#e53e3e", "#2f855a", "#c53030", "#2f855a"),
  lty = c(1, 1, 2, 2), lwd = 2, bg = "white", cex = 0.8
)

# ------------------------------------------------------------------------------
# 4. Handling Outliers (Winsorization & Log Transformation)
# ------------------------------------------------------------------------------
df_winsorized <- df
df_winsorized$Sales_Winsorized <- pmax(lower_bound, pmin(upper_bound, df_winsorized$Sales))
df_winsorized$Sales_Log        <- log(df_winsorized$Sales)

stats_win <- summarize_sales(df_winsorized$Sales_Winsorized)

comparison_df <- data.frame(
  Statistic                 = names(stats_before),
  Original_n200             = round(stats_before, 2),
  Removed_n188              = round(stats_after, 2),
  Winsorized_n200           = round(stats_win, 2),
  Removed_vs_Original_Pct   = round((stats_after - stats_before) / stats_before * 100, 2),
  Winsorized_vs_Original_Pct = round((stats_win - stats_before) / stats_before * 100, 2),
  row.names                 = NULL
)

cat("\n================================================================================\n")
cat("4.A Three-Way Comparison: Original vs. Outliers Removed vs. Winsorized\n")
cat("================================================================================\n")
print(comparison_df, row.names = FALSE)

cat("\nModified Records (Winsorized to Bounds):\n")
modified_rows <- df_winsorized[
  df_winsorized$is_outlier_iqr,
  c("TransactionID", "Product_Category", "Region", "Sales", "Sales_Winsorized")
]
modified_rows <- modified_rows[order(modified_rows$Sales), ]
names(modified_rows)[4:5] <- c("Original_Sales", "Winsorized_Sales")
print(modified_rows, row.names = FALSE)

# --- Plot 5: 2x3 Comparison of Outlier Handling Strategies --------------------
par(mfrow = c(2, 3), mar = c(4, 4, 3.5, 1))

series_list <- list(
  list(x = df$Sales, title = "Original Sales (n=200)", col = "#e53e3e"),
  list(x = df_removed$Sales, title = "Outliers Removed (n=188)", col = "#927979"),
  list(x = df_winsorized$Sales_Winsorized, title = "Winsorized (n=200)", col = "#3ee59f")
)

# Top row: Histograms with Mean & Median
for (item in series_list) {
  x <- item$x
  hist(
    x, breaks = 15, col = item$col, border = "white", xlim = c(1500, 18500),
    main = sprintf("%s\nSkew = %.2f | SD = $%.0f", item$title, calc_skewness(x), sd(x)),
    xlab = "Sales (USD)", ylab = "Count"
  )
  abline(v = mean(x), col = "black", lty = 2, lwd = 1.8)
  abline(v = median(x), col = "red", lty = 1, lwd = 1.8)
  legend("topright",
         legend = c(sprintf("Mean: $%.0f", mean(x)), sprintf("Median: $%.0f", median(x))),
         col = c("black", "red"), lty = c(2, 1), lwd = 1.8, bg = "white", cex = 0.75)
}

# Bottom row: Horizontal boxplots on matching x-axis
for (item in series_list) {
  boxplot(
    item$x, horizontal = TRUE, col = adjustcolor(item$col, alpha.f = 0.7),
    ylim = c(1500, 18500), xlab = "Sales (USD)",
    pch = 16, outcol = "#e53e3e"
  )
  abline(v = lower_bound, col = "#805ad5", lty = 3, lwd = 2)
  abline(v = upper_bound, col = "#dd6b20", lty = 3, lwd = 2)
  legend("bottomright",
         legend = c(sprintf("LB = $%.0f", lower_bound), sprintf("UB = $%.0f", upper_bound)),
         col = c("#805ad5", "#dd6b20"), lty = 3, lwd = 2, bg = "white", cex = 0.75)
}

# Reset plotting layout
par(mfrow = c(1, 1))

cat("\n=================================================================\n")
cat("4.B Log Transformation Skewness Check\n")
cat("=================================================================\n")
cat(sprintf("Original Sales Skewness   : %.4f\n", calc_skewness(df$Sales)))
cat(sprintf("Log(Sales) Skewness       : %.4f\n", calc_skewness(df_winsorized$Sales_Log)))
cat(sprintf("Winsorized Sales Skewness : %.4f\n", calc_skewness(df_winsorized$Sales_Winsorized)))
cat(sprintf("Removed-Outliers Skewness : %.4f\n", calc_skewness(df_removed$Sales)))
cat("\nNote: Log transformation reduces skewness from 3.35 to 1.69 without capping,\n")
cat("while Winsorization reduces skewness to 0.48 and keeps original dollar units.\n")

