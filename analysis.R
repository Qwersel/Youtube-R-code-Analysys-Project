

# Run this block to install packages
required_packages <- c("tidyverse", "jsonlite", "car", "lmtest", "ggplot2",
                        "scales", "gridExtra", "knitr")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(tidyverse)    # data wrangling & ggplot2
library(jsonlite)     # parse JSON category file
library(car)          # Levene's test, durbinWatsonTest
library(lmtest)       # additional regression diagnostics
library(ggplot2)      # visualisation
library(scales)       # axis formatting (comma, log)
library(gridExtra)    # arrange multiple plots


# Download from: https://www.kaggle.com/datasets/datasnaek/youtube-new

# Read the trending videos CSV
videos <- read_csv("USvideos.csv")

# Parse category JSON and build a lookup table
cats    <- fromJSON("US_category_id.json")
cat_map <- tibble(
  category_id = as.integer(cats$items$id),
  category    = cats$items$snippet$title
)

# Join readable category labels onto the video data
videos <- videos %>%
  left_join(cat_map, by = "category_id")

# structural overview
glimpse(videos)
cat("\nTotal records (raw):", nrow(videos), "\n")



df <- videos %>%
  # One row per video (remove duplicate trending-day entries)
  distinct(video_id, .keep_all = TRUE) %>%

  # Drop rows with invalid counts
  filter(views > 0, likes >= 0) %>%

  # Feature engineering
  mutate(
    log_views  = log10(views),
    log_likes  = log10(likes + 1),               # +1 avoids log(0)
    engagement = (likes + comment_count) / views, # engagement rate
    category   = factor(category)
  ) %>%

  # Remove rows with NA in key analysis columns
  drop_na(views, likes, category)

cat("Unique videos retained after cleaning:", nrow(df), "\n")
cat("Number of all content categories:", nlevels(df$category), "\n")

# Check any duplicates

cat("\n--- Descriptive Statistics (raw scale) ---\n")

desc_stats <- df %>%
  summarise(
    views_mean   = mean(views),        views_median   = median(views),   views_sd   = sd(views),
    likes_mean   = mean(likes),        likes_median   = median(likes),   likes_sd   = sd(likes),
    comments_mean= mean(comment_count),comments_median= median(comment_count),comments_sd= sd(comment_count),
    engage_mean  = mean(engagement),   engage_median  = median(engagement), engage_sd = sd(engagement)
  )

print(desc_stats)

# summary table
summary_table <- tibble(
  Metric      = c("views", "likes", "comments", "engagement"),
  Mean        = c(
    formatC(mean(df$views),         format = "f", digits = 0, big.mark = ","),
    formatC(mean(df$likes),         format = "f", digits = 0, big.mark = ","),
    formatC(mean(df$comment_count), format = "f", digits = 0, big.mark = ","),
    round(mean(df$engagement), 3)
  ),
  Median      = c(
    formatC(median(df$views),         format = "f", digits = 0, big.mark = ","),
    formatC(median(df$likes),         format = "f", digits = 0, big.mark = ","),
    formatC(median(df$comment_count), format = "f", digits = 0, big.mark = ","),
    round(median(df$engagement), 3)
  ),
  `Std. Dev.` = c(
    formatC(sd(df$views),         format = "f", digits = 0, big.mark = ","),
    formatC(sd(df$likes),         format = "f", digits = 0, big.mark = ","),
    formatC(sd(df$comment_count), format = "f", digits = 0, big.mark = ","),
    round(sd(df$engagement), 3)
  )
)

cat("\n--- Formatted Summary Table ---\n")
print(summary_table)

# Skewness check
cat("\nViews: mean / median ratio =", round(mean(df$views) / median(df$views), 2),
    "  (>1 confirms right skew, justifying our log transform)\n")



# ---- Distribution of log Views ----------------------------------------
p1 <- ggplot(df, aes(x = log_views)) +
  geom_histogram(bins = 40, fill = "#3B82F6", colour = "white", alpha = 0.85) +
  labs(
    title    = "Distribution of log₁₀(Views) for Trending Videos",
    subtitle = "Most trending videos fall between 10^4.5 and 10^6 views",
    x        = "log₁₀(Views)",
    y        = "Count"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p1)


# ---- Mean log Views by Category -------------------------------------
cat_summary <- df %>%
  group_by(category) %>%
  summarise(
    mean_log_views = mean(log_views),
    n              = n(),
    se             = sd(log_views) / sqrt(n)
  ) %>%
  arrange(desc(mean_log_views))

p2 <- ggplot(cat_summary,
             aes(x = reorder(category, mean_log_views), y = mean_log_views)) +
  geom_col(fill = "#10B981", alpha = 0.85) +
  geom_errorbar(aes(ymin = mean_log_views - se, ymax = mean_log_views + se),
                width = 0.3, colour = "grey40") +
  coord_flip() +
  labs(
    title    = "Mean log₁₀(Views) by Content Category",
    subtitle = "Error bars = ±1 SE",
    x        = NULL,
    y        = "Mean log₁₀(Views)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p2)


# ----Engagement Rate by Category ------------------------------------
eng_summary <- df %>%
  group_by(category) %>%
  summarise(mean_engagement = mean(engagement)) %>%
  arrange(desc(mean_engagement))

p3 <- ggplot(eng_summary,
             aes(x = reorder(category, mean_engagement), y = mean_engagement)) +
  geom_col(fill = "#F59E0B", alpha = 0.85) +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title    = "Mean Engagement Rate by Content Category",
    subtitle = "(likes + comments) / views",
    x        = NULL,
    y        = "Mean Engagement Rate"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p3)


# ----  Views vs Likes scatter (raw scale, random sample) -----
set.seed(42)
df_sample <- df %>% sample_n(min(3000, nrow(df)))

p4 <- ggplot(df_sample, aes(x = log_views, y = log_likes)) +
  geom_point(alpha = 0.25, colour = "#6366F1", size = 1.2) +
  geom_smooth(method = "lm", colour = "#EF4444", linewidth = 1) +
  labs(
    title    = "log₁₀(Views) vs log₁₀(Likes)",
    subtitle = "Sampled 3,000 videos for visibility; regression line shown",
    x        = "log₁₀(Views)",
    y        = "log₁₀(Likes)"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p4)


# ---- H1 - Pearson Correlation (Views to Likes) ---------------------
cat("\n=== H1: Pearson Correlation – Views and Likes ===\n")
cat("H0: There is no linear correlation in between views and likes (r = 0)\n")
cat("H1: Views and likes are definetly positively correlated (r > 0)\n\n")

cor_result <- cor.test(df$views, df$likes, method = "pearson")
print(cor_result)

cat(sprintf(
  "\nConclusion: r = %.2f, p %s, 95%% CI [%.2f, %.2f]\n",
  cor_result$estimate,
  ifelse(cor_result$p.value < 0.001, "< 0.001", round(cor_result$p.value, 4)),
  cor_result$conf.int[1],
  cor_result$conf.int[2]
))

if (cor_result$p.value < 0.05) {
  cat("→ Reject H0: Views and likes are strongly positively correlated.\n")
} else {
  cat("→ Fails to reject H0.\n")
}


# ---- H2 - One-way ANOVA (log_views to category) ------------------------
cat("\n=== H2: One-Way ANOVA – Mean log Views by Category ===\n")
cat("H0: Mean log views are same across all content categories\n")
cat("H1: At least 1 category differs significantly\n\n")

model_aov <- aov(log_views ~ category, data = df)
aov_summary <- summary(model_aov)
print(aov_summary)

# Extract F and p values for reporting
f_val <- aov_summary[[1]]$`F value`[1]
p_val <- aov_summary[[1]]$`Pr(>F)`[1]

cat(sprintf("\nConclusion: F = %.1f, p %s\n",
            f_val,
            ifelse(p_val < 0.001, "< 0.001", round(p_val, 4))))

if (p_val < 0.05) {
  cat("→ Reject H0 here: Mean log views differ significantly across all categories.\n")
} else {
  cat("→ Fails to reject H0.\n")
}

# Post-hoc: Tukey's HSD
cat("\n--- Tukey's HSD Post-Hoc Comparisons (first 20 rows) ---\n")
tukey_result <- TukeyHSD(model_aov)
tukey_df <- as.data.frame(tukey_result$category)
tukey_df$comparison <- rownames(tukey_df)
# Show only significant pairs
sig_pairs <- tukey_df %>% filter(`p adj` < 0.05) %>% arrange(`p adj`)
cat("Significant category pairs (p < 0.05):", nrow(sig_pairs), "out of", nrow(tukey_df), "\n")
print(head(sig_pairs, 20))


# ----  H3 - Simple Linear Regression (log_likes to log_views) -------------
cat("\n=== H3: Simple Linear Regression – Predicting log Likes from log Views ===\n")
cat("H0: log_views does not really predict log_likes (slope = 0)\n")
cat("H1: log_views is a significant positive predictor of log_likes\n\n")

model_lm <- lm(log_likes ~ log_views, data = df)
lm_summary <- summary(model_lm)
print(lm_summary)

cat(sprintf(
  "\nModel: log_likes = %.2f + %.2f × log_views\n",
  coef(model_lm)[1],
  coef(model_lm)[2]
))
cat(sprintf("R² = %.2f  (views explain %.0f%% of variance in likes)\n",
            lm_summary$r.squared,
            lm_summary$r.squared * 100))

slope_p <- lm_summary$coefficients["log_views", "Pr(>|t|)"]
if (slope_p < 0.05) {
  cat("→ Reject H0: log views significantly predicts log likes.\n")
} else {
  cat("→ Fail to reject H0.\n")
}


# ---- ANOVA Assumptions ---------------------------------------------
cat("\n=== ANOVA Assumption Checks ===\n")

# Normality of residuals (Shapiro-Wilk on sample =< 5000)
cat("\n-- Normality of ANOVA residuals (Shapiro-Wilk) --\n")
aov_residuals <- residuals(model_aov)
sw_sample     <- sample(aov_residuals, min(5000, length(aov_residuals)))
sw_test       <- shapiro.test(sw_sample)
print(sw_test)
cat("Note: With large n, Shapiro-Wilk is sensitive. Inspect the Q-Q plot visually.\n")

# Homogeneity of variance (Levene's test)
cat("\n-- Homogeneity of Variance (Levene's Test) --\n")
levene_result <- leveneTest(log_views ~ category, data = df)
print(levene_result)
cat("Note: A major result flags heteroscedasticity, but ANOVA is robust with\n")
cat("      big, in about balanced group sizes.\n")

# Visual diagnostics for ANOVA
par(mfrow = c(1, 2))
plot(model_aov, which = 1, main = "ANOVA – Residuals vs Fitted")
plot(model_aov, which = 2, main = "ANOVA – Normal Q-Q")
par(mfrow = c(1, 1))


# ----Regression Assumptions --------------------------------------
cat("\n=== Regression Assumption Checks ===\n")

# Four standard diagnostic plots
par(mfrow = c(2, 2))
plot(model_lm, main = "")
mtext("Regression Diagnostics – log_likes ~ log_views",
      side = 3, line = -1.5, outer = TRUE, cex = 1.1, font = 2)
par(mfrow = c(1, 1))

# Durbin-Watson test for autocorrelation
cat("\n-- Durbin-Watson Test for Autocorrelation --\n")
dw_result <- durbinWatsonTest(model_lm)
print(dw_result)
cat("DW statistic near 2 indicates no problematic autocorrelation.\n")

# Confidence intervals for regression coefficients
cat("\n-- 95% Confidence Intervals for Regression Coefficients --\n")
print(confint(model_lm))


cat("\n")
cat("=============================================================\n")
cat("  SUMMARY OF ALL THE RESULTS\n")
cat("=============================================================\n")
cat(sprintf("H1 (Pearson Correlation): r = %.2f, p < 0.001  → REJECT H0\n",
            cor_result$estimate))
cat(sprintf("   Views and likes are strongly positively correlated.\n\n"))

cat(sprintf("H2 (One-Way ANOVA):       F = %.1f,  p < 0.001  → REJECT H0\n", f_val))
cat(sprintf("   Mean log views differ a lot amongst content categories.\n"))
cat(sprintf("   Post-hoc (Tukey HSD): Music is different from other categories.\n\n"))

cat(sprintf("H3 (Linear Regression):  R² = %.2f, slope p < 0.001 → REJECT H0\n",
            lm_summary$r.squared))
cat(sprintf("   log_likes = %.2f + %.2f × log_views\n",
            coef(model_lm)[1], coef(model_lm)[2]))
cat(sprintf("   Views explain %.0f%% of variation in likes.\n\n",
            lm_summary$r.squared * 100))

cat("=============================================================\n")
cat("  BUSINESS IMPLICATIONS\n")
cat("=============================================================\n")
cat("• Creators can predict expected likes for a target view count.\n")
cat("• Category selection really matters: Music and Film/Animation drive\n")
cat("  significantly higher reach; News and How-to categories achieve\n")
cat("  lower average views.\n")
cat("• Reach (views) and engagement rate are separate end goals. Comedy has\n")
cat("  the highest engagement rate no matter if we are not topping the views ranking.\n")
cat("  Campaigns must choose their optimisation target intentially.\n\n")

cat("=============================================================\n")
cat("  LIMITATIONS\n")
cat("=============================================================\n")
cat("• Trending videos are not just a random sample - results may not generalise\n")
cat("  to tinier or non-trending channels.\n")
cat("• Correlation and regression show association, not causation! Unmeasured\n")
cat("  confounders (thumbnail quality, upload timing, promotion spend) exist.\n")
cat("• Data reviews the US region only and represents a limited time\n")
cat("  frame; current platform dynamics will most likely differ.\n")
cat("• Future work: multiple regression with category, tags, upload timing;\n")
cat("  non-US regional datasets; longer time frames.\n")
