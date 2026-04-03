## EDA
rm(list = ls())
#### Preliminary
# Libraries
library(dplyr)
library(tidyverse)
library(ggplot2)
library(scales)
library(survey)
library(wCorr)
library(tidyr)
# To export final dataset as parquet for efficient output
library(arrow)
library(treemapify)
library(Hmisc)

#Set Working Directory as the DataScienceProject folder
getwd()
setwd("..")

##### Read dataset
food <- read_parquet("proc_data/food_final.parquet")
food$log_sugar = log(1 + food$sugar)
survey_design <- svydesign(ids = ~1,weights = ~weight, data = food)
weighted_model <- svyglm(log_sugar ~ incomepovline, design = survey_design)
summary(weighted_model)
weighted_model2 <- svyglm(log_sugar ~ incomepovline + gender, design = survey_design)
summary(weighted_model2)
weighted_model3 <- svyglm(log_sugar ~ incomepovline + gender + education, design = survey_design)
summary(weighted_model3)


food$income_pov_cat <- cut(
  food$incomepovline,
  breaks = c(-Inf, 1, 2, 3, 4, 5, Inf),
  labels = c(
    "<100",
    "100-200",
    "200-300",
    "300-400",
    "400-500",
    "500+"
  ),
  right = FALSE
)

##### Distribution of Sugar
## Weighted mean and sd for sugar
m_sugar  <- with(food, weighted.mean(sugar, weight, na.rm = TRUE))
sd_sugar <- with(food, {
  # weighted variance then sqrt
  mu <- weighted.mean(sugar, weight, na.rm = TRUE)
  sqrt(weighted.mean((sugar - mu)^2, weight, na.rm = TRUE))
})

g1 <- ggplot(food, aes(x = sugar)) +
  geom_histogram(
    aes(
      y      = after_stat(density),
      weight = weight
    ),
    bins  = 30,
    alpha = 0.5,
    color = "#4DBBD5",
    fill  = "#4DBBD5"
  ) +
  geom_density(
    aes(weight = weight),
    color = "#00A087",
    size  = 1.2,
    alpha = 0.3,
    na.rm = TRUE
  ) +
  stat_function(
    fun  = dnorm,
    args = list(
      mean = m_sugar,
      sd   = sd_sugar
    ),
    color    = "#E64B35",
    size     = 1,
    linetype = "dashed"
  ) +
  labs(
    title    = "Distribution of Sugar Intake",
    subtitle = "Histogram with density curve and normal distribution overlay",
    x        = "Sugar intake (grams)",
    y        = "Density",
    caption  = "Note: Orange red dashed line represents the weighted normal distribution. \nCalculations using survey weights."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.caption   = element_text(hjust = 0),
    legend.position = "bottom",
    strip.text      = element_text(face = "bold")
  )

ggsave("output/EDA_dist_sugar_weighted.png", plot = g1, width = 8, height = 6, dpi = 300)


##### Distribution of Income
## Weighted mean and sd for income
m_income  <- with(food, weighted.mean(incomepovline, weight, na.rm = TRUE))
sd_income <- with(food, {
  # weighted variance then sqrt
  mu <- weighted.mean(incomepovline, weight, na.rm = TRUE)
  sqrt(weighted.mean((incomepovline - mu)^2, weight, na.rm = TRUE))
})

g33 <- ggplot(food, aes(x = incomepovline)) +
  geom_histogram(
    aes(
      y      = after_stat(density),
      weight = weight
    ),
    bins  = 30,
    alpha = 0.5,
    color = "#4DBBD5",
    fill  = "#4DBBD5"
  ) +
  geom_density(
    aes(weight = weight),
    color = "#00A087",
    size  = 1.2,
    alpha = 0.3,
    na.rm = TRUE
  ) +
  stat_function(
    fun  = dnorm,
    args = list(
      mean = m_income,
      sd   = sd_income
    ),
    color    = "#E64B35",
    size     = 1,
    linetype = "dashed"
  ) +
  labs(
    title    = "Distribution of Ratio Income to Poverty Line",
    subtitle = "Histogram with density curve and normal distribution overlay",
    x        = "Ratio Income to Poverty Line (%)",
    y        = "Density",
    caption  = "Note: Orange red dashed line represents the weighted normal distribution. \nCalculations using survey weights."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.caption   = element_text(hjust = 0),
    legend.position = "bottom",
    strip.text      = element_text(face = "bold")
  )

ggsave("output/EDA_dist_income_weighted.png", plot = g33, width = 8, height = 6, dpi = 300)

##### Distribution of Log of Sugar
## Weighted mean and sd for log_sugar
m_logsugar  <- with(food, weighted.mean(log_sugar, weight, na.rm = TRUE))
sd_logsugar <- with(food, {
  mu <- weighted.mean(log_sugar, weight, na.rm = TRUE)
  sqrt(weighted.mean((log_sugar - mu)^2, weight, na.rm = TRUE))
})

g2 <- ggplot(food, aes(x = log_sugar)) +
  geom_histogram(
    aes(
      y      = after_stat(density),
      weight = weight
    ),
    bins  = 30,
    alpha = 0.5,
    color = "#4DBBD5",
    fill  = "#4DBBD5"
  ) +
  geom_density(
    aes(weight = weight),
    color = "#00A087",
    size  = 1.2,
    alpha = 0.3,
    na.rm = TRUE
  ) +
  stat_function(
    fun  = dnorm,
    args = list(
      mean = m_logsugar,
      sd   = sd_logsugar
    ),
    color    = "#E64B35",
    size     = 1,
    linetype = "dashed"
  ) +
  labs(
    title    = "Distribution of Log Sugar Intake",
    subtitle = "Histogram with density curve and normal distribution overlay",
    x        = "Logarithm Sugar intake (g)",
    y        = "Density",
    caption  = "Note: Orange red dashed line represents the weighted normal distribution.\nCalculations using survey weights."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.caption   = element_text(hjust = 0),
    legend.position = "bottom",
    strip.text      = element_text(face = "bold")
  )

ggsave("output/EDA_dist_logsugar_weighted.png", plot = g2, width = 8, height = 6, dpi = 300)

survey_design <- svydesign(ids = ~1, weights = ~weight, data = food)
weighted_model <- svyglm(log_sugar ~ 1, design = survey_design)
model_residuals <- residuals(weighted_model)
shapiro.test(model_residuals)

qqnorm(model_residuals)
qqline(model_residuals)

# We do not have normality

g3 <- ggplot(food, aes(x = incomepovline,
                       y = log_sugar,
                       weight = weight)) +   # <- weights set globally
  geom_point(
    color = "#4DBBD5",
    alpha = 0.5,
    size  = 2
  ) +
  geom_smooth(
    method = "lm",
    se     = TRUE,
    # use size if your ggplot2 version doesn't support linewidth
    linewidth = 1,
    color = "#E64B35",
    na.rm = TRUE
  ) +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Log Sugar Intake vs.\nRatio of Income to Poverty Line (Weighted)",
    x     = "Ratio of Family Income to Poverty Line (%)",
    y     = "Logarithm of Sugar Intake"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title  = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8))
  )

ggsave("output/EDA_scat_logsugar_income_weighted.png",
       plot = g3, width = 8, height = 6, dpi = 300)


##### Scatterplot of Sugar and Age
g4=ggplot(food, aes(x = age, y = log_sugar)) +
  geom_point(color = "#4DBBD5",
             alpha = 0.5,
             size = 2) +
  geom_smooth(method = "lm", se = TRUE,
              linewidth = 1,
              color = "#E64B35") +
  labs(
    title = "Log Sugar Intake vs. Age",
    x = "Age in years",
    y = "Logarithm of Sugar Intake"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    ),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8))
  )
ggsave("output/EDA_scat_logsugar_age.png", plot = g4, width = 8, height = 6, dpi = 300)

##### Scatterplot of Sugar and Number of Snacks
g5=ggplot(food, aes(x = numsnacks, y = log_sugar)) +
  geom_point(color = "#4DBBD5",
             alpha = 0.5,
             size = 2) +
  geom_smooth(method = "lm", se = TRUE,
              linewidth = 1,
              color = "#E64B35") +
  labs(
    title = "Log Sugar Intake vs. Number of snacks",
    x = "Number of Snacks consumed during the 24 hour survey window",
    y = "Logarithm of Sugar Intake"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    ),
    axis.title.x = element_text(margin = margin(t = 8)),
    axis.title.y = element_text(margin = margin(r = 8))
  )
ggsave("output/EDA_scat_logsugar_snacks.png", plot = g5, width = 8, height = 6, dpi = 300)

### NON-PARAMETRIC APPROACH
spearman_test_result <- cor.test(food$log_sugar, food$incomepovline, method = "spearman")
spearman_test_result

g22=ggscatter(
  data = food,
  x = "incomepovline",
  y = "log_sugar",
  add = "loess",            # <-- LOWESS instead of reg.line
  conf.int = TRUE,          # confidence band for loess
  cor.method = "spearman",
  xlab = "Ratio of Income to Poverty Line",
  ylab = "Logarithm of Sugar Intake",
  title = "Scatter Plot with Spearman Correlation",
  caption="Note: red line represents the LOESS locally weighted scatterplot smoother.\nCalculations using survey weights",
  color = "#4DBBD5",        # point color
  alpha = 0.5,              # (optional) match earlier transparency
  add.params = list(
    color = "#E64B35",      # LOWESS line color
    size = 1
  )
) +
  stat_cor(
    method = "spearman",
    label.x = min(food$incomepovline, na.rm = TRUE),
    label.y = max(food$log_sugar, na.rm = TRUE)
  )

ggsave("output/EDA_scat_logsugar_income_spearman.png",
       plot = g22, width = 8, height = 6, dpi = 300)


df <- subset(
  food,
  is.finite(incomepovline) &
    is.finite(log_sugar)     &
    is.finite(weight)        &
    !is.na(incomepovline)    &
    !is.na(log_sugar)        &
    !is.na(weight)           &
    weight > 0               # remove zero or negative weights
)

w_spearman <- weightedCorr(
  x       = df$incomepovline,
  y       = df$log_sugar,
  weights = df$weight,
  method  = "Spearman"
)

n_eff <- nrow(df)
t_val <- w_spearman * sqrt((n_eff - 2) / (1 - w_spearman^2))
p_val <- 2 * (1 - pt(abs(t_val), df = n_eff - 2))

g_weighted <- ggplot(food, aes(x = incomepovline, y = log_sugar)) +
  geom_point(
    aes(weight = weight),
    color = "#4DBBD5",
    alpha = 0.5,
    size  = 2
  ) +
  geom_smooth(
    aes(weight = weight),
    method    = "loess",
    se        = TRUE,
    color     = "#E64B35",
    linewidth = 1
  ) +
  labs(
    title = "Scatter Plot with Weighted Spearman Correlation",
    x     = "Ratio of Income to Poverty Line",
    y     = "Logarithm of Sugar Intake",
    caption = "Note: Orange line represents the LOESS locally weighted scatterplot smoother. Includes survey weights."
  ) +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  theme_minimal(base_size = 12) +
  annotate(
    "text",
    x = min(food$incomepovline, na.rm = TRUE),
    y = min(food$log_sugar,    na.rm = TRUE),
    hjust = 0,
    vjust = 0,
    label = paste0(
      "Weighted Spearman rho = ", round(w_spearman, 3), "\n",
      "p-value = ", format.pval(p_val, digits = 3)
    )
  )
g_weighted

ggsave("output/EDA_scat_logsugar_income_spearman.png",
       plot = g_weighted, width = 8, height = 6, dpi = 300)


############################################
# Colors you requested for the bars
my_colors <- c("gender"    = "#4DBBD5",
               "race"      = "#E64B35",
               "education" = "#00A087")


# ---- Prepare data: weighted sugar + within-variable shares ----
df_plot <- food %>%
  pivot_longer(
    cols = c(gender, race, education),
    names_to = "variable",
    values_to = "category"
  ) %>%
  group_by(variable, category) %>%
  summarise(
    weighted_n     = sum(weight, na.rm = TRUE),
    weighted_sugar = weighted.mean(sugar, weight, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(variable) %>%
  mutate(
    prop  = weighted_n / sum(weighted_n),      # share within each variable
    share_label = percent(prop, accuracy = 0.1)
  ) %>%
  ungroup() %>%
  mutate(full_cat = paste(variable, category, sep = ": "))

# ---- Rescale share so dots can be plotted on sugar scale ----
scale_factor <- max(df_plot$weighted_sugar, na.rm = TRUE) / 
  max(df_plot$prop,           na.rm = TRUE)

df_plot <- df_plot %>%
  mutate(prop_scaled = prop * scale_factor)

# ---- Plot: VERTICAL bars, NOT sorted ----
g55=ggplot(df_plot, aes(x = category)) +
  geom_col(aes(y = weighted_sugar, fill = variable, alpha = 0.4)) +
  geom_point(aes(y = prop_scaled), size = 3, color = "black") +
  geom_text(aes(y = prop_scaled, label = share_label),
            vjust = -0.7, size = 3.5) +
  scale_fill_manual(values = my_colors) +
  scale_y_continuous(
    name = "Average sugar consumption",
    expand = expansion(mult = c(0, 0.1)),
    sec.axis = sec_axis(
      ~ . / scale_factor,
      name   = "Share of people within each category",
      labels = percent_format()
    )
  ) +
  labs(
    title = "Average Sugar Consumption and Category Shares (Weighted)",
    x = "",
    fill = ""
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave("output/EDA_bar_sugar_shares_genderageeduc.png", plot = g55, width = 8, height = 6, dpi = 300)

g55
###
my_color <- "#00A087"       # violin fill color
mean_color <- "#E64B35"        # mean dot color

# ---- Weighted statistics ----
stats <- with(food, {
  wmean <- wtd.mean(incomepovline, weight, na.rm = TRUE)
  wq    <- wtd.quantile(incomepovline, weight,
                        probs = c(0.25, 0.5, 0.75),
                        na.rm = TRUE)
  data.frame(
    x = "",
    mean   = wmean,
    p25    = wq[1],
    median = wq[2],
    p75    = wq[3]
  )
})

stats$mean_label   <- paste0("Mean = ", round(stats$mean, 2))
stats$median_label <- paste0("Median = ", round(stats$median, 2))
stats$p25_label    <- paste0("P25 = ", round(stats$p25, 2))
stats$p75_label    <- paste0("P75 = ", round(stats$p75, 2))

ggplot(food, aes(x = "", y = incomepovline)) +
  
  # ---- Violin ----
geom_violin(
  aes(weight = weight),
  fill = my_color,
  color = "black",
  alpha = 0.2,         # transparency 40%
  width = 0.7,
  trim = FALSE
) +
  
  # ---- Median (horizontal line, thicker) ----
geom_point(
  data = stats,
  aes(x = x, y = median),
  shape = 95,          # horizontal line character
  size = 12,           # wider median line
  color = "#3C5488"
) +
  geom_text(
    data = stats,
    aes(x = x, y = median, label = median_label),
    vjust = 0, size = 2.5, fontface = "bold", color="#3C5488", hjust=1,
  ) +
  
  # ---- Mean (navy blue dot + label) ----
geom_point(
  data = stats,
  aes(x = x, y = mean),
  size = 2.5,
  color = mean_color,
  fill = mean_color,
  shape = 21,
  stroke = 0.8
) +
  
  geom_text(
    data = stats,
    aes(x = x, y = mean, label = mean_label),
    vjust = 1, size = 2.5, color = mean_color, fontface = "bold"
  ) +
  
  # ---- Labels and theme ----
labs(
  title = "Income-to-Poverty Line Distribution",
  x = "",
  y = "Income-to-poverty line ratio"
) +
  theme_minimal(base_size = 12) + 
  theme(
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  ) +
  
  # Extra space for labels
  expand_limits(y = stats$p75 * 1.2)

#########
# 1. Weighted proportions
education_share <- food %>%
  group_by(education) %>%
  summarise(weight_sum = sum(weight, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(prop = weight_sum / sum(weight_sum))

# 2. Convert proportions to 100 squares
parts <- 100
df_plot <- education_share %>%
  mutate(n = round(prop * parts)) %>%
  uncount(n) %>%
  mutate(
    square_id = row_number(),
    x = (square_id - 1) %% 10,     # 10×10 grid
    y = (square_id - 1) %/% 10
  )

# 3. Plot
ggplot(df_plot, aes(x, y, fill = education)) +
  geom_tile(color = "white") +
  scale_y_reverse() +
  coord_equal() +
  labs(
    title = "Weighted Proportion of Education Categories",
    x = NULL, y = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )


#########
## 1. Aggregate the data with weights
food_agg <- food %>%
  group_by(education, gender) %>%
  summarise(weight_sum = sum(weight, na.rm = TRUE), .groups = "drop") %>%
  group_by(education) %>%
  mutate(
    pct_in_educ = weight_sum / sum(weight_sum),                     # % of each gender within education
    gender_label = paste0(gender, "\n", percent(pct_in_educ, 1))    # label to show in each small block
  ) %>%
  ungroup()

## 2. Treemap: area = weighted share, big blocks = education, inside = gender
ggplot(
  food_agg,
  aes(
    area      = weight_sum,   # size is weighted
    fill      = education,    # colour by education (like regions in your example)
    subgroup  = education,    # big rectangles
    label     = gender_label  # text in the smaller rectangles (gender + %)
  )
) +
  geom_treemap() +
  geom_treemap_subgroup_border(colour = "white", size = 2) +  # borders around education blocks
  geom_treemap_subgroup_text(
    aes(label = education),   # big text: education name
    colour   = "white",
    place    = "centre",
    grow     = TRUE,
    alpha    = 0.7,
    fontface = "bold",
    min.size = 10
  ) +
  geom_treemap_text(          # smaller text: gender + %
    colour   = "black",
    place    = "centre",
    reflow   = TRUE,
    min.size = 4
  ) +
  labs(
    title = "Weighted distribution of education and gender",
    subtitle = "Area ∝ sum of weights"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "black"),
    panel.background = element_rect(fill = "black")
  )



# calculate median
med_val <- median(food$incomepovline, na.rm = TRUE)

ggplot(food, aes(x = "", y = incomepovline)) +
  geom_violin(
    trim = FALSE,
    fill = scales::alpha("seagreen3", 0.3),  # light transparent green
    color = "seagreen4",                     # darker green border
    linewidth = 1
  ) +
  labs(
    title = "Distribution of Income-to-Poverty Line Ratio",
    x = "",
    y = ""
  ) +
  scale_y_continuous(
    labels = scales::percent_format(),
    breaks = seq(0, max(food$incomepovline, na.rm = TRUE), by = 0.5) # adjust as desired
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_blank(), # no category label needed
    axis.title = element_blank()
  )


gf=ggplot(food, aes(x = incomepovline)) +
  geom_density(
    aes(weight = weight),          # <-- survey weights included here
    fill = scales::alpha("seagreen3", 0.3),
    color = "seagreen4",
    linewidth = 1.2,
    adjust = 1.2
  ) +
  labs(
    title = "Weighted Distribution of Income-to-Poverty Line Ratio",
    x = "",
    y = ""
  ) +
  scale_x_continuous(labels = scales::percent_format()) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

ggsave("output/EDA_dist_income.png", plot = gf, width = 8, height = 6, dpi = 300)






##########################################################################################
####### Bootstrap
set.seed(123)

B <- 100000  # number of bootstrap resamples

# Make sure income_pov_cat is a factor with fixed levels
df$income_pov_cat <- factor(df$income_pov_cat)
g   <- as.integer(df$income_pov_cat)   # group index (1..G)
G   <- nlevels(df$income_pov_cat)
n   <- nrow(df)

x   <- df$sugar
w   <- df$weight

# Matrix to store bootstrap means:
# rows = replicates, cols = income groups
boot_means <- matrix(NA_real_, nrow = B, ncol = G)

for (b in seq_len(B)) {
  # resample rows with replacement
  idx <- sample.int(n, size = n, replace = TRUE)
  
  # resampled data
  gi <- g[idx]
  xi <- x[idx]
  wi <- w[idx]
  
  # weighted mean per group using rowsum (fast)
  num <- rowsum(xi * wi, gi, reorder = FALSE)
  den <- rowsum(wi,     gi, reorder = FALSE)
  
  boot_means[b, ] <- as.vector(num / den)
}

# Now summarise across bootstrap replicates
mean_sugar <- colMeans(boot_means, na.rm = TRUE)
lower_95   <- apply(boot_means, 2, quantile, 0.025, na.rm = TRUE)
upper_95   <- apply(boot_means, 2, quantile, 0.975, na.rm = TRUE)

results <- data.frame(
  income_pov_cat = levels(df$income_pov_cat),
  mean_sugar     = mean_sugar,
  lower_95       = lower_95,
  upper_95       = upper_95
)

results


#### THE WEIGHTS ARE MAKING IT WEIRD

set.seed(123)

B <- 100000  # number of bootstrap resamples

# Make sure income_pov_cat is a factor with fixed levels
df$income_pov_cat <- factor(df$income_pov_cat)
g   <- as.integer(df$income_pov_cat)   # group index (1..G)
G   <- nlevels(df$income_pov_cat)
n   <- nrow(df)

x   <- df$sugar

# Matrix to store bootstrap means:
# rows = replicates, cols = income groups
boot_means <- matrix(NA_real_, nrow = B, ncol = G)

for (b in seq_len(B)) {
  # resample rows with replacement
  idx <- sample.int(n, size = n, replace = TRUE)
  
  gi <- g[idx]
  xi <- x[idx]
  
  # sum and count per group
  num <- rowsum(xi, gi, reorder = FALSE)               # sum(x) by group
  den <- as.numeric(tabulate(gi, nbins = G))           # count by group
  
  boot_means[b, ] <- as.vector(num / den)
}

# Summarise across bootstrap replicates
mean_sugar <- colMeans(boot_means, na.rm = TRUE)
lower_95   <- apply(boot_means, 2, quantile, 0.025, na.rm = TRUE)
upper_95   <- apply(boot_means, 2, quantile, 0.975, na.rm = TRUE)

results_no_weights <- data.frame(
  income_pov_cat = levels(df$income_pov_cat),
  mean_sugar     = mean_sugar,
  lower_95       = lower_95,
  upper_95       = upper_95
)

results_no_weights



# custom colors
my_colors <- c("<100"    = "#7AEBD1",
               "100-200" = "#27B291",
               "200-300" = "#12705A",
               "300-400" = "#124E70",
               "400-500" = "#277EB0",
               "500+"    = "#6FC2F2",
               "NA"      = "gray")

# ---- PLOT ----
ggplot(results_no_weights, aes(x = income_pov_cat, y = mean_sugar, color = income_pov_cat)) +
  
  # CI whiskers
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 0.15, size = 1) +
  
  # median dot
  geom_point(size = 4) +
  
  # median value as text (1 digit)
  geom_text(aes(label = sprintf("%.2f", mean_sugar)),
            hjust = -0.3, vjust = 0.5, size = 5) +
  
  scale_color_manual(values = my_colors, drop = FALSE) +
  
  labs(
    x = "Income-to-Poverty Ratio Category",
    y = "Median Sugar Intake (grams)",
    color = "Income Group"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  
  # Expand x-axis so labels fit
  scale_x_discrete(drop = FALSE)
