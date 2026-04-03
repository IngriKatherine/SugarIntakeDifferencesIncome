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
food$log0_sugar = log(food$sugar)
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

#rm(food)

#########################################################################################
##### Design-Based Kruskal–Wallis Test Results
survey_design <- svydesign(ids = ~1,weights = ~weight, data = df)
svyranktest(sugar ~ income_pov_cat, design = survey_design, test = "KruskalWallis")

##########################################################################################
####### Bootstrap
# Weighted mean and CI by group
svyby(~sugar, ~income_pov_cat, survey_design, svymean, vartype = c("ci"))  

set.seed(123)

boot_design <- as.svrepdesign(survey_design, type = "bootstrap", replicates = 10000)

results_boot <- svyby(
  ~sugar, 
  ~income_pov_cat, 
  boot_design, 
  svymean, 
  vartype = c("ci")
)

print(results_boot)

results_boot_plot <- results_boot %>%
  rename(
    mean_sugar = sugar,
    lower_95   = ci_l,
    upper_95   = ci_u
  )

# Custom colors
my_colors <- c("<100"    = "#7AEBD1",
               "100-200" = "#27B291",
               "200-300" = "#12705A",
               "300-400" = "#124E70",
               "400-500" = "#277EB0",
               "500+"    = "#6FC2F2",
               "NA"      = "gray")

# ---- PLOT ----
gboots=ggplot(results_boot_plot, aes(x = income_pov_cat, y = mean_sugar, color = income_pov_cat)) +
  
  # CI whiskers
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 0.15, size = 1) +
  
  # mean dot
  geom_point(size = 4) +
  
  # mean value as text (2 digits)
  geom_text(aes(label = sprintf("%.2f", mean_sugar)),
            hjust = -0.3, vjust = 0.5, size = 5) +
  
  scale_color_manual(values = my_colors, drop = FALSE) +
  
  labs(
    x = "Income to Poverty Ratio Category",
    y = "Sugar Intake (g)",
    title="Mean and 95% C.I. Survey Weighted Boostrap",
    caption="Source:Author's calculations using WWEIA 2021-2023. \nNote: 10,000 simulations using survey weights.",
    color = "Income Group"
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(hjust = 0, size = 10, margin = margin(t = 10))
  ) +
  
  # Expand x-axis so labels fit
  scale_x_discrete(drop = FALSE)

ggsave("output/Result_Bootsmean_sugar_income.png", plot = gboots, width = 8, height = 6, dpi = 300)

