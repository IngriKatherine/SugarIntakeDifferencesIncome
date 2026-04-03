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


survey_design <- svydesign(ids = ~1,weights = ~weight, data = food)
weighted_model <- svyglm(log_sugar ~ incomepovline, design = survey_design)
summary(weighted_model)
weighted_model2 <- svyglm(log_sugar ~ incomepovline + gender, design = survey_design)
summary(weighted_model2)
weighted_model3 <- svyglm(log_sugar ~ incomepovline + gender + education, design = survey_design)
summary(weighted_model3)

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

############################################
# Colors you requested for the bars
my_colors <- c("<100"    = "#7AEBD1",
               "100-200"      = "#27B291",
               "200-300"      = "#12705A",
               "300-400"      = "#124E70",
               "400-500"      = "#277EB0",
               "500+" = "#6FC2F2",
               "NA" = "gray")


# ---- Prepare data: weighted sugar + within-variable shares ----
df_plot <- food %>%
  group_by(income_pov_cat) %>%
  summarise(
    weighted_n     = sum(weight, na.rm = TRUE),
    weighted_sugar = weighted.mean(log_sugar, weight, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prop  = weighted_n / sum(weighted_n),      # share within each variable
    share_label = percent(prop, accuracy = 0.1)
  ) %>%
  ungroup()

# ---- Rescale share so dots can be plotted on sugar scale ----
scale_factor <- max(df_plot$weighted_sugar, na.rm = TRUE) / 
  max(df_plot$prop,           na.rm = TRUE)

df_plot <- df_plot %>%
  mutate(prop_scaled = prop * scale_factor)

# ---- Plot: VERTICAL bars, NOT sorted ----
ginc = ggplot(df_plot, aes(x = income_pov_cat)) +
  geom_col(aes(y = weighted_sugar, fill = income_pov_cat, alpha = 0.4)) +
  geom_point(aes(y = prop_scaled), size = 3, color = "black") +
  geom_text(aes(y = prop_scaled, label = share_label),
            vjust = -0.7, size = 3.5) +
  scale_fill_manual(values = my_colors) +
  
  scale_y_continuous(
    name = "Average sugar consumption (grams)",
    breaks = seq(0, max(df_plot$weighted_sugar) * 1.1, by = 10),
    
    expand = expansion(mult = c(0, 0.1)),
    
    sec.axis = sec_axis(
      ~ . / scale_factor,
      name = "Percentage of people in each category",
      breaks = seq(0, 1, by = 0.05),   # every 5%
      labels = percent_format()
    )
  ) +
  
  labs(
    title = "Average Sugar Consumption and Sample Shares by Income",
    caption = "Source:Author's calculations using WWEIA 2021-2023. \nNote: Calculations using survey weights.",
    x = "",
    fill = ""
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(hjust = 0, size = 10, margin = margin(t = 10))
  )

ggsave("output/EDA_bar_sugar_shares_income.png", plot = ginc, width = 8, height = 6, dpi = 300)


my_colors <- c("<100"    = "#7AEBD1",
               "100-200" = "#27B291",
               "200-300" = "#12705A",
               "300-400" = "#124E70",
               "400-500" = "#277EB0",
               "500+"    = "#6FC2F2",
               "NA"      = "gray")

# ---- Plot: VIOLIN plots of sugar by income ----
ginc2=ggplot(food, aes(x = income_pov_cat, y = log_sugar, fill = income_pov_cat)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  stat_summary(fun = median, geom = "point", size = 2, color = "black") +
  stat_summary(fun = median, geom = "text",
    aes(label = sprintf("%.2f", after_stat(y))),
    vjust = -0.8, size = 3, color = "black") + 
  scale_fill_manual(values = my_colors) +
  scale_y_continuous(
    name = "Logarithm sugar consumption",
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  labs(
    title = "Distribution of Sugar Consumption by Income",
    caption = "Source: Author's calculations using WWEIA 2021–2023.\nNote: Calculations use survey weights.",
    x = "",
    fill = ""
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(hjust = 0, size = 10, margin = margin(t = 10))
  )
ggsave("output/EDA_violing_sugar_income.png", plot = ginc2, width = 8, height = 6, dpi = 300)

### In grams:

my_colors <- c("<100"    = "#7AEBD1",
               "100-200" = "#27B291",
               "200-300" = "#12705A",
               "300-400" = "#124E70",
               "400-500" = "#277EB0",
               "500+"    = "#6FC2F2",
               "NA"      = "gray")

# ---- Plot: VIOLIN plots of sugar by income ----
ginc2=ggplot(food, aes(x = income_pov_cat, y = sugar, fill = income_pov_cat)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  stat_summary(fun = median, geom = "point", size = 2, color = "black") +
  stat_summary(fun = median, geom = "text",
               aes(label = sprintf("%.2f", after_stat(y))),
               vjust = -0.8, size = 3, color = "black") + 
  scale_fill_manual(values = my_colors) +
  scale_y_continuous(
    name = "Sugar Intake (g)",
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  labs(
    title = "Distribution of Sugar Intake by Income",
    caption = "Source: Author's calculations using WWEIA 2021–2023.\nNote: Calculations use survey weights.",
    x = "",
    fill = ""
  ) +
  
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(hjust = 0, size = 10, margin = margin(t = 10))
  )
ggsave("output/EDA_violing_sugar_incomegm.png", plot = ginc2, width = 8, height = 6, dpi = 300)


outliers <- food %>%
  group_by(income_pov_cat) %>%
  mutate(
    Q1 = quantile(sugar, 0.25, na.rm = TRUE),
    Q3 = quantile(sugar, 0.75, na.rm = TRUE),
    IQR = Q3 - Q1
  ) %>%
  filter(sugar < Q1 - 1.5 * IQR | sugar > Q3 + 1.5 * IQR)


ggplot(food, aes(x = income_pov_cat, y = sugar, fill = income_pov_cat)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  geom_point(
    data = outliers,
    aes(x = income_pov_cat, y = sugar),
    color = "black",
    size = 1.5,
    alpha = 0.7
  ) + xlab(NULL) +
  scale_y_continuous(
    name = "Sugar Intake (g)",
    expand = expansion(mult = c(0, 0.05))
  ) +
  stat_summary(fun = median, geom = "point", size = 2, color = "black") +
  stat_summary(
    fun = median, geom = "text",
    aes(label = sprintf("%.2f", after_stat(y))),
    vjust = -0.8, size = 3, color = "black"
  ) +
  
  scale_fill_manual(values = my_colors) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")

########################################################################
############ WORDCLOUD
##### Read dataset
food <- read_parquet("proc_data/demo_foods.parquet")

food <- food %>%
  mutate(
    DRXFCSD_clean = str_to_sentence(DRXFCSD)   # Proper case
  )

####Cloud ALL FOOD ITEMS
text_data <- food$DRXFCSD_clean
weights    <- food$WTINT2YR
# Remove NAs
text_data <- text_data[!is.na(text_data)]

corpus <- Corpus(VectorSource(text_data))

# Clean the text
corpus <- corpus %>%
  tm_map(content_transformer(tolower)) %>%
  tm_map(removePunctuation) %>%
  tm_map(removeNumbers) %>%
  tm_map(removeWords, stopwords("english")) %>%
  tm_map(removeWords, c("human","tap", "use", "eaten", "restaurant", "home", "nfs", "water", "raw","bottled","plain")) %>%
  tm_map(stripWhitespace)

tdm <- TermDocumentMatrix(corpus)
m <- as.matrix(tdm)
m_weighted <- sweep(m, 2, weights, `*`)
word_freq <- sort(rowSums(m_weighted), decreasing = TRUE)

# Plot ALL ITEMS
png("output/weighted_food_wordcloud.png",
    width = 1200, height = 1000, res = 150)
par(mar = c(5, 4, 6, 2))

set.seed(123)
wordcloud(
  words  = names(word_freq),
  freq   = word_freq,
  min.freq = 1,
  max.words = 200,
  random.order = FALSE,
  colors = brewer.pal(8, "Dark2")
)
title(
  main = "Weighted Frequency of Food Items \n Consumed by U.S. Adults (≥20 Years), 2021–2023",
  cex.main = 1.6,
  font.main = 2,
  line = 2
)
mtext(
  "Note: Frequencies are weighted using NHANES dietary sample weights.",
  side = 1, line = 4, cex = 0.9
)
dev.off()

rm(corpus, m, m_weighted, tdm)
rm(text_data, weights, word_freq)



my_colors <- c("<100"    = "#7AEBD1",
               "100-200"      = "#27B291",
               "200-300"      = "#12705A",
               "300-400"      = "#124E70",
               "400-500"      = "#277EB0",
               "500+" = "#6FC2F2",
               "NA" = "gray")

# ---- Prepare data: weighted shares only ----
df_plot <- food %>%
  group_by(income_pov_cat) %>%
  summarise(
    weighted_n = sum(weight, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prop = weighted_n / sum(weighted_n),
    share_label = percent(prop, accuracy = 0.1)
  )

# ---- Plot: share of people as bars ----
ggplot(df_plot, aes(x = income_pov_cat, y = prop, fill = income_pov_cat)) +
  geom_col() +
  geom_text(aes(label = share_label), 
            vjust = -0.7, size = 4) +
  scale_fill_manual(values = my_colors) +
  scale_y_continuous(
    name = "Percentage of people in each category",
    labels = percent_format(),
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    title = "Share of People by Income Category",
    caption = "Source: Author's calculations using WWEIA 2021–2023.\nNote: Calculations use survey weights.",
    x = "",
    fill = ""
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.caption = element_text(hjust = 0, size = 10, 
                                margin = margin(t = 10))
  )


##### Distribution of Log of Sugar
## Weighted mean and sd for log_sugar
m_sugar  <- with(food, weighted.mean(sugar, weight, na.rm = TRUE))
sd_sugar <- with(food, {
  mu <- weighted.mean(sugar, weight, na.rm = TRUE)
  sqrt(weighted.mean((sugar - mu)^2, weight, na.rm = TRUE))
})

ggplot(food, aes(x = sugar)) +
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
  ) + scale_x_continuous(
    breaks = scales::pretty_breaks(n = 10)
  ) +
  labs(
    subtitle = "Histogram with density curve and normal distribution overlay",
    x        = "Sugar intake (g)",
    y        = "Density",
    caption  = "Note: Orange red dashed line represents the weighted normal distribution.\nCalculations using survey weights."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.caption   = element_text(hjust = 0),
    legend.position = "bottom",
    strip.text      = element_text(face = "bold")
  )
