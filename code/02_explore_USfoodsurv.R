## This script combines the food variables with the demographic variables
#  And creates the dataset we will use for the analysis
rm(list = ls())
#### Preliminary
# Libraries
library(dplyr)
library(stringr)
library(tm)
library(wordcloud)
#Libary to open xpt files
library(haven)
library(tidyverse)
library(ezids)
# To export final dataset as parquet for efficient output
library(arrow)

#Set Working Directory as the DataScienceProject folder
getwd()
setwd("..")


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

# -----------------------------
# Plot ONLY SNACKS ITEMS
# -----------------------------
snacks <- food %>%
  filter(DR1_030Z == 6 | DR1_030Z == 16  | DR1_030Z == 17 | DR1_030Z == 18 | DR1_030Z==9 | DR1_030Z==13 | DR1_030Z==15 )

####Cloud
text_data <- snacks$DRXFCSD_clean
weights    <- snacks$WTINT2YR
# Remove NAs
text_data <- text_data[!is.na(text_data)]

corpus <- Corpus(VectorSource(text_data))

# Clean the text
corpus <- corpus %>%
  tm_map(content_transformer(tolower)) %>%
  tm_map(removePunctuation) %>%
  tm_map(removeNumbers) %>%
  tm_map(removeWords, stopwords("english")) %>%
  tm_map(removeWords, c("human","tap", "use", "eaten", "restaurant", "home", "water", "plain", "raw", "bottled", "nfs")) %>%
  tm_map(stripWhitespace)

tdm <- TermDocumentMatrix(corpus)
m <- as.matrix(tdm)
m_weighted <- sweep(m, 2, weights, `*`)
word_freq <- sort(rowSums(m_weighted), decreasing = TRUE)

# Plot
png("output/weighted_snacks_wordcloud.png",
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
  main = "Weighted Frequency of Snack Items \n Consumed by U.S. Adults (≥20 Years), 2021–2023",
  cex.main = 1.6,
  font.main = 2,
  line = 2
)
mtext(
  "Note: Frequencies are weighted using NHANES dietary sample weights.\nSnacks Include: Snack, Extended consumption, Merienda, Entre comida, Botana, Bocadillo, and Tentempie",
  side = 1, line = 4, cex = 0.9
)
dev.off()

rm(corpus, m, m_weighted, tdm)
rm(text_data, weights, word_freq)
