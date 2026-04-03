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

#### Open Demographics Data
demographics = read_xpt("raw_data/DEMO_L.xpt")
str(demographics)

## Exclude pregnant women and keep only people 20 or older
# First check their importance
demographics_summary <- demographics %>% 
  mutate(
    under20  = RIDAGEYR < 20,
    pregnant = RIDEXPRG == 1
  ) %>%
  summarise(
    n_total = n(),
    # counts
    n_under20  = sum(under20,  na.rm = TRUE),
    n_pregnant = sum(pregnant, na.rm = TRUE),
    # unweighted shares
    share_under20_unw  = n_under20  / n_total,
    share_pregnant_unw = n_pregnant / n_total,
    # weighted shares
    share_under20_wt =
      sum(WTINT2YR[under20],  na.rm = TRUE) / sum(WTINT2YR, na.rm = TRUE),
    share_pregnant_wt =
      sum(WTINT2YR[pregnant], na.rm = TRUE) / sum(WTINT2YR, na.rm = TRUE)
  )

demographics_summary
rm(demographics_summary)

# Drop
demographics <- demographics %>%
  filter(RIDAGEYR >= 20 | RIDEXPRG != 1) %>%
  select(-RIDEXPRG)

# Demographics ID to keep
demographics_id=demographics$SEQN

#### Open Food Dataset
day1_foods = read_xpt("raw_data/DR1IFF_L.xpt")
str(day1_foods)
# Keep only the variables we need
day1_foods=day1_foods[c("SEQN", "WTDRD1", "DR1DAY", "DR1DBIH", "DR1ILINE","DR1DRSTZ","DR1LANG","DR1CCMNM", "DR1CCMTX", "DR1_020", "DR1_030Z","DR1_040Z","DR1FS", "DR1IFDCD", "DR1IGRMS", "DR1IKCAL", "DR1IPROT", "DR1ICARB", "DR1ISUGR", "DR1IFIBE", "DR1ITFAT", "DR1ISODI")]

#### INNER JOIN WITH DEMOGRAPHICS, THIS IS A MANY TO ONE JOIN
demo_foods <- demographics %>% 
  inner_join(day1_foods, by = "SEQN")

#### Add food descriptions
food_desc = read_xpt("raw_data/drxfcd_L.xpt")

#Left join to bring descriptions
final_data <- demo_foods %>%
  left_join(
    food_desc,
    by = c("DR1IFDCD" = "DRXFDCD")
  )

#Perfect match
rm(day1_foods, food_desc, demographics, demo_foods)


## Filter out some variables I do not need
vars_to_drop <- c("SDDSRVYR", "RIDSTATR", "RIDAGEMN", "RIDRETH1", "RIDEXMON", "RIDEXAGM", "DMDHRGND", "DMDHRAGZ", "DMDHRMAZ", "DMDHSEDZ", "WTMEC2YR", "SDMVSTRA", "SDMVPSU", "WTDRD1", "DR1ILINE", "DR1DRSTZ", "DR1CCMNM", "DR1IGRMS", "DR1IKCAL", "DR1IPROT", "DR1ICARB", "DR1IFIBE", "DR1ITFAT", "DR1ISODI", "DR1_020", "DMDHREDZ")
final_data = final_data %>%
  select(-all_of(vars_to_drop))

###### Export final datafile
write_parquet(final_data, "proc_data/demo_foods.parquet")

#Clean-up
rm(list = ls())