library(tidyverse)  # data wrangling + ggplot
library(haven)      # read SPSS/Stata/SAS files
library(psych)      # descriptives, reliability, factor analysis
library(janitor)    # clean column names
library(survey)

dat <- read_csv("clean_data/atp_w144_clean.csv")

summary(dat$avg_uniqueness)

cor(dat$avg_uniqueness, dat$avg_perceived_accuracy, use = "complete.obs")
cor(dat[, c("avg_uniqueness", "avg_perceived_accuracy", "internet_freq")], use = "complete.obs")

t.test(avg_uniqueness ~ identification, data = dat)

t.test(avg_perceived_accuracy ~ identification, data = dat)

