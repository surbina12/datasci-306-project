library(tidyverse); library(scales); library(ggridges); library(usmap); library(ggrepel)
source("data_cleaning.R")   # loads your cleaned data frames

bls_caption <- "Source: U.S. Bureau of Labor Statistics"

ls()                          # what are your data frames called?
names(qcew_clean)
unique(qcew_clean$industry)   # exact industry spellings
names(oews_national)          # or whatever yours is called
names(oews_msa)
