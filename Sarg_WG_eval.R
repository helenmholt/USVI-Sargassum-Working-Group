#10/14/2025
#USVI Sarg Working Group Evaluation

#load libraries 
library(tidyverse)

#import data
sarg_WG_data <- read_csv("./data/USVI_WG_Evaluation.csv")

#eval number of ppl attending 
ppl_diverse <- 
