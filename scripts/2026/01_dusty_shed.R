
# INTRO -------------------------------------------------------------------

# Title:  01 Dusty Shed
# Author: Ross Young
# Link:   https://adventofcode.com/2026/day/1



# SETUP -------------------------------------------------------------------

# load packages
library(tidyverse)
library(data.table)

# set working directory to the repo root (data paths are relative to it)
setwd("/home/user/workspace/adventofcode")

# choose input: TRUE = example from the puzzle instructions, FALSE = real puzzle input
use_test <- FALSE

# load data
puzzle <- read_lines(file = paste0("data/202601", ifelse(use_test, "_test", ""), ".txt"))



# DATA PREP ---------------------------------------------------------------

dt <- data.table(id = as.numeric(puzzle))



# PART ONE ----------------------------------------------------------------

dt[, .N, by = id][order(-N)][1:3, prod(id)]
# 59343240


# PART TWO  ---------------------------------------------------------------

dt[, .N, by = id][order(N)][1:3, prod(id)]
# 305154080
