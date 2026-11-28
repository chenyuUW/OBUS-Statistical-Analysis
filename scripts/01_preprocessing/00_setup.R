# 0. Packages
library(readr)
library(dplyr)
library(ggplot2)
library(maps)
library(usmap)
library(sf)
library(rnaturalearth)
library(patchwork)
library(tidyr)
library(stringr)
library(purrr)

# Import raw data
raw_data <- read_csv("raw_data.csv")

