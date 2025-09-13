# Setup -------------------------------------------------------------------

## Clear R environment
rm(list = ls())

## Set working directory
setwd("../Replication")


# Install packages --------------------------------------------------------

source("install_packages.R")

# Create data -------------------------------------------------------------

source("data/data_construction.R")

# Code to create Figure 2 in manuscript -----------------------------------

source("code_and_output/fig_2_code.R")

# Code for supplement -----------------------------------------------------

source("code_and_output/supplement_examples.R")
