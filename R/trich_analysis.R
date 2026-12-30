# ============================================================
# Project: TrichScope
# Title: Comparative Genomic Exploration of Trichinella Taxa
# Author: Grace Enike
# ============================================================

# Clear existing objects from the R environment.

rm(list = ls())

## Packages and environment setup-------

# Load packages required for data manipulation, visualisation, biological sequence analysis, phylogenetic analysis, and file management.

library(tidyverse)
conflicted::conflicts_prefer(dplyr::filter())
library(viridis)
library(Biostrings)
library(ape)
library(fs)


## Loading and organising the datasets ----

# Retrieve the CSV files from the data directory and store their file paths.
trich_list <- list.files(path = "data/", pattern = "\\.csv$", full.names = TRUE)

# Import all 12 datasets into a single list.
trich_data <- lapply(trich_list, read_csv)

# Import the metadata file containing assembly accessions and genotype information.
trich_metadata <- read_csv("2026-10-19_trich_genotypes.csv")

## Naming datasets using genotype identifiers ----

# Define a function to assign genotype identifiers to datasets by matching their assembly accessions with the corresponding entries in the metadata.

name_datasets <- function(data, files, metadata) {
  
# Extract assembly accession numbers from the dataset filenames.
  
  accession <- basename(files)
  accession <- sub("\\.csv$", "", accession)

# Match the extracted accessions with the metadata to retrieve genotype names.
  
  genotype_names <- metadata$Genotype[
    match(accession, metadata$Assembly_Accession)
  ]
  
# Assign the genotype identifiers as names of the individual list elements.
names(data) <- genotype_names

# Return the organised list of datasets.
return(data)
}

## Apply the naming function ----

# Create a named list of datasets (T1–T12) for easier identification and access.

trich_dataset <- name_datasets(
  data = trich_data,
  files = trich_list,
  metadata = trich_metadata
)

# Verify the genotype identifiers assigned to the dataset list.

names(trich_dataset)

## Exploring the datasets ---

# Define a function to examine dataset dimensions, summary statistics, and the frequency distribution of repeat classification categories.

data_summary <- function(dataset) {
  print(dim(dataset))
  print(summary(dataset))
  print(sort(table(dataset$matching_class), decreasing = TRUE))
}

# Iterate through all genotype datasets to generate exploratory summaries using the defined function.

for (i in names(trich_dataset)) {
  print(i)
  data_summary(trich_dataset[[i]])
}


