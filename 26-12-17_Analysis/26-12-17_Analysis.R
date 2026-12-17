# Set directory
setwd("Z:/dbGaP/MCI")

# Define paths for directory and file in variables
data_dir <- "Z:/dbGaP/MCI"
my_file <- file.path(data_dir, "COG_IGM_integrated_20261028_221954.xlsx")

# See files in your directory
list.files()

# Download and load the library to read an excel file
install.packages("readxl")
library(readxl)

# Read the first sheet of the excel file
STS <- read_excel(my_file, sheet = "COG IGM Integrated - STS")

# Look at the names of the columns in that sheet
names(STS)

# Find the columns you want - Germline Gene and Known Genetic Syndromes
# Look at how these two columns are coded
table(STS$`Germline Gene`, useNA = "ifany")
table(STS$`Known Genetic Syndromes`, useNA = "ifany")

# Install and load dplyr to create a table
install.packages("dplyr")
library(dplyr)

# Isolate only people with a germline gene value
germline <- STS %>%
  filter(!is.na(`Germline Gene`)) %>%
  mutate(known_syndrome = !is.na(`Known Genetic Syndromes`))

# Make one row per gene
gene_table <- germline %>%
  group_by(`Germline Gene`) %>%
  summarise(
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n_germline))

# Overall total row
total_row <- germline %>%
  summarise(
    `Germline Gene` = "Total",
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1)
  )

# Create final table
final_table <- bind_rows(gene_table, total_row)

# Print the table
print(final_table, n = Inf)  

# Save into an excel file
install.packages("writexl")
library(writexl)

write_xlsx(final_table, file.path(data_dir, "STS_germline_syndrome_table.xlsx"))









# Complete this process for the other 4 cancer types
# Read the first sheet of the excel file
RARE <- read_excel(my_file, sheet = "COG IGM Integrated - RARE")

# Install and load dplyr to create a table
library(dplyr)

# Isolate only people with a germline gene value
germline_RARE <- RARE %>%
  filter(!is.na(`Germline Gene`)) %>%
  mutate(known_syndrome = !is.na(`Known Genetic Syndromes`))

# Make one row per gene
gene_table_RARE <- germline_RARE %>%
  group_by(`Germline Gene`) %>%
  summarise(
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n_germline))

# Overall total row
total_row_RARE <- germline_RARE %>%
  summarise(
    `Germline Gene` = "Total",
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1)
  )

# Create final table
final_table_RARE <- bind_rows(gene_table_RARE, total_row_RARE)

# Print the table
print(final_table_RARE, n = Inf)  

# Save into an excel file
write_xlsx(final_table_RARE, file.path(data_dir, "RARE_germline_syndrome_table.xlsx"))









# Read the first sheet of the excel file - NBL
NBL <- read_excel(my_file, sheet = "COG IGM Integrated - NBL")

# Install and load dplyr to create a table
library(dplyr)

# Isolate only people with a germline gene value
germline_NBL <- NBL %>%
  filter(!is.na(`Germline Gene`)) %>%
  mutate(known_syndrome = !is.na(`Known Genetic Syndromes`))

# Make one row per gene
gene_table_NBL <- germline_NBL %>%
  group_by(`Germline Gene`) %>%
  summarise(
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n_germline))

# Overall total row
total_row_NBL <- germline_NBL %>%
  summarise(
    `Germline Gene` = "Total",
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1)
  )

# Create final table
final_table_NBL <- bind_rows(gene_table_NBL, total_row_NBL)

# Print the table
print(final_table_NBL, n = Inf)  

# Save into an excel file
write_xlsx(final_table_NBL, file.path(data_dir, "NBL_germline_syndrome_table.xlsx"))










# Read the first sheet of the excel file - CNS
CNS <- read_excel(my_file, sheet = "COG IGM Integrated - CNS")

# Install and load dplyr to create a table
library(dplyr)

# Isolate only people with a germline gene value
germline_CNS <- CNS %>%
  filter(!is.na(`Germline Gene`)) %>%
  mutate(known_syndrome = !is.na(`Known Genetic Syndromes`))

# Make one row per gene
gene_table_CNS <- germline_CNS %>%
  group_by(`Germline Gene`) %>%
  summarise(
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n_germline))

# Overall total row
total_row_CNS <- germline_CNS %>%
  summarise(
    `Germline Gene` = "Total",
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1)
  )

# Create final table
final_table_CNS <- bind_rows(gene_table_CNS, total_row_CNS)

# Print the table
print(final_table_CNS, n = Inf)  

# Save into an excel file
write_xlsx(final_table_CNS, file.path(data_dir, "CNS_germline_syndrome_table.xlsx"))












# Read the first sheet of the excel file - Other
Other <- read_excel(my_file, sheet = "COG IGM Integrated - Other")

# Install and load dplyr to create a table
library(dplyr)

# Isolate only people with a germline gene value
germline_Other <- Other %>%
  filter(!is.na(`Germline Gene`)) %>%
  mutate(known_syndrome = !is.na(`Known Genetic Syndromes`))

# Make one row per gene
gene_table_Other <- germline_Other %>%
  group_by(`Germline Gene`) %>%
  summarise(
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n_germline))

# Overall total row
total_row_Other <- germline_Other %>%
  summarise(
    `Germline Gene` = "Total",
    n_germline = n(),
    n_known    = sum(known_syndrome),
    pct_known  = round(100 * n_known / n_germline, 1)
  )

# Create final table
final_table_Other <- bind_rows(gene_table_Other, total_row_Other)

# Print the table
print(final_table_Other, n = Inf)  

# Save into an excel file
write_xlsx(final_table_Other, file.path(data_dir, "Other_germline_syndrome_table.xlsx"))