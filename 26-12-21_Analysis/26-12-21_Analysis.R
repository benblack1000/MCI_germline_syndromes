## Looking at % of ppl that have cells in columns P, Q, R if have cell in column S
# Download packages
library(readxl)
library(dplyr)

# Define paths for directory and file in variables
data_dir <- "Z:/dbGaP/MCI"
my_file  <- file.path(data_dir, "COG_IGM_integrated_20261028_221954.xlsx")

# Define variables
fu_col <- "Follow-Up APEC14B1 Reporting Period"
vars   <- c("First Degree Relative(s) with Cancer",
            "Known Structural Defects",
            "Known Genetic Syndromes")

# Specify the sheet
dat <- read_excel(my_file, sheet = "COG IGM Integrated - STS", col_types = "text")
names(dat) <- trimws(names(dat))

# Keep rows with a follow-up reporting period
fu <- dat %>% filter(!is.na(.data[[fu_col]]), trimws(.data[[fu_col]]) != "")
cat("Total rows:", nrow(dat), "\nRows with follow-up:", nrow(fu), "\n")

# CHECK THIS: see how each variable is coded
for (v in c(fu_col, vars)) {
  cat("\n---", v, "---\n")
  print(table(fu[[v]], useNA = "ifany"))
}

# Calculate % of ppl with P, Q, or R cells
results <- bind_rows(lapply(vars, function(v) {
  x     <- trimws(fu[[v]])
  has_v <- !is.na(x) & x != ""
  data.frame(
    variable   = v,
    n_followup = nrow(fu),
    n_with     = sum(has_v),
    percent    = round(100 * sum(has_v) / nrow(fu), 1)
  )
}))

# Print and save to excel
print(results, row.names = FALSE)
write.csv(results, file.path(data_dir, "followup_percentages.csv"), row.names = FALSE)











## Last one was not the right method to identify if ppl without column S have columns P, Q, or R
## Looking at % of ppl that have cells in columns P, Q, R if have no data in cell of column S
# Download packages
library(readxl)
library(dplyr)

# Define paths for directory and file in variables
data_dir <- "Z:/dbGaP/MCI"
my_file  <- file.path(data_dir, "COG_IGM_integrated_20261028_221954.xlsx")

# Define variables
fu_col <- "Follow-Up APEC14B1 Reporting Period"
vars   <- c("First Degree Relative(s) with Cancer",
            "Known Structural Defects",
            "Known Genetic Syndromes")

# Specify the sheet
dat <- read_excel(my_file, sheet = "COG IGM Integrated - STS", col_types = "text")
# Helper: TRUE if a cell has something in it (not NA and not just spaces)
filled <- function(x) !is.na(x) & trimws(x) != ""

# Keep only rows where the follow-up column is blank
no_fu <- dat %>% filter(!filled(.data[[fu_col]]))

# From those, keep rows with something in column Q, R, or S
hits <- no_fu %>% filter(if_any(all_of(vars), filled))

# Print how many rows have no follow-up
cat("Rows without follow-up:", nrow(no_fu), "\n")

# Print how many of those have at least one of the three variables
cat("Of those, rows with something in Q, R, or S:", nrow(hits), "\n")

# Summary table: count and percentage for each variable
data.frame(
  # Name of each variable
  variable = vars,
  # Number of rows without follow-up that have an entry
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  # Percentage of rows without follow-up that have an entry
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  # Don't label the rows
  row.names = NULL
)

# Open the matching rows to inspect them
View(hits)

# Install once if you don't have it: install.packages("writexl")
library(writexl)

# Save the summary table as an object so it can be exported
summary_tbl <- data.frame(
  variable = vars,
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  row.names = NULL
)

# Write both tables to one Excel file, one sheet each
write_xlsx(
  list("Percentages"      = summary_tbl,  # sheet 1
       "Individuals_no_FU" = hits),       # sheet 2
  path = file.path(data_dir, "no_followup_results.xlsx")
)












## Looking at % of ppl that have cells in columns P, Q, R if have no data in cell of column S
## Do the same for RARE

# Specify the sheet
dat <- read_excel(my_file, sheet = "COG IGM Integrated - RARE", col_types = "text")
names(dat) <- trimws(names(dat))
# Helper: TRUE if a cell has something in it (not NA and not just spaces)
filled <- function(x) !is.na(x) & trimws(x) != ""

# Keep only rows where the follow-up column is blank
no_fu <- dat %>% filter(!filled(.data[[fu_col]]))

# From those, keep rows with something in column Q, R, or S
hits <- no_fu %>% filter(if_any(all_of(vars), filled))

# Print how many rows have no follow-up
cat("Rows without follow-up:", nrow(no_fu), "\n")

# Print how many of those have at least one of the three variables
cat("Of those, rows with something in Q, R, or S:", nrow(hits), "\n")

# Summary table: count and percentage for each variable
data.frame(
  # Name of each variable
  variable = vars,
  # Number of rows without follow-up that have an entry
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  # Percentage of rows without follow-up that have an entry
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  # Don't label the rows
  row.names = NULL
)

# Open the matching rows to inspect them
View(hits)

# Save the summary table as an object so it can be exported
summary_tbl <- data.frame(
  variable = vars,
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  row.names = NULL
)

# Write both tables to one Excel file, one sheet each
write_xlsx(
  list("Percentages"      = summary_tbl,  # sheet 1
       "Individuals_no_FU" = hits),       # sheet 2
  path = file.path(data_dir, "no_followup_results-RARE.xlsx")
)











## Do the same for NBL

# Specify the sheet
dat <- read_excel(my_file, sheet = "COG IGM Integrated - NBL", col_types = "text")
names(dat) <- trimws(names(dat))
# Helper: TRUE if a cell has something in it (not NA and not just spaces)
filled <- function(x) !is.na(x) & trimws(x) != ""

# Keep only rows where the follow-up column is blank
no_fu <- dat %>% filter(!filled(.data[[fu_col]]))

# From those, keep rows with something in column Q, R, or S
hits <- no_fu %>% filter(if_any(all_of(vars), filled))

# Print how many rows have no follow-up
cat("Rows without follow-up:", nrow(no_fu), "\n")

# Print how many of those have at least one of the three variables
cat("Of those, rows with something in Q, R, or S:", nrow(hits), "\n")

# Summary table: count and percentage for each variable
data.frame(
  # Name of each variable
  variable = vars,
  # Number of rows without follow-up that have an entry
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  # Percentage of rows without follow-up that have an entry
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  # Don't label the rows
  row.names = NULL
)

# Open the matching rows to inspect them
View(hits)

# Save the summary table as an object so it can be exported
summary_tbl <- data.frame(
  variable = vars,
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  row.names = NULL
)

# Write both tables to one Excel file, one sheet each
write_xlsx(
  list("Percentages"      = summary_tbl,  # sheet 1
       "Individuals_no_FU" = hits),       # sheet 2
  path = file.path(data_dir, "no_followup_results-NBL.xlsx")
)








## Do the same for CNS

# Specify the sheet
dat <- read_excel(my_file, sheet = "COG IGM Integrated - CNS", col_types = "text")
names(dat) <- trimws(names(dat))
# Helper: TRUE if a cell has something in it (not NA and not just spaces)
filled <- function(x) !is.na(x) & trimws(x) != ""

# Keep only rows where the follow-up column is blank
no_fu <- dat %>% filter(!filled(.data[[fu_col]]))

# From those, keep rows with something in column Q, R, or S
hits <- no_fu %>% filter(if_any(all_of(vars), filled))

# Print how many rows have no follow-up
cat("Rows without follow-up:", nrow(no_fu), "\n")

# Print how many of those have at least one of the three variables
cat("Of those, rows with something in Q, R, or S:", nrow(hits), "\n")

# Summary table: count and percentage for each variable
data.frame(
  # Name of each variable
  variable = vars,
  # Number of rows without follow-up that have an entry
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  # Percentage of rows without follow-up that have an entry
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  # Don't label the rows
  row.names = NULL
)

# Open the matching rows to inspect them
View(hits)

# Save the summary table as an object so it can be exported
summary_tbl <- data.frame(
  variable = vars,
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  row.names = NULL
)

# Write both tables to one Excel file, one sheet each
write_xlsx(
  list("Percentages"      = summary_tbl,  # sheet 1
       "Individuals_no_FU" = hits),       # sheet 2
  path = file.path(data_dir, "no_followup_results-CNS.xlsx")
)










## Do the same for Other

# Specify the sheet
dat <- read_excel(my_file, sheet = "COG IGM Integrated - Other", col_types = "text")
names(dat) <- trimws(names(dat))
# Helper: TRUE if a cell has something in it (not NA and not just spaces)
filled <- function(x) !is.na(x) & trimws(x) != ""

# Keep only rows where the follow-up column is blank
no_fu <- dat %>% filter(!filled(.data[[fu_col]]))

# From those, keep rows with something in column Q, R, or S
hits <- no_fu %>% filter(if_any(all_of(vars), filled))

# Print how many rows have no follow-up
cat("Rows without follow-up:", nrow(no_fu), "\n")

# Print how many of those have at least one of the three variables
cat("Of those, rows with something in Q, R, or S:", nrow(hits), "\n")

# Summary table: count and percentage for each variable
data.frame(
  # Name of each variable
  variable = vars,
  # Number of rows without follow-up that have an entry
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  # Percentage of rows without follow-up that have an entry
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  # Don't label the rows
  row.names = NULL
)

# Open the matching rows to inspect them
View(hits)

# Save the summary table as an object so it can be exported
summary_tbl <- data.frame(
  variable = vars,
  n_with   = sapply(vars, function(v) sum(filled(no_fu[[v]]))),
  percent  = sapply(vars, function(v) round(100 * mean(filled(no_fu[[v]])), 1)),
  row.names = NULL
)

# Write both tables to one Excel file, one sheet each
write_xlsx(
  list("Percentages"      = summary_tbl,  # sheet 1
       "Individuals_no_FU" = hits),       # sheet 2
  path = file.path(data_dir, "no_followup_results-Other.xlsx")
)











## To calculate the total # of participants in each cancers
library(readxl)

# The sheets to count
sheets <- c("COG IGM Integrated - STS",
            "COG IGM Integrated - RARE",
            "COG IGM Integrated - NBL",
            "COG IGM Integrated - CNS",
            "COG IGM Integrated - Other")

# Count the rows (participants) in each sheet
counts <- data.frame(
  sheet = sheets,
  n_participants = sapply(sheets, function(s)
    nrow(read_excel(my_file, sheet = s, col_types = "text"))),
  row.names = NULL
)

print(counts, row.names = FALSE)

# Save the counts to an Excel file in the same folder
write_xlsx(
  list("Participant_counts" = counts),
  path = file.path(data_dir, "participant_counts.xlsx")
)









# To calculate the total # of participants with follow-up
# Count total participants and those with follow-up data in each sheet
counts <- do.call(rbind, lapply(sheets, function(s) {
  d <- read_excel(my_file, sheet = s, col_types = "text")
  names(d) <- trimws(names(d))       # remove stray spaces in column names
  x <- d[[fu_col]]                   # follow-up column
  
  data.frame(
    sheet           = s,
    n_participants  = nrow(d),
    n_with_followup = sum(!is.na(x) & trimws(x) != "")  # non-blank cells
  )
}))

print(counts, row.names = FALSE)

# Save to Excel (replaces the earlier participant_counts.xlsx)
write_xlsx(
  list("Participant_counts" = counts),
  path = file.path(data_dir, "participant_counts.xlsx")
)










# Count and % of those with germline finding out of participants with FU data
gene_col <- "Germline Gene"

# For each sheet: among those with follow-up, how many have a germline gene?
germline <- do.call(rbind, lapply(sheets, function(s) {
  d <- read_excel(my_file, sheet = s, col_types = "text")
  names(d) <- trimws(names(d))
  
  # TRUE if the cell has something in it
  has_fu   <- !is.na(d[[fu_col]])   & trimws(d[[fu_col]]) != ""
  has_gene <- !is.na(d[[gene_col]]) & trimws(d[[gene_col]]) != ""
  
  data.frame(
    sheet            = s,
    n_with_followup  = sum(has_fu),
    n_germline_gene  = sum(has_fu & has_gene),
    percent          = round(100 * sum(has_fu & has_gene) / sum(has_fu), 1)
  )
}))

print(germline, row.names = FALSE)

# Save to Excel
write_xlsx(
  list("Germline_Gene" = germline),
  path = file.path(data_dir, "germline_gene_counts.xlsx")
)









# To look at the # of participants with a known syndrome among those with FU and germline mutation
syn_col <- "Known Genetic Syndromes"

# Helper: TRUE if a cell has something in it
filled <- function(x) !is.na(x) & trimws(x) != ""

syndromes <- do.call(rbind, lapply(sheets, function(s) {
  d <- read_excel(my_file, sheet = s, col_types = "text")
  names(d) <- trimws(names(d))
  
  # Participants with follow-up AND a germline gene
  group <- filled(d[[fu_col]]) & filled(d[[gene_col]])
  
  # Of those, who also has a known genetic syndrome?
  has_syn <- group & filled(d[[syn_col]])
  
  data.frame(
    sheet           = s,
    n_fu_germline   = sum(group),     # denominator
    n_with_syndrome = sum(has_syn),   # numerator
    percent         = round(100 * sum(has_syn) / sum(group), 1)
  )
}))

print(syndromes, row.names = FALSE)

# Save to Excel
write_xlsx(
  list("Genetic_Syndromes" = syndromes),
  path = file.path(data_dir, "germline_syndrome_counts.xlsx")
)









## For those with follow-up, how many have a genetic syndrome but no germline mutation
library(readxl)
library(writexl)

answer <- do.call(rbind, lapply(sheets, function(s) {
  d <- read_excel(my_file, sheet = s, col_types = "text")
  names(d) <- trimws(names(d))
  
  # Those with follow-up data
  has_fu <- filled(d[[fu_col]])
  
  # Of those: genetic syndrome but no germline gene
  target <- has_fu & filled(d[[syn_col]]) & !filled(d[[gene_col]])
  
  data.frame(
    sheet      = s,
    n_followup = sum(has_fu),                              # denominator
    count      = sum(target),                              # how many
    percent    = round(100 * sum(target) / sum(has_fu), 1) # what %
  )
}))

print(answer, row.names = FALSE)

# Save to Excel
write_xlsx(
  list("Syndrome_no_germline" = answer),
  path = file.path(data_dir, "syndrome_no_germline_counts.xlsx")
)

#Save these participants for later review
library(readxl)
library(writexl)
library(dplyr)

# For each tab, keep only the matching participants
isolated <- lapply(sheets, function(s) {
  d <- read_excel(my_file, sheet = s, col_types = "text")
  names(d) <- trimws(names(d))
  
  d %>% filter(
    filled(.data[[fu_col]]),     # has follow-up
    filled(.data[[syn_col]]),    # has a genetic syndrome
    !filled(.data[[gene_col]])   # no germline gene recorded
  )
})

# Name the sheets STS, RARE, NBL, CNS, Other
names(isolated) <- sub("COG IGM Integrated - ", "", sheets)

# Check how many are on each sheet
print(sapply(isolated, nrow))

# Save all five sheets to one Excel file
write_xlsx(
  isolated,
  path = file.path(data_dir, "syndrome_no_germline_individuals.xlsx")
)