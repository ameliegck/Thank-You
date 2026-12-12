rm(list = ls())

if(!require("pacman")) install.packages("pacman")
pacman::p_load(data.table)

source("config.R")   # paths (see README); run from the main folder of this repository

# Adds the field of each paper (classified in 06_classify_fields.ipynb from title,
# abstract and keywords) to the paper-level data built in 05_gen_datasets.R.
# Kept separate from 05 because 06 needs the output of 05.

load(file.path(path_data, "gen/dt_paper_level.RData"))
fields <- fread(paste0(path_data, "gen/papers_fields_classification.csv"))

n_papers <- uniqueN(dt_paper_level$paper_id)
if ("field" %in% names(dt_paper_level)) dt_paper_level[, field := NULL]   # re-run safe

dt_paper_level <- unique(merge(dt_paper_level, unique(fields[, c("paper_id", "field_label")]),
                               by = "paper_id", all.x = TRUE))
setnames(dt_paper_level, "field_label", "field")
stopifnot(uniqueN(dt_paper_level$paper_id) == n_papers)

print(dt_paper_level[, .(papers = uniqueN(paper_id)), by = field][order(-papers)])

save(dt_paper_level, file = file.path(path_data, "gen/dt_paper_level.RData"))
