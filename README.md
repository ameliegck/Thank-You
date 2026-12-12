# Thank You: Who Gets Acknowledged in Economics?

This repository contains the code for my project on acknowledgements in economics research. Using the acknowledgement footnotes of articles in the top-5 and other leading economics journals published 2015–2025, I identify who is thanked, link these people to their RePEc profiles and editorial roles, and study how being thanked by prominent economists relates to an article's citations and predicted quality.

## Pipeline

Run the scripts in the order of their numbers.

**1. Collect** (`code/1_collect/`)

| Script | What it does |
|---|---|
| `01_scrape_repec.ipynb` | Scrapes the monthly RePEc author rankings (top 5% and top 6–10%) |
| `02_clean_webofscience.R` | Combines the Web of Science exports into one article table and prepares the acknowledgement texts |
| `03_extract_people_text_wos.ipynb` | Extracts the names of the people thanked in each acknowledgement with a language model (OpenAI API) |
| `04_editors.R` | Builds a panel of the editors of the top-5 journals from hand-collected lists |

**2. Build** (`code/2_build/`)

| Script | What it does |
|---|---|
| `05_gen_datasets.R` | Matches the names to RePEc profiles and builds the data sets at paper, person and author level |
| `06_classify_fields.ipynb` | Classifies each article into a field from its title, abstract and keywords (sentence embeddings) |
| `07_merge_fields.R` | Adds the field to the paper-level data |

**3. Analyse** (`code/3_analysis/`)

| Script | What it does |
|---|---|
| `08_predict_citations.ipynb` | Predicts citations from the text of title and abstract (ridge regression on tf-idf features) as a measure of paper quality |
| `09_descriptives.R` | Descriptive statistics and figures |
| `10_regressions.R` | Regressions of citations and predicted quality on acknowledgements |

`code/exploratory/` holds an earlier version of the field classification, trained on CESifo working papers. It is not part of the pipeline.

## Data

The data are not included. Web of Science data are licensed; RePEc rankings are public; the editor lists were collected by hand from the journals' websites.

## Setup

1. Put the data in one folder with the subfolders `data/` and `output/`.
2. In the main folder of this repository, create two small files (both are ignored by git):
   - `config_local.R` with `path_project <- "<that folder>/"`
   - `config_local.py` with `PATH_PROJECT = r"<that folder>"`
3. For `03_extract_people_text_wos.ipynb`, set your OpenAI API key as the environment variable `OPENAI_API_KEY`.
4. Run the R scripts from the main folder of the repository (open `thank-you.Rproj` in RStudio) and the notebooks from their own folder.

## Software

- **R**: data.table, fixest, ggplot2, stringdist, stringi, stringr, igraph, fuzzyjoin, readxl, openxlsx (installed automatically through `pacman`)
- **Python**: see `requirements.txt` (`pip install -r requirements.txt`)
