# LexTale-Esp: Psychometric Evaluation in Heritage Spanish Speakers

This repository contains the data processing and analysis scripts for a psychometric evaluation of the Spanish LexTALE (Lextale-Esp), a widely used measure of Spanish language proficiency, in a sample of heritage Spanish speakers.

## Project Overview

This project applies Item Response Theory (IRT/Rasch) and Signal Detection Theory (SDT) to evaluate the measurement quality of the Lextale-Esp at the item level. Analyses identify underperforming items and provide evidence-based recommendations for improving the instrument's accuracy for heritage language speaker populations.

This work is associated with the following manuscript currently under review:

> Rodas De León, N. E., Casper, R., Aguirre-Muñoz, Z. A., Bortfeld, H., Backer, K., & Liu, R. Psychometric evaluation of the Lextale-Esp in heritage Spanish speakers.

## Workflow

Scripts should be run in the following order:

| Step | File | Language | Description |
|------|------|----------|-------------|
| 1 | `SLex_ItemAnalysis_DataCleaningStage1.ipynb` | Python | Ingests and cleans raw Lextale-Esp response data from two source CSV files; renames columns and merges into a single dataset (n=107) |
| 2 | `SLex_BLP_DataCleaningStage2.ipynb` | Python | Stage 2 cleaning of Bilingual Language Profile data |
| 3 | `SLex_Demographics.ipynb` | Python | Computes descriptive statistics for participant demographics and language background variables |
| 4 | `Lextale_Esp_Rescoring.ipynb` | Python | Recodes item responses from 1/2 to 0/1 accuracy scores using an answer key; includes validation checks |
| 5 | `SDT_LexTALE_Esp.R` | R | Signal Detection Theory analysis of item-level discrimination |
| 6 | `ParticipantDescriptives.R` | R | Participant descriptive statistics in R |

> **Note:** File paths in the Python notebooks are set to a local directory. Update the `path` variable at the top of each notebook to point to your local data directory before running.

## Requirements

**Python:** pandas, numpy

**R:** jmv, mirt, lattice, tidyverse, ggplot2

## Data Availability

Raw participant data are not included in this repository. Scripts are provided for transparency and reproducibility of the analytical workflow.

## Author

Nancy Rodas De Leon — [nancye.rodas@gmail.com](mailto:nancye.rodas@gmail.com)
