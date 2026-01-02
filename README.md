# PoDS_Ass_Team31

## Project Overview
This repository contains the coursework for the **Principles of Data Science (PoDS)** module.
The project applies a complete data science workflow including data preprocessing, sentiment
and emotion analysis, visualization, and reproducibility using Git and GitLab.

---


## Repository Structure
PoDS_Ass_Team31/
│
├── 00_docs/     # Assignment description and documentation
├── 01_data/     # Raw and processed datasets
├── 02_code/     # Analysis scripts (R)
└── 03_report/   # Report, figures, and results


---


## Methods & Tools
- **Programming language:** R  
- **Version control:** Git & GitLab  
- **Main methods:**  
  - Sentiment analysis  
  - Emotion classification (lexicon-based and LLM-based)  
  - Frequency analysis and data visualization  

---

## R Scripts Overview
The `02_code/` directory contains the following R scripts:

- `231030_SK_Collect_Steam_Reviews.R`  
  Collects raw Steam review data.

- `DataCleaning.R`  
  Cleans and preprocesses the collected review data.

- `Game_Basic_Description.R`  
  Generates basic descriptive statistics of the dataset.

- `task5_1_sentiment_bing_manual.R`  
  Performs sentiment analysis using the Bing lexicon.

- `task5_part2_&_3_syuzhet&nrc.R`  
  Applies Syuzhet and NRC lexicon-based sentiment and emotion analysis.

- `251201_sentiment_deepseek.R`  
  Sentiment analysis using the DeepSeek LLM approach. 
  
- `task5_sentiment_Deepseek.R`  
  Initial DeepSeek-based sentiment analysis implementation. However the code was not work in local computer therefore we modify that
  in `task5_sentiment_Deepseek_modified.R` for limited amount of reviews!


- `task5_part4_sentiment_analysis_llm_nrc.R`  
  Compares LLM-based emotion analysis with NRC results.

### DeepSeek (Local Subset Analysis)
The following scripts run DeepSeek-based sentiment analysis locally on a subset of 1,000 reviews:

- `task5_sentiment_Deepseek_modified.R`  
  Modified DeepSeek sentiment analysis for improved results.

- `task5_part4_sentiment_analysis_llm_nrc_1000reviews.R`  
  Same comparison analysis restricted to a 1,000-review subset.

---

## Reproducibility
1. Clone the repository  
2. Open the project in R or RStudio  
3. Run the scripts in the `02_code/` directory  
4. Outputs and figures will be generated in `03_report/`  

---

## Team Members
- Amir Raoufi  
- Cecilia Roxanne Geier  
- Ghulam Yahya Shasamandi  
