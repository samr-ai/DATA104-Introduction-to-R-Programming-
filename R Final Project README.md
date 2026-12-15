 BBC News Analytics Using R

 Project Overview
This project analyses BBC News articles using R programming and Natural Language Processing (NLP). It uses text mining, Latent Dirichlet Allocation (LDA) and Named Entity Recognition (NER) to identify hidden topics, frequently used words and important entities in news articles.

Objectives
- Clean and preprocess BBC News articles.
- Analyse word frequencies and generate visualisations.
- Identify five major topics using LDA.
- Extract people, organisations, locations and other entities using spaCy.
- Analyse patterns across different news categories.

Dataset
The dataset contains 2,225 BBC News articles across five categories: Business, Entertainment, Politics, Sport and Tech. After removing 101 duplicate articles, 2,124 articles were retained for analysis.

Tools & Technologies
- R and RStudio
- NLP and Text Mining
- LDA Topic Modelling
- spaCy for Named Entity Recognition
- ggplot2 and other R packages for visualisation

Methodology
1. Data Import and Cleaning
2. Exploratory Data Analysis
3. Text Preprocessing
4. Document-Term Matrix Creation
5. Word Frequency Analysis
6. LDA Topic Modelling
7. Named Entity Recognition
8. Results Visualisation and Interpretation

Key Findings:
LDA identified five major themes: Technology, Sports, Business, Politics and Entertainment. NER was performed on a sample of 125 articles, extracting entities such as people, organisations, locations and dates.

Limitations:
NER was performed on a sample of 125 articles rather than the complete dataset. Topic labels were interpreted based on the most frequent words in each topic.

Author
**Samridhi Dhingra**  
BBC News Analytics Using R
