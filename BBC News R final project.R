
############################################################
# PROJECT:
# BBC NEWS ANALYTICS USING R
# Text Mining, Topic Modelling, NER and Classification
#
# Dataset: BBC News Full Text Dataset
# Total original articles: 2225
# Categories: Business, Entertainment, Politics, Sport, Tech
############################################################


############################################################
# STEP 1: INSTALL AND LOAD REQUIRED PACKAGES
############################################################

# Install packages if they are not already installed

packages <- c(
  "tm",
  "topicmodels",
  "SnowballC",
  "dplyr",
  "tidyr",
  "ggplot2",
  "wordcloud",
  "RColorBrewer",
  "spacyr",
  "Matrix",
  "LiblineaR",
  "nnet",
  "e1071",
  "rpart",
  "slam"
)

installed <- rownames(installed.packages())


for (p in packages) {
  if (!(p %in% installed)) {
    install.packages(p)
  }
}

# Load libraries

library(tm)
library(topicmodels)
library(SnowballC)
library(dplyr)
library(tidyr)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)
library(spacyr)
library(Matrix)
library(LiblineaR)
library(nnet)
library(e1071)
library(rpart)
library(slam)

# Clear environment

rm(list = ls())

# Set random seed

set.seed(123)


############################################################
# STEP 2: IMPORT BBC NEWS DATASET
############################################################

# Select the downloaded BBC ZIP file

zip_path <- file.choose()

# Create extraction directory

extract_dir <- file.path(
  tempdir(),
  "BBC_News_Project"
)

dir.create(
  extract_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

# Extract ZIP file

unzip(
  zip_path,
  exdir = extract_dir
)

# Locate BBC folder

bbc_dir <- file.path(
  extract_dir,
  "bbc"
)

# Check whether folder exists

if (!dir.exists(bbc_dir)) {
  stop("BBC folder not found. Check the ZIP structure.")
}

cat("\nBBC DATASET IMPORTED SUCCESSFULLY\n")


############################################################
# STEP 3: READ NEWS ARTICLES
############################################################

# 1. Define the five news categories

categories <- c(
  "business",
  "entertainment",
  "politics",
  "sport",
  "tech"
)


# 2. Get all text files from the five folders

article_files <- unlist(
  lapply(categories, function(category) {
    
    list.files(
      path = file.path(bbc_dir, category),
      pattern = "\\.txt$",
      full.names = TRUE
    )
    
  })
)

# 3. Check whether files were found

cat("Total text files found:", length(article_files), "\n")

if (length(article_files) == 0) {
  stop("No text files found. Please check the BBC folder path.")
}


# 4. Create an empty data frame

news <- data.frame(
  article_id = character(),
  category = character(),
  article_text = character(),
  stringsAsFactors = FALSE
)


# 5. Read each article and store it in the data frame

for (file in article_files) {
  
  # Extract category from folder name
  category <- basename(dirname(file))
  
  # Create a unique article ID
  article_id <- paste0(
    category,
    "_",
    tools::file_path_sans_ext(basename(file))
  )
  
  # Read article text
  article_lines <- readLines(
    file,
    warn = FALSE,
    encoding = "UTF-8"
  )
  
  # Combine all lines into one text
  article_text <- paste(
    article_lines,
    collapse = " "
  )
  
  # Clean text encoding
  article_text <- iconv(
    article_text,
    from = "UTF-8",
    to = "UTF-8",
    sub = ""
  )
  
  # Remove extra spaces and line breaks
  article_text <- gsub(
    "\\s+",
    " ",
    article_text
  )
  
  article_text <- trimws(article_text)
  
  # Add article to the data frame
  news <- rbind(
    news,
    data.frame(
      article_id = article_id,
      category = category,
      article_text = article_text,
      stringsAsFactors = FALSE
    )
  )
}


# 6. Display the imported data

cat("\nARTICLES READ SUCCESSFULLY!\n")

# Display first six articles
print(head(news))

# Display data dimensions
cat("\nData dimensions:\n")
print(dim(news))

# Display total number of articles
cat("\nTotal articles:\n")
print(nrow(news))

# Display category-wise article count
cat("\nArticles in each category:\n")
print(table(news$category))

# ==========================================
# END OF STEP 3
# ==========================================


############################################################
# STEP 4: DATA CLEANING
############################################################

# Check missing values

cat("\nMISSING VALUES\n")

print(colSums(is.na(news)))

# Remove missing and empty articles

news <- news %>%
  filter(
    !is.na(article_text),
    article_text != ""
  )

# Remove exact duplicate articles

news$duplicate_key <- tolower(
  trimws(news$article_text)
)

duplicate_count <- sum(
  duplicated(news$duplicate_key)
)

cat("\nDUPLICATE ARTICLES FOUND\n")

print(duplicate_count)

news <- news[
  !duplicated(news$duplicate_key),
]

# Remove temporary column

news$duplicate_key <- NULL

# Check cleaned dataset

cat("\nCLEANED DATASET DIMENSIONS\n")

print(dim(news))

# Check category distribution again

print(table(news$category))

# Word count for every article

news$word_count <- sapply(
  strsplit(news$article_text, "\\s+"),
  length
)

# Summary of article length

cat("\nARTICLE LENGTH SUMMARY\n")

print(summary(news$word_count))


############################################################
# STEP 5: VISUALIZE CATEGORY DISTRIBUTION
############################################################

category_summary <- news %>%
  count(category, sort = TRUE)

print(category_summary)

p1 <- ggplot(
  category_summary,
  aes(
    x = reorder(category, n),
    y = n
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Distribution of BBC News Articles",
    x = "News Category",
    y = "Number of Articles"
  ) +
  theme_minimal()

print(p1)


############################################################
# STEP 6: CREATE TEXT CORPUS
############################################################

# A corpus is a collection of text documents

corpus <- VCorpus(
  VectorSource(news$article_text)
)

# Inspect corpus

inspect(corpus[1:3])

# Display one document

corpus[[1]]


############################################################
# STEP 7: TEXT PREPROCESSING
############################################################

# Convert text to lowercase

corpus_clean <- tm_map(
  corpus,
  content_transformer(tolower)
)

# Remove punctuation

corpus_clean <- tm_map(
  corpus_clean,
  removePunctuation
)

# Remove numbers

corpus_clean <- tm_map(
  corpus_clean,
  removeNumbers
)

# Remove English stopwords

corpus_clean <- tm_map(
  corpus_clean,
  removeWords,
  stopwords("english")
)

# Remove extra whitespace

corpus_clean <- tm_map(
  corpus_clean,
  stripWhitespace
)

# Apply stemming using SnowballC

corpus_clean <- tm_map(
  corpus_clean,
  stemDocument,
  language = "english"
)

# Inspect cleaned corpus

inspect(corpus_clean[1:3])


############################################################
# STEP 8: CREATE DOCUMENT-TERM MATRIX
############################################################

# Convert corpus into Document-Term Matrix

dtm <- DocumentTermMatrix(
  corpus_clean,
  control = list(
    wordLengths = c(3, Inf)
  )
)

# Display dimensions

cat("\nDOCUMENT TERM MATRIX DIMENSIONS\n")

print(dim(dtm))

# Remove very sparse terms

dtm <- removeSparseTerms(
  dtm,
  0.99
)

# Remove documents with no remaining terms

nonempty_docs <- slam::row_sums(dtm) > 0

dtm <- dtm[
  nonempty_docs,
]

news_analysis <- news[
  nonempty_docs,
]

# Display final DTM dimensions

print(dim(dtm))


############################################################
# STEP 9: WORD FREQUENCY ANALYSIS
############################################################

# Calculate frequency of each word

term_frequency <- sort(
  slam::col_sums(dtm),
  decreasing = TRUE
)

# Display top 20 words

top_words <- head(
  term_frequency,
  20
)

cat("\nTOP 20 FREQUENT WORDS\n")

print(top_words)

# Convert to data frame

word_frequency <- data.frame(
  word = names(top_words),
  frequency = as.numeric(top_words)
)

# Create bar chart

p2 <- ggplot(
  word_frequency,
  aes(
    x = reorder(word, frequency),
    y = frequency
  )
) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(
    title = "Top 20 Frequently Used Words",
    x = "Words",
    y = "Frequency"
  ) +
  theme_minimal()

print(p2)


############################################################
# STEP 10: CREATE WORD CLOUD
############################################################

wordcloud(
  words = names(term_frequency),
  freq = as.numeric(term_frequency),
  min.freq = 10,
  max.words = 100,
  random.order = FALSE,
  colors = brewer.pal(
    8,
    "Dark2"
  )
)


############################################################
# STEP 11: TOPIC MODELLING USING LDA
############################################################

# Choose number of topics

k <- 5

# Apply LDA using Gibbs sampling

lda_model <- LDA(
  dtm,
  k = k,
  method = "Gibbs",
  control = list(
    seed = 1234,
    burnin = 500,
    iter = 2000,
    thin = 100
  )
)

# Display model

print(lda_model)


############################################################
# STEP 12: IDENTIFY TOP WORDS IN EACH TOPIC
############################################################

# Extract top 10 words per topic

topic_words <- terms(
  lda_model,
  10
)

cat("\nTOP WORDS IN EACH TOPIC\n")

print(topic_words)


############################################################
# STEP 13: TOPIC-WORD PROBABILITIES
############################################################

topic_term <- posterior(
  lda_model
)$terms

cat("\nTOPIC WORD PROBABILITIES\n")

print(round(topic_term, 3))


############################################################
# STEP 14: DOCUMENT-TOPIC PROBABILITIES
############################################################

topic_prob <- posterior(
  lda_model
)$topics

cat("\nDOCUMENT TOPIC PROBABILITIES\n")

print(round(topic_prob[1:10, ], 3))

# Assign dominant topic to each document

dominant_topic <- apply(
  topic_prob,
  1,
  which.max
)

news_analysis$dominant_topic <- dominant_topic

# Display topic distribution

cat("\nDOMINANT TOPIC DISTRIBUTION\n")

print(table(dominant_topic))


############################################################
# STEP 15: VISUALIZE TOPIC DISTRIBUTION
############################################################

topic_long <- as.data.frame(
  topic_prob
)

colnames(topic_long) <- paste0(
  "Topic_",
  seq_len(ncol(topic_long))
)

topic_long$Document <- paste(
  "Document",
  seq_len(nrow(topic_long))
)

topic_long <- pivot_longer(
  topic_long,
  cols = starts_with("Topic_"),
  names_to = "Topic",
  values_to = "Probability"
)

p3 <- ggplot(
  topic_long,
  aes(
    x = Document,
    y = Probability,
    fill = Topic
  )
) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Topic Distribution Across Documents",
    x = "Documents",
    y = "Topic Probability"
  ) +
  theme(
    axis.text.x = element_blank()
  )

print(p3)


############################################################
# STEP 16: TOP WORDS FOR EACH TOPIC
############################################################

top_terms <- do.call(
  rbind,
  lapply(
    seq_len(nrow(topic_term)),
    function(i) {
      
      probabilities <- sort(
        topic_term[i, ],
        decreasing = TRUE
      )
      
      top_n <- min(
        10,
        length(probabilities)
      )
      
      data.frame(
        Topic = paste("Topic", i),
        Word = names(probabilities)[1:top_n],
        Probability = as.numeric(
          probabilities[1:top_n]
        )
      )
    }
  )
)

print(top_terms)

# Visualize top words by topic

p4 <- ggplot(
  top_terms,
  aes(
    x = reorder(Word, Probability),
    y = Probability
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  facet_wrap(
    ~Topic,
    scales = "free"
  ) +
  theme_minimal() +
  labs(
    title = "Top Words in Each Topic",
    x = "Words",
    y = "Probability"
  )

print(p4)


############################################################
# STEP 17: COMPARE TOPICS WITH NEWS CATEGORIES
############################################################

# Compare discovered topics with original categories

topic_category_table <- table(
  Category = news_analysis$category,
  Topic = news_analysis$dominant_topic
)

cat("\nTOPIC VS CATEGORY COMPARISON\n")

print(topic_category_table)

# Convert table to data frame

topic_category_df <- as.data.frame(
  topic_category_table
)

p5 <- ggplot(
  topic_category_df,
  aes(
    x = Topic,
    y = Freq,
    fill = Category
  )
) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "News Categories Across Discovered Topics",
    x = "Dominant Topic",
    y = "Number of Articles"
  )

print(p5)


############################################################
# STEP 18: NAMED ENTITY RECOGNITION USING SPACY
############################################################

# Select a sample from every category
# Start with 25 articles per category.
# Increase this number after the test run.


# ==========================================
# NER: SELECT ARTICLES FOR EACH CATEGORY
# ==========================================

set.seed(123)

NER_SAMPLE_PER_CATEGORY <- 25

ner_data <- news %>%
  group_by(category) %>%
  slice_sample(n = NER_SAMPLE_PER_CATEGORY) %>%
  ungroup()

# Check selected articles

cat("\nNER SAMPLE DIMENSIONS\n")
print(dim(ner_data))

cat("\nARTICLES SELECTED PER CATEGORY\n")
print(table(ner_data$category))

# Check sample size

cat("\nARTICLES SELECTED FOR NER\n")

print(nrow(ner_data))



############################################################
# STEP 19: PREPARE DATA FOR SPACY
############################################################

ner_tif <- data.frame(
  doc_id = as.character(ner_data$article_id),
  text = as.character(ner_data$article_text)
)

############################################################
# STEP 20: EXTRACT NAMED ENTITIES
############################################################

entities <- spacy_extract_entity(
  ner_tif,
  output = "data.frame",
  type = "all"
)

entities <- as.data.frame(entities)

print(head(entities))
print(names(entities))

############################################################
# FIX ENTITY COLUMN NAMES
############################################################

entities <- entities %>%
  rename(
    entity = text,
    entity_type = ent_type
  )

print(head(entities))

############################################################
# STEP 21: ENTITY TYPE FREQUENCY
############################################################

entity_summary <- entities %>%
  count(entity_type, sort = TRUE)

print(entity_summary)

p6 <- ggplot(entity_summary,
             aes(x = reorder(entity_type, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Frequency of Named Entity Types",
       x = "Entity Type", y = "Frequency") +
  theme_minimal()

print(p6)


############################################################
# STEP 22: TOP 15 FREQUENT ENTITIES
############################################################

top_entities <- entities %>%
  count(entity, sort = TRUE) %>%
  slice_head(n = 15)

print(top_entities)

p7 <- ggplot(top_entities,
             aes(x = reorder(entity, n), y = n)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 15 Frequently Mentioned Entities",
       x = "Entity", y = "Frequency") +
  theme_minimal()

print(p7)


############################################################
# STEP 23: ENTITY CATEGORY PIE CHART
############################################################

p8 <- ggplot(entity_summary,
             aes(x = "", y = n, fill = entity_type)) +
  geom_col(width = 1) +
  coord_polar("y") +
  labs(title = "Distribution of Entity Categories",
       fill = "Entity Type") +
  theme_void()

print(p8)



############################################################
# STEP 24: NER ANALYSIS BY NEWS CATEGORY
############################################################

ner_results <- entities %>%
  left_join(
    ner_data %>% select(article_id, category),
    by = c("doc_id" = "article_id")
  )

category_ner <- ner_results %>%
  count(category, entity_type, sort = TRUE)

print(category_ner)

############################################################
# STEP 25: ENTITY DISTRIBUTION BY CATEGORY
############################################################

p9 <- ggplot(category_ner,
             aes(x = category, y = n, fill = entity_type)) +
  geom_col() +
  labs(
    title = "Named Entity Distribution Across BBC News Categories",
    x = "News Category",
    y = "Number of Entities",
    fill = "Entity Type"
  ) +
  theme_minimal()

print(p9)

############################################################
# STEP 26: EXPORT NER RESULTS
############################################################

write.csv(
  entities,
  "BBC_News_NER_Results.csv",
  row.names = FALSE
)

write.csv(
  category_ner,
  "BBC_News_NER_Category_Summary.csv",
  row.names = FALSE
)

cat("NER analysis completed successfully!")
