########Sentiment extraction ########

# clean memory
rm(list=ls())

# load libraries
library(readr)
library(readxl)
library(parallel)
library(NLP)
library(tm)
library(tokenizers)
library(tidytext)
library(tidyverse)
library(plyr)
library(dplyr) 
library(openxlsx)
library(stringr)
library(slam)
library(topicmodels)
library(readr)
library(lubridate)
library(zoo)
library(stringi)

# Set the working directory
setwd('data')  # folder containing the datasets and lexicons

# READ DATA ---------------------------------------------------------------
data <- readRDS("CBS_dataset.rds")

class(data)
# Read the df created in Session 7 & 8
us <- readRDS("us_CBS.rds")

# Read and adapt dictionaries: just copy this, no changes required
# FedLexicon
fedLexicon <- read_excel('fedlexicon.xlsx', sheet = '1 FS Dictionary')
fedLexicon$sentiment <- 'positive'
fedLexicon$sentiment[is.na(fedLexicon$Positive)] <- 'negative'
colnames(fedLexicon) <- tolower(colnames(fedLexicon))
fedLexicon <- fedLexicon[,c('word','sentiment')]
fedLexicon$word <- fedLexicon$word %>% sapply(stemDocument)
fedLexicon <- unique(fedLexicon)

# mlLexicon
mlLexicon <- read_excel('mlLexicon.xlsx', sheet = 1)
colnames(mlLexicon) <- tolower(colnames(mlLexicon))
mlLexicon <- mlLexicon[,c('word','negative','positive')]
mlLexicon$sentiment <- NA
mlLexicon$sentiment[mlLexicon$positive != 0] <- 'positive'
mlLexicon$sentiment[mlLexicon$negative != 0] <- 'negative'
mlLexicon <- mlLexicon[!is.na(mlLexicon$sentiment), c('word','sentiment')]
mlLexicon$word <- tolower(mlLexicon$word) %>% sapply(stemDocument)
mlLexicon <- unique(mlLexicon)

# Creates a new dictionary by joining the two sentiment dictionaries
# creates a new column “sentiment” where if the sentiment from the Fred is missing, we use the ML lexicon, otherwise we prefer the Fred lexicon
dictionary <- full_join(fedLexicon, mlLexicon, by = 'word') %>% 
  mutate(sentiment = ifelse(is.na(sentiment.x), sentiment.y, sentiment.x)) %>% 
  select(word, sentiment)

#Note: If your dictionary is already stemmed (as in your script with stemDocument),
#then wordStem makes sure that the tokens and the dictionary are in the same
#“space” — meaning their word roots match.

#If you prefer not to use SnowballC, replace that line with:
#mutate(word = sapply(word, tm::stemDocument))


# TRANSFORM THE DATA ------------------------------------------------------

# Transform encoding of the ECB database
us$text <- iconv(us$text, to = 'UTF-8')


# COMPUTING THE SENTIMENT ANALYSIS-------------------------------------------

# This function takes a piece of text and gives it a single sentiment score showing whether it is more positive or more negative.
extractSentiments <- function(x) {
  tokenizedtxt <- data.frame(word = tokenize_words(x, simplify = T), stringsAsFactors = F) %>% 
    anti_join(stop_words) %>% count %>% mutate(word = sapply(word, stemDocument))
  totalWords <- sum(tokenizedtxt$freq)
  tokenizedtxt <- inner_join(tokenizedtxt, dictionary, by = "word")
  positiveWords <- sum(tokenizedtxt$freq[tokenizedtxt$sentiment == 'positive'])
  negativeWords <- sum(tokenizedtxt$freq[tokenizedtxt$sentiment == 'negative'])
  100 * (positiveWords - negativeWords) / totalWords
}

# apply function to transcripts: calculates a sentiment score for each speech and stores it in a new column called ‘tone’
us <- us %>% mutate(tone = sapply(text, extractSentiments))

# VISUALIZATION -----------------------------------------------------------

# Creates a bar plot showing the overall sentiment of speeches each year: negative= negative sentiment 
library(ggplot2)
us %>%
  ggplot(aes(x = Year, y = tone)) +
  geom_col(show.legend = FALSE)

#Alternative representation: SEPARATE GRAPHS (IS IT INFORMATIVE?)

# Practice 1: Sentiment ----------------------------------------------------------------

#1. Filter the dataset to speeches from 2015 onwards, 
#split into USA, ECB, CHN, IND, GBR, and compute sentiment per speech 
#using the provided lexicon-based function.

# 2. Summarize to yearly averages by region and visualize both
#a timeline (line chart) and a heat map (Region × Year, fill = average tone).

# Load minimal, non-conflicting libraries
library(dplyr)
library(tidytext)
library(tokenizers)
library(stringr)
library(lubridate)
library(ggplot2)
library(SnowballC)   # for word stemming

# READ DATA ---------------------------------------------------------------
data <- readRDS('CBS_dataset_v1.0.rds')
data$text <- iconv(data$text, to = 'UTF-8')
data$Title <- iconv(data$Title, to = 'UTF-8')

# ---------------------------------------------------------
# Helper: sentiment extraction (lexicon-based, per document)
# ---------------------------------------------------------
# - Tokenizes text into words: 
#     * tokenize_words() = simple vector tokenization (we then build a df and count).
#     * unnest_tokens() = tidy-verse-first expansion (great for more complex pipelines).
# - Removes stopwords
# - Counts token frequencies
# - Applies stemming so tokens match the dictionary stems
# - Joins with your sentiment dictionary: `dictionary` (columns: word, sentiment)
# - Computes tone = 100 * (positive - negative) / total words

# ---------------------------------------------------------
# 1) Filter speeches from 2015 onwards and create a 'Year' column
# ---------------------------------------------------------
df2015 <- data %>%
  dplyr::mutate(
    Date = as.Date(Date),
    Year = lubridate::year(Date)
  ) %>%
  dplyr::filter(Year >= 2015)

# ---------------------------------------------------------
# 2) Create the 5 data frames based on the Country codes:
#     (USA, ECB, CHN, IND, GBR)
# ---------------------------------------------------------
USA_df <- df2015 |> dplyr::filter(Country == "USA")
ECB_df <- df2015 |> dplyr::filter(Country == "ECB")
CHN_df <- df2015 |> dplyr::filter(Country == "CHN")
IND_df <- df2015 |> dplyr::filter(Country == "IND")
GBR_df <- df2015 |> dplyr::filter(Country == "GBR")

# ---------------------------------------------------------
# 3) Adds a sentiment score to each text in a new column called “tone”, for each dataframe (takes 5.5 mins)
# ---------------------------------------------------------
add_sentiment <- function(df) {
  if (nrow(df) == 0) return(df |> dplyr::mutate(tone = NA_real_))
  df |> dplyr::mutate(tone = vapply(text, extractSentiments, numeric(1)))
}
USA_df <- add_sentiment(USA_df)
ECB_df <- add_sentiment(ECB_df)
CHN_df <- add_sentiment(CHN_df)
IND_df <- add_sentiment(IND_df)
GBR_df <- add_sentiment(GBR_df)

# ---------------------------------------------------------
# 4) Combine the speech data from multiple regions, creating a yearly summary of the sentiment per region: Each row is a one region-year combination showing the average tone and number of speeches that year
# ---------------------------------------------------------
yearly <- dplyr::bind_rows(
  USA = USA_df, ECB = ECB_df, CHN = CHN_df, IND = IND_df, GBR = GBR_df,
  .id = "Region"
) |>
  dplyr::select(Region, Date, Year, tone) |>
  dplyr::group_by(Region, Year) |>
  dplyr::summarise(
    avg_tone = mean(tone, na.rm = TRUE),  # average tone per year and region
    speeches = dplyr::n(),                # number of speeches
    .groups = "drop"
  ) |>
  dplyr::arrange(Region, Year)

# ---------------------------------------------------------
# 5) Plot 1 – Timeline (average yearly sentiment by region)
# ---------------------------------------------------------
ggplot(yearly, aes(x = Year, y = avg_tone, color = Region, group = Region)) +
  geom_line(linewidth = 1) +
  geom_point() +
  labs(title = "Average Sentiment by Year (2015+)",
       subtitle = "Tone = 100 × (positive − negative) / total words",
       x = "Year", y = "Average sentiment (tone)") +
  theme_minimal()

# ---------------------------------------------------------
# 6) Plot 2 – Creates a heat map per year per region (remember: high sentiment means positive)
# ---------------------------------------------------------
ggplot(yearly, aes(x = Year, y = Region, fill = avg_tone)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", midpoint = 0) +
  labs(title = "Sentiment Heat Map (2015+)",
       x = "Year", y = "Region", fill = "Avg tone") +
  theme_minimal()


# ---------------------------------------------------------
# 7) Plot 3 – Plot average sentiment per year, per region, but displays the regions separately (Region × Year, fill = avg_tone)
# ---------------------------------------------------------
ggplot(yearly, aes(x = Year, y = avg_tone)) +
  geom_col(fill = "steelblue") +
  facet_wrap(~ Region, ncol = 2, scales = "free_y") +
  labs(title = "Average Sentiment by Year (2015+)",
       subtitle = "One panel per region",
       x = "Year", y = "Average tone") +
  theme_minimal()


#Counts how many speeches were given each year in each region and displays them in a bar chart

library(dplyr)

speeches_count <- dplyr::bind_rows(
  USA = USA_df,
  ECB = ECB_df,
  CHN = CHN_df,
  IND = IND_df,
  GBR = GBR_df,
  .id = "Region"
) %>%
  dplyr::group_by(Region, Year) %>%
  dplyr::summarise(
    speeches = dplyr::n(),     # <- explicit namespace
    .groups  = "drop"
  )

ggplot(speeches_count, aes(x = Year, y = speeches, fill = Region)) +
  geom_col() +
  labs(title = "Number of Speeches by Year and Region",
       x = "Year", y = "Number of Speeches", fill = "Region") +
  theme_minimal()



# Advanced tip: SAVING OUTPUTS AUTHOMATICALLY WITH A FUNCTION-----------------------------------------------------------

# save aggregate data by date and by type of document
# Set the working directory (you can choose a different folder to save the outputs)
setwd('../outputs')  # folder for exported CSVs

# ---------- Saver function: exports yearly sentiment data to CSV files—one filtered by region and one aggregated across all regions—with filenames that include the region and date.
saver <- function(x){
  yearly %>% filter(Region == x) %>% 
    write_csv(paste('ToneUpdateN_', deparse(x),'_', Sys.Date(),'.csv', sep = ''))
  
  yearly %>% select(Year, avg_tone) %>%
    #mutate(bce_date = format(bce_date, "%Y-%m")) %>% 
    group_by(Year) %>%
    summarise_all(mean) %>%
    write_csv(paste('AggToneUpdateN_', deparse(x), '_', Sys.Date(),'.csv', sep = ''))
}
library(purrr)
map(c(quote(USA), quote(ECB), quote(CHN), quote(IND), quote(GBR)), saver)

# just for check
list.files(pattern = 'Update')


#Practice 2: Sentiment by Country for 2020
library(dplyr)
library(lubridate)
library(readr)
library(ggplot2)

# 1️ Filter speeches from 2020
df2020 <- data %>%
  mutate(Date = as.Date(Date),
         Year = year(Date)) %>%
  filter(Year == 2020)

# 2 Compute sentiment per speech using the sentiment function you made earlier (computational time: 1.30minutes)
df2020 <- df2020 %>%
  mutate(tone = vapply(text, extractSentiments, numeric(1)))

# 3 Compute average sentiment by country
sentiment_country <- df2020 %>%
  dplyr::group_by(Country) %>%
  dplyr::summarise(
    avg_tone = mean(tone, na.rm = TRUE),
    speeches = dplyr::n(),     # <- fully qualified
    .groups = "drop"
  ) %>%
  dplyr::arrange(dplyr::desc(avg_tone))


# 4 View results
print(sentiment_country)

# 5 Visualize – bar chart of average sentiment per country
ggplot(sentiment_country, aes(x = reorder(Country, avg_tone), y = avg_tone, fill = Country)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(avg_tone, 1)), hjust = -0.2, size = 3) +
  labs(title = "Average Sentiment of Central Bank Speeches (2020)",
       x = "Country", y = "Average Sentiment (tone)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#------- Sentiment by Group (top, bottom 10)-----------

#Select the 10 countries with the highest and lowest average sentiment
#top_n(10, avg_tone) → picks the 10 most positive countries.
#top_n(-10, avg_tone) → picks the 10 most negative countries.
#unnest_tokens() → splits the text of all speeches into words.
#anti_join(stop_words) → removes common words like the, and, of.
#wordcloud2() → creates a visual summary of the most common words used by each group.

# 1 Identify top 10 and bottom 10 countries
top10 <- sentiment_country %>%
  top_n(10, avg_tone) %>%
  pull(Country)  #Take only the Country column and turn it into a character vector

bottom10 <- sentiment_country %>%
  top_n(-10, avg_tone) %>%
  pull(Country)

# 2 Filter speeches for those groups
top_df <- df2020 %>% filter(Country %in% top10)
bottom_df <- df2020 %>% filter(Country %in% bottom10)
library(dplyr) 
# 3 Tokenize and count most frequent words (remove stopwords)
top_words <- top_df %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

bottom_words <- bottom_df %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

# 4 Create word clouds
# Top 10 countries (more positive sentiment)
library(wordcloud2)
set.seed(123)
wordcloud2(top_words[1:100, ],
           size = 0.6,
           color = "random-dark",
           backgroundColor = "white",
           shape = "circle",
           shuffle = TRUE)

# Bottom 10 countries (more negative sentiment)
wordcloud2(bottom_words[1:100, ],
           size = 0.6,
           color = "random-light",
           backgroundColor = "black",
           shape = "circle",
           shuffle = TRUE)


#Practice 3. Sentiment Analysis for Specific Words- Global warming: 

# 1 Keep speeches from 2021 onwards
df2021 <- data %>%
  mutate(Date = as.Date(Date),
         Year = year(Date)) %>%
  filter(Year >= 2021)

# 2 Keep speeches that mention "climate change" or "global warming"
climate_df <- df2021 %>%
  filter(str_detect(str_to_lower(text),
                    "climate change|global warming"))


# 3 Compute sentiment (tone) for each speech using your function
climate_df <- climate_df %>%
  mutate(tone = vapply(text, extractSentiments, numeric(1)))

# 4 Compute average sentiment per country
climate_sentiment <- climate_df %>%
  dplyr::group_by(Country) %>%
  dplyr::summarise(
    avg_tone = mean(tone, na.rm = TRUE),
    speeches = dplyr::n(),
    .groups = "drop"
  ) %>%
  dplyr::arrange(dplyr::desc(avg_tone))

# 5 Show results
print(climate_sentiment)

# 6 Visualize – bar chart (sorted by tone)
ggplot(climate_sentiment, aes(x = reorder(Country, avg_tone), y = avg_tone, fill = Country)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(avg_tone, 1)), hjust = -0.2, size = 3) +
  labs(title = "Average Sentiment of Climate-related Speeches",
       x = "Country", y = "Average Sentiment (tone)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#LET'S DISCOVER THE THEMES THAT SPEECHES TALK ABOUT
##session 9 tf-idf
# ============================
# Wordclouds: Frequency vs TF–IDF for Top 10 and Bottom 10
# ============================

library(dplyr)
library(tidytext)
library(ggplot2)
library(forcats)
library(wordcloud2)

# 0) Get Top 10 / Bottom 10 countries by avg_tone (from climate_sentiment) -------------------------
top10 <- climate_sentiment %>% dplyr::top_n(10, avg_tone) %>% dplyr::pull(Country)
bottom10 <- climate_sentiment %>% dplyr::top_n(-10, avg_tone) %>% dplyr::pull(Country)

# 1) Take the climate_df dataframe, and add an index for each speech (doc) to make climate_docs ---------
climate_docs <- climate_df %>%
  dplyr::mutate(doc = dplyr::row_number())
  #From the new indexed climate_docs dataframe, we use take the top and bottom 10 countries to create two new dataframes
top_docs <- climate_docs %>% dplyr::filter(Country %in% top10)
bottom_docs <- climate_docs %>% dplyr::filter(Country %in% bottom10)

# 2) Then we tokenise and count the frequencies of each word found in the docs
top_words_freq <- top_docs %>%
  tidytext::unnest_tokens(word, text) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

bottom_words_freq <- bottom_docs %>%
  tidytext::unnest_tokens(word, text) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

# 3) TF–IDF analysis on both the top and bottom dataframes (doc = speech) --------------------------------
#    Compute tf-idf per doc, then pick a single score per word (max) to surface distinctive terms.
top_tfidf <- top_docs %>%
  tidytext::unnest_tokens(word, text) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(doc, word, sort = FALSE) %>%
  tidytext::bind_tf_idf(word, doc, n) %>%
  dplyr::group_by(word) %>%
  dplyr::summarise(tf_idf = max(tf_idf), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(tf_idf))

bottom_tfidf <- bottom_docs %>%
  tidytext::unnest_tokens(word, text) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(doc, word, sort = FALSE) %>%
  tidytext::bind_tf_idf(word, doc, n) %>%
  dplyr::group_by(word) %>%
  dplyr::summarise(tf_idf = max(tf_idf), .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(tf_idf))

# 4) WORDCLOUDS ------------------------------------------------------------
set.seed(123)

# (A) Top 10 countries — Frequency
wordcloud2(top_words_freq[1:100, ],
           size = 0.6, color = "random-dark",
           backgroundColor = "white", shape = "circle", shuffle = TRUE)

# (B) Top 10 countries — TF–IDF (convert column to 'freq' for wordcloud2)
top_words_tfidf <- top_tfidf %>%
  dplyr::mutate(freq = tf_idf) %>%
  dplyr::select(word, freq)

wordcloud2(top_words_tfidf[1:100, ],
           size = 0.6, color = "random-dark",
           backgroundColor = "white", shape = "circle", shuffle = TRUE)

# (C) Bottom 10 countries — Frequency
wordcloud2(bottom_words_freq[1:100, ],
           size = 0.6, color = "random-light",
           backgroundColor = "black", shape = "circle", shuffle = TRUE)

# (D) Bottom 10 countries — TF–IDF
bottom_words_tfidf <- bottom_tfidf %>%
  dplyr::mutate(freq = tf_idf) %>%
  dplyr::select(word, freq)

wordcloud2(bottom_words_tfidf[1:100, ],
           size = 0.6, color = "random-light",
           backgroundColor = "black", shape = "circle", shuffle = TRUE)

#play with tf-idf
library(dplyr)
library(tidytext)
library(stringr)
library(wordcloud2)

# Try a milder tf-idf threshold
tfidf_min <- 0.05     # was 0.12; try 0.03–0.08 if needed
min_df    <- 1        # allow words appearing in at least 1 doc
max_df_p  <- 0.9      # allow words appearing in up to 90% of docs


tfidf_keep <- function(df_docs, tfidf_min = 0.05, min_df = 1, max_df_prop = 0.9) {
  n_docs <- dplyr::n_distinct(df_docs$doc)
  if (n_docs == 0) return(tibble::tibble(word = character(), freq = numeric()))
  
  out <- df_docs %>%
    # keep case to detect Proper Nouns, then create lowercase copy
    tidytext::unnest_tokens(word, text, to_lower = FALSE) %>%
    dplyr::mutate(word_lc = stringr::str_to_lower(word)) %>%
    dplyr::anti_join(tidytext::stop_words, by = c("word_lc" = "word")) %>%
    # remove TitleCase proper nouns and keep only a–z, len >=3
    dplyr::filter(!stringr::str_detect(word, "^[A-Z][a-z]+$"),
                  stringr::str_detect(word_lc, "^[a-z]+$"),
                  stringr::str_length(word_lc) >= 3) %>%
    # count on lowercase token
    dplyr::count(doc, word = word_lc, sort = FALSE) %>%
    tidytext::bind_tf_idf(word, doc, n) %>%
    dplyr::filter(is.finite(tf_idf), tf_idf > 0) %>%
    # doc-frequency within this set
    dplyr::group_by(word) %>%
    dplyr::mutate(df = dplyr::n_distinct(doc)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(df >= min_df, df <= max_df_prop * n_docs) %>%
    # apply tf-idf threshold
    dplyr::filter(tf_idf >= tfidf_min) %>%
    dplyr::group_by(word) %>%
    dplyr::summarise(freq = max(tf_idf), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(freq))
  
  out
}

# Rebuild doc ids if needed
climate_docs <- climate_df %>% dplyr::mutate(doc = dplyr::row_number())
top_docs     <- climate_docs %>% dplyr::filter(Country %in% top10)
bottom_docs  <- climate_docs %>% dplyr::filter(Country %in% bottom10)

top_words_freq <- top_docs %>%
  tidytext::unnest_tokens(word, text) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

bottom_words_freq <- bottom_docs %>%
  tidytext::unnest_tokens(word, text) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

top_words_tfidf    <- tfidf_keep(top_docs, tfidf_min, min_df, max_df_p)
bottom_words_tfidf <- tfidf_keep(bottom_docs, tfidf_min, min_df, max_df_p)

# Safeguards: only draw if we have rows
draw_wc <- function(df, ...) {
  if (nrow(df) == 0) {
    message("No terms passed the filters. Try lowering tfidf_min or relaxing df thresholds.")
  } else {
    wordcloud2(df[1:min(100, nrow(df)), ], ...)
  }
}

set.seed(123)
# Frequency clouds
draw_wc(top_words_freq,    size = 0.6, color = "random-dark",  backgroundColor = "white", shape = "circle", shuffle = TRUE)
draw_wc(bottom_words_freq, size = 0.6, color = "random-light", backgroundColor = "black",  shape = "circle", shuffle = TRUE)
# TF–IDF clouds
draw_wc(top_words_tfidf,    size = 0.6, color = "random-dark",  backgroundColor = "white", shape = "circle", shuffle = TRUE)
draw_wc(bottom_words_tfidf, size = 0.6, color = "random-light", backgroundColor = "black",  shape = "circle", shuffle = TRUE)

###restricting vocabulary 
library(dplyr)
library(tidytext)
library(stringr)
library(wordcloud2)

tfidf_min <- 0.05      # try 0.03–0.12
min_df    <- 1         # min docs per term
max_df_p  <- 0.9       # max share of docs per term

# Keep only climate-related roots (adjust as you like)
climate_rx <- "(climat|warming|carbon|emiss|methane|ghg|net\\s?zero|decarbon|sustain|green|renew|transition|energy|efficien|adapt|mitig|resilien|fossil|coal|oil|gas|wind|solar|hydro|nuclear|biodivers|nature|pollut|sequestrat|offset|pricing)"

tfidf_keep_climate <- function(df_docs, tfidf_min = 0.05, min_df = 1, max_df_prop = 0.9) {
  n_docs <- dplyr::n_distinct(df_docs$doc)
  if (n_docs == 0) return(tibble::tibble(word = character(), freq = numeric()))
  
  df_docs %>%
    # keep case to detect acronyms, then make lowercase copy
    tidytext::unnest_tokens(word, text, to_lower = FALSE) %>%
    # drop ALL-CAPS acronyms (>=2 letters)
    dplyr::filter(!stringr::str_detect(word, "^[A-Z]{2,}$")) %>%
    # lowercase for matching
    dplyr::mutate(word_lc = stringr::str_to_lower(word)) %>%
    # keep only alphabetic tokens of length >= 3
    dplyr::filter(stringr::str_detect(word_lc, "^[a-z]+$"),
                  stringr::str_length(word_lc) >= 3) %>%
    # keep only climate-related terms
    dplyr::filter(stringr::str_detect(word_lc, climate_rx)) %>%
    # remove stopwords
    dplyr::anti_join(tidytext::stop_words, by = c("word_lc" = "word")) %>%
    # count & tf-idf
    dplyr::count(doc, word = word_lc, sort = FALSE) %>%
    tidytext::bind_tf_idf(word, doc, n) %>%
    dplyr::filter(is.finite(tf_idf), tf_idf > 0) %>%
    # document frequency within group
    dplyr::group_by(word) %>%
    dplyr::mutate(df = dplyr::n_distinct(doc)) %>%
    dplyr::ungroup() %>%
    dplyr::filter(df >= min_df, df <= max_df_prop * n_docs) %>%
    # tf-idf threshold
    dplyr::filter(tf_idf >= tfidf_min) %>%
    # collapse to one value per word for clouds
    dplyr::group_by(word) %>%
    dplyr::summarise(freq = max(tf_idf), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(freq))
}

# Build doc ids (if not already)
climate_docs <- climate_df %>% dplyr::mutate(doc = dplyr::row_number())
top_docs     <- climate_docs %>% dplyr::filter(Country %in% top10)
bottom_docs  <- climate_docs %>% dplyr::filter(Country %in% bottom10)

# Frequency (also climate-only + no acronyms)
top_words_freq <- top_docs %>%
  tidytext::unnest_tokens(word, text, to_lower = FALSE) %>%
  dplyr::filter(!stringr::str_detect(word, "^[A-Z]{2,}$")) %>%
  dplyr::mutate(word = stringr::str_to_lower(word)) %>%
  dplyr::filter(stringr::str_detect(word, "^[a-z]+$"),
                stringr::str_length(word) >= 3,
                stringr::str_detect(word, climate_rx)) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

bottom_words_freq <- bottom_docs %>%
  tidytext::unnest_tokens(word, text, to_lower = FALSE) %>%
  dplyr::filter(!stringr::str_detect(word, "^[A-Z]{2,}$")) %>%
  dplyr::mutate(word = stringr::str_to_lower(word)) %>%
  dplyr::filter(stringr::str_detect(word, "^[a-z]+$"),
                stringr::str_length(word) >= 3,
                stringr::str_detect(word, climate_rx)) %>%
  dplyr::anti_join(tidytext::stop_words, by = "word") %>%
  dplyr::count(word, sort = TRUE)

# TF–IDF (climate-only + no acronyms)
top_words_tfidf    <- tfidf_keep_climate(top_docs,  tfidf_min, min_df, max_df_p)
bottom_words_tfidf <- tfidf_keep_climate(bottom_docs, tfidf_min, min_df, max_df_p)

# Draw four clouds (freq & tf-idf for Top / Bottom)
set.seed(123)
wordcloud2(top_words_freq[1:min(100, nrow(top_words_freq)), ],
           size = 0.6, color = "random-dark", backgroundColor = "white")
wordcloud2(top_words_tfidf[1:min(100, nrow(top_words_tfidf)), ],
           size = 0.6, color = "random-dark", backgroundColor = "white")

wordcloud2(bottom_words_freq[1:min(100, nrow(bottom_words_freq)), ],
           size = 0.6, color = "random-light", backgroundColor = "black")
wordcloud2(bottom_words_tfidf[1:min(100, nrow(bottom_words_tfidf)), ],
           size = 0.6, color = "random-light", backgroundColor = "black")


##BIGRAMS
library(dplyr)
library(tidytext)
library(stringr)
library(wordcloud2)

# bigram filter that keeps climate-related phrases
bigram_rx <- "(climate|warming|carbon|emission|net|zero|decarbon|renew|green|transition|energy|adapt|mitig|resilien|fossil|wind|solar|hydro|nuclear)"

top_bigrams <- top_docs %>%
  tidytext::unnest_tokens(bigram, text, token = "ngrams", n = 2, to_lower = TRUE) %>%
  dplyr::filter(stringr::str_detect(bigram, bigram_rx)) %>%
  tidyr::separate(bigram, c("w1","w2"), sep = " ") %>%
  dplyr::filter(stringr::str_detect(w1, "^[a-z]+$"), stringr::str_detect(w2, "^[a-z]+$"),
                nchar(w1)>=2, nchar(w2)>=2) %>%
  dplyr::anti_join(tidytext::stop_words, by = c("w1"="word")) %>%
  dplyr::anti_join(tidytext::stop_words, by = c("w2"="word")) %>%
  dplyr::count(bigram = paste(w1,w2), sort = TRUE)

bottom_bigrams <- bottom_docs %>%
  tidytext::unnest_tokens(bigram, text, token = "ngrams", n = 2, to_lower = TRUE) %>%
  dplyr::filter(stringr::str_detect(bigram, bigram_rx)) %>%
  tidyr::separate(bigram, c("w1","w2"), sep = " ") %>%
  dplyr::filter(stringr::str_detect(w1, "^[a-z]+$"), stringr::str_detect(w2, "^[a-z]+$"),
                nchar(w1)>=2, nchar(w2)>=2) %>%
  dplyr::anti_join(tidytext::stop_words, by = c("w1"="word")) %>%
  dplyr::anti_join(tidytext::stop_words, by = c("w2"="word")) %>%
  dplyr::count(bigram = paste(w1,w2), sort = TRUE)

set.seed(123)
wordcloud2(top_bigrams[1:min(100, nrow(top_bigrams)), ] %>% dplyr::rename(word = bigram, freq = n),
           size = 0.6, color = "random-dark", backgroundColor = "white")
wordcloud2(bottom_bigrams[1:min(100, nrow(bottom_bigrams)), ] %>% dplyr::rename(word = bigram, freq = n),
           size = 0.6, color = "random-light", backgroundColor = "black")
