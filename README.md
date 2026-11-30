# Sentiment Analysis of Central Bank Speeches (R)

A lexicon-based text analysis of central bank speeches, built in R as part of my Master's in Applied Economics at IE University.

## What it does

- **Builds a sentiment dictionary.** Merges a finance-specific lexicon (FedLexicon) with a machine-learning-derived lexicon (mlLexicon), stemmed so the words line up with the tokenised text.
- **Scores each speech.** A custom function tokenises the text, removes stopwords and computes a net tone score: `100 × (positive − negative) / total words`.
- **Compares regions over time.** Average yearly tone for the US Federal Reserve, ECB, and the central banks of China, India and the UK from 2015 onwards, shown as timelines, heat maps, faceted bar charts and speech counts. Results are exported to CSV automatically.
- **Ranks countries in 2020.** Countries ranked by average tone, with word clouds comparing the language of the 10 most positive and 10 most negative countries.
- **Analyses climate speeches.** Speeches mentioning climate change or global warming (2021 onwards), comparing word frequency, TF-IDF, a filtered climate vocabulary and bigrams (e.g. "net zero", "carbon pricing") between the most positive and most negative countries.

## Tools

R, dplyr, tidytext, tokenizers, tm, SnowballC, lubridate, ggplot2, wordcloud2

## Running it

The speech dataset and lexicon files are not included in this repository. To run the script, put them in a `data/` folder next to it:

- `CBS_dataset_v1.0.rds`, `CBS_dataset.rds`, `us_CBS.rds`
- `fedlexicon.xlsx`, `mlLexicon.xlsx`

and create an empty `outputs/` folder for the exported CSVs.
