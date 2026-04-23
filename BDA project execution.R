set.seed(123)

# Positive and Negative sentence pools
positive_texts <- c(
  "I love this product", "Amazing experience", "Very happy", "Great service",
  "Excellent quality", "Best purchase", "Highly recommended", "Fantastic app",
  "Superb performance", "Very satisfied"
)

negative_texts <- c(
  "I hate this product", "Very bad experience", "Terrible service",
  "Worst app ever", "Very disappointing", "Waste of money",
  "Not recommended", "Awful performance", "Very dissatisfied", "Poor quality"
)

# Generate 1000 records randomly
text_data <- sample(c(positive_texts, negative_texts), 1000, replace = TRUE)

tweets <- data.frame(text = text_data, stringsAsFactors = FALSE)
tweets$sentiment <- ifelse(grepl("bad|worst|hate|terrible|poor|awful|not|dissatisfied|waste",
                                 tolower(tweets$text)),
                           "Negative", "Positive")

table(tweets$sentiment)
tweets_tbl <- as_tibble(tweets)

tokens <- tweets_tbl %>%
  unnest_tokens(word, text)

data("stop_words")

clean_words <- tokens %>%
  anti_join(stop_words)
sentiment_count <- tweets_tbl %>%
  count(sentiment)

print(sentiment_count)
word_freq <- clean_words %>%
  count(word, sort = TRUE)

head(word_freq, 10)
ggplot(sentiment_count, aes(x = sentiment, y = n, fill = sentiment)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  ggtitle("Sentiment Distribution (1000 Records)")
wordcloud(words = word_freq$word,
          freq = word_freq$n,
          max.words = 100,
          colors = rainbow(8))
clean_words %>%
  count(sentiment, word, sort = TRUE) %>%
  group_by(sentiment) %>%
  top_n(10) %>%
  ggplot(aes(x = reorder(word, n), y = n, fill = sentiment)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~sentiment, scales = "free") +
  theme_minimal()
