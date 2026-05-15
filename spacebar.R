df <- df %>%
  mutate(text = paste(Title, Abstract, Keywords, sep = " "))

df$text <- df$text %>%
  tolower() %>%
  str_replace_all("[^a-zA-Z\\s-]", " ") %>% 
  str_squish()

data_tokens <- df %>%
  select(period, text) %>%
  mutate(word = str_split(text, "\\s+")) %>%
  unnest(word)

data_tokens <- data_tokens %>%
  filter(nchar(word) > 2) %>%
  filter(!word %in% stopwords("en"))

data_tokens <- data_tokens %>%
  add_count(word) %>%
  filter(n >= 4) %>%
  select(-n)

library(tidytext)

tfidf_table <- data_tokens %>%
  count(period, word, sort = TRUE) %>%
  bind_tf_idf(word, period, n)

top_words <- tfidf_table %>%
  group_by(period) %>%
  slice_max(tf_idf, n = 5) %>%
  arrange(period, desc(tf_idf))

top_words
