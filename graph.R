install.packages(c("tidyverse", "tidytext", "readxl", "stringr", "textclean", "stopwords"))

library(tidyverse)
library(tidytext)
library(readxl)
library(stringr)
library(textclean)
library(stopwords)

df <- read_excel("quantumcomputing-2000-2025.xlsx")

df <- df %>%
  mutate(period = case_when(
    `Publication Year` >= 2000 & `Publication Year` <= 2004 ~ "2000-2004",
    `Publication Year` >= 2005 & `Publication Year` <= 2009 ~ "2005-2009",
    `Publication Year` >= 2010 & `Publication Year` <= 2014 ~ "2010-2014",
    `Publication Year` >= 2015 & `Publication Year` <= 2019 ~ "2015-2019",
    `Publication Year` >= 2020 & `Publication Year` <= 2024 ~ "2020-2024",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(period))

df <- df %>%
  mutate(text = paste(Title, Abstract, Keywords, sep = " "))

data_tokens <- df %>%
  select(period, text) %>%
  unnest_tokens(word, text) %>%
  
  # 숫자/특수문자 제거
  mutate(word = str_replace_all(word, "[^a-zA-Z]", "")) %>%
  
  # 짧은 단어 제거
  filter(nchar(word) > 2) %>%
  
  # 영어 불용어 제거
  filter(!word %in% stopwords("en"))

# 전체 빈도 계산
word_freq <- data_tokens %>%
  count(word, sort = TRUE)

# 4번 이상 등장 단어만 유지
valid_words <- word_freq %>%
  filter(n >= 10)

# rare word 제거
data_tokens <- data_tokens %>%
  filter(word %in% valid_words$word)

tfidf_table <- data_tokens %>%
  count(period, word, sort = TRUE) %>%
  bind_tf_idf(word, period, n)

top_words <- tfidf_table %>%
  group_by(period) %>%
  slice_max(tf_idf, n = 5) %>%
  ungroup() %>%
  arrange(period, desc(tf_idf))

top_words

library(ggplot2)

ggplot(top_words, aes(x = reorder_within(word, tf_idf, period),
                      y = tf_idf,
                      fill = period)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~period, scales = "free") +
  coord_flip() +
  scale_x_reordered() +
  theme_minimal()
