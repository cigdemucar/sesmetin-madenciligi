# UTF-8 ve Türkçe
options(encoding = "UTF-8")
Sys.setlocale("LC_ALL", "tr_TR.UTF-8")

# Kütüphaneler
library(tuneR)
library(seewave)
library(av)
library(signal)
library(tidyverse)
library(tidytext)
library(stringi)
library(wordcloud2)
library(RColorBrewer)
library(viridisLite)
library(dplyr)
library(tidytext)
library(stringi)


metin_vec <- tryCatch(
  readLines("sevmeyi_denemedin_metin.txt", encoding = "UTF-8", warn = FALSE),
  error = function(e)
    readLines("sevmeyi_denemedin_metin.txt", encoding = "CP1254", warn = FALSE)
)



stopwords_tr <- c(
  "ve","ile","bir","bu","da","de","ki","mi","mu","ne","gibi",
  "ama","fakat","çok","daha","ben","sana","seni","bana","beni",
  "olan","oldu","olsun","olmak","ya","bi"
)

metin_df <- tibble(text = metin_vec) %>%
  dplyr::filter(text != "") %>%   # 👈 özellikle dplyr::filter
  unnest_tokens(word, text) %>%
  mutate(word = stri_trans_tolower(word, locale = "tr")) %>%
  dplyr::filter(
    str_length(word) > 2,
    !word %in% stopwords_tr,
    !str_detect(word, "^[0-9]+$")
  )




kelime_frekans <- metin_df %>%
  count(word, sort = TRUE)

ggplot(kelime_frekans %>% slice_max(n, n = 15),
       aes(reorder(word, n), n)) +
  geom_col(fill = "#2ecc71") +
  coord_flip() +
  theme_minimal(base_size = 13) +
  labs(
    title = "En Sık Geçen Kelimeler",
    x = "Kelime",
    y = "Frekans"
  )



wordcloud2(
  data = kelime_frekans %>% dplyr::filter(n > 1),
  size = 0.6,
  shape = "heart",
  color = "random-dark",
  backgroundColor = "white"
)



trigram_df <- tibble(text = metin_vec) %>%
  filter(text != "") %>%
  unnest_tokens(trigram, text, token = "ngrams", n = 3) %>%
  separate(
    trigram,
    into = c("w1", "w2", "w3"),
    sep = " ",
    remove = TRUE,
    extra = "drop",
    fill = "right"
  ) %>%
  filter(
    !is.na(w1), !is.na(w2), !is.na(w3),
    !w1 %in% stopwords_tr,
    !w2 %in% stopwords_tr,
    !w3 %in% stopwords_tr
  ) %>%
  count(w1, w2, w3, sort = TRUE)

head(trigram_df, 10)



pozitif <- c("aşk","sev","sevmeyi","sevgi","umut","hayal","mutlu")
negatif <- c("gittim","edemedim","lanet","yalan","bitiremedim","kaldım","geçinemedim","denemedin")

duygu_df <- metin_df %>%
  mutate(duygu = case_when(
    word %in% pozitif ~ "Pozitif",
    word %in% negatif ~ "Negatif",
    TRUE ~ "Nötr"
  )) %>%
  count(duygu)

ggplot(duygu_df, aes(duygu, n, fill = duygu)) +
  geom_col(width = 0.6) +
  theme_minimal() +
  scale_fill_manual(values = c(
    "Pozitif" = "#2ecc71",
    "Negatif" = "#e74c3c",
    "Nötr"    = "#95a5a6"
  )) +
  labs(
    title = "Şarkı Sözlerinde Duygu Dağılımı",
    x = "Duygu",
    y = "Kelime Sayısı"
  )




