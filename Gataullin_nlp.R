install.packages("tm")
install.packages("wordcloud")
install.packages("SnowballC")

library(tm)
library(wordcloud)
library(SnowballC)

review_text <- "Sneaky Fees!
Do you carefully read every word on your statement and every notice your bank every 
sent you? If you've missed one, Yoyodyne Bank is NOT the bank for you! Close all your 
accounts especially if you're going overseas!!"

corpus <- VCorpus(VectorSource(review_text))

corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
dtm <- DocumentTermMatrix(corpus) # тут обычная частота по умолчанию

dtm_matrix <- as.matrix(dtm)
print(dtm_matrix)

words_no_stop <- colnames(dtm)[as.vector(dtm[1, ]) > 0]
print(words_no_stop)

corpus_stem <- tm_map(corpus, stemDocument, language = "english")
dtm_stem <- DocumentTermMatrix(corpus_stem)
stemmed_words <- colnames(dtm_stem)[as.vector(dtm_stem[1, ]) > 0]
print(stemmed_words)





data("crude")

representative_words <- c("OPEC", "oil", "prices", "production", "meeting", 
                          "market", "demand", "analysts", "bpd", "quota")
doc <- crude[[2]]
# облако слов в необработанном корпусе
wordcloud(doc, max.words = 20)

crude_clean <- crude
crude_clean <- tm_map(crude_clean, content_transformer(tolower))
crude_clean <- tm_map(crude_clean, removePunctuation)
crude_clean <- tm_map(crude_clean, removeNumbers)
crude_clean <- tm_map(crude_clean, removeWords, stopwords("english"))
# облако слов после очистки
wordcloud(crude_clean[[2]], max.words = 20) # тут просто weightTf

dtm_tfidf <- DocumentTermMatrix(crude, control = list(weighting = weightTfIdf))
tfidf_matrix <- as.matrix(dtm_tfidf)
doc2_tfidf <- sort(tfidf_matrix[2,], decreasing = TRUE)[1:20]
# облако для топ 20 по значению tf-idf
wordcloud(names(doc2_tfidf), doc2_tfidf)

dtm_tfidf_clear <- DocumentTermMatrix(crude_clean, control = list(weighting = weightTfIdf))
tfidf_matrix_clear <- as.matrix(dtm_tfidf_clear)
doc2_tfidf_clear <- sort(tfidf_matrix_clear[2,], decreasing = TRUE)[1:20]
# облако для топ 20 очищенных по значению tf-idf 
wordcloud(names(doc2_tfidf_clear), doc2_tfidf_clear)

