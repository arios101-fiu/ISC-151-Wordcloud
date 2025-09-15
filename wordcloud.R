# https://www.sthda.com/english/wiki/text-mining-and-word-cloud-fundamentals-in-r-5-simple-steps-you-should-know
# https://www.rdocumentation.org/packages/SemNetCleaner/versions/1.3.4/topics/singularize

# Install
install.packages("tm")  # for text mining
install.packages("SnowballC") # for text stemming
install.packages("wordcloud") # word-cloud generator 
install.packages("RColorBrewer") # color palettes
# Load
library("tm")
library("SnowballC")
library("wordcloud")
library("RColorBrewer")

text = read.csv("wordcloud.csv")

docs <- Corpus(VectorSource(text))

toSpace <- content_transformer(function (x , pattern ) gsub(pattern, " ", x))
docs <- tm_map(docs, toSpace, ", \n")
docs <- tm_map(docs, toSpace, '"\n')
docs <- tm_map(docs, toSpace, "xa0")

inspect(docs)

singularize_transformer <- content_transformer(function(x) {
  pluralize::singularize(x)
})

# Apply the transformation to the corpus
docs <- tm_map(docs, singularize_transformer)

inspect(docs)

# Convert the text to lower case
docs <- tm_map(docs, content_transformer(tolower))
# Remove numbers
docs <- tm_map(docs, removeNumbers)
# Remove english common stopwords
docs <- tm_map(docs, removeWords, stopwords("english"))
# Remove your own stop word
# specify your stopwords as a character vector
docs <- tm_map(docs, removeWords, c("whether",
  "daisy", "emily", "alihan", "trishna", "mehnaz", "use", "will", "selvyn",
  "dr", "like", "can", "laura", "able", "way", "ways", "really", "one",
  "talk", "also", "agree", "make", "something", "just", "made", "behind"
)) 
# Remove punctuations
docs <- tm_map(docs, removePunctuation)
# Eliminate extra white spaces
docs <- tm_map(docs, stripWhitespace)
# Text stemming
# docs <- tm_map(docs, stemDocument)", x))

inspect(docs)

dtm <- TermDocumentMatrix(docs)
m <- as.matrix(dtm)
v <- sort(rowSums(m),decreasing=TRUE)
d <- data.frame(word = names(v),freq=v)
d[1,1] <- "Dr. Guertin"
d[142,1] <- "glomar challenger"
d[46,1] <- "deep sea"
d$word <- stringr::str_to_title(d$word)
d[50,1] <- "HMS Challenger"

write.csv(d, "wordcount.csv")

fiu_palette = c("#081E3F","#00B7D5", "#FFAE42", "#B6862C")

wordcloud(words = d$word, freq = d$freq, min.freq = 4,
          max.words=200, random.order=FALSE, rot.per=0.35, 
          colors=fiu_palette)

