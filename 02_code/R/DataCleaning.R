# Clear workspace
rm(list = ls())

# -----------------------------
# Setup
# -----------------------------
# Set working directory where data and scripts are stored

# setwd()


# Required packages: hunspell, wordcloud2, tm, stringr

library(stringr)
library(hunspell)
library(wordcloud2)
library(tm)




# Load the reviews
load("01_data/raw/gamereviews.RData")



# TASK 3: CLEANING
reviews.clean <- game.rev

# 1. Remove all non-ASCII characters
reviews.clean$review <- gsub("[^\x01-\x7F]", "", reviews.clean$review)

# 2. Remove links
reviews.clean$review <- gsub("https?://.+", "", reviews.clean$review)

# 3. Replace repeated letters (e.g., "soooo" -> "so")
reviews.clean$review <- gsub("(\\w)\\1{2,}", "\\1", reviews.clean$review)

# 4. Replace n't with not (CRITICAL for sentiment)
reviews.clean$review <- gsub("\\b(\\w+)n't\\b", "\\1 not", reviews.clean$review)

# 5. Remove numbers
reviews.clean$review <- gsub("[[:digit:]]", "", reviews.clean$review)

# 6. Remove punctuation
reviews.clean$review <- gsub("[[:punct:]]", " ", reviews.clean$review)

# 7. Remove newlines and extra spaces
reviews.clean$review <- gsub("\n", " ", reviews.clean$review)
reviews.clean$review <- gsub("^\\s+", "", reviews.clean$review)
reviews.clean$review <- gsub("\\s+$", "", reviews.clean$review)
reviews.clean$review <- gsub("[ |\t]+", " ", reviews.clean$review)

# 8. Remove very short reviews
reviews.clean$review[nchar(reviews.clean$review) < 2] <- ""

# 9. Spell checking (optional but good)
reviews.checked <- reviews.clean
reviews.checked$review <- sapply(reviews.checked$review, function(rev) {
  words <- str_split(rev, " ", simplify = TRUE)
  check.spell.us <- sapply(words, function(word) hunspell::hunspell_check(word, dict = c("en_US")))
  correct_words <- words[check.spell.us]
  str_c(correct_words, collapse = " ")
})

# 10. Convert to lowercase
reviews.checked$review <- tolower(reviews.checked$review)

# 11. Remove stopwords from REVIEWS (except "not") - NEW
remove_stopwords <- function(text) {
  words <- str_split(text, " ", simplify = TRUE)
  # Keep "not" but remove other stopwords
  stopwords_to_remove <- setdiff(stopwords("english"), "not")
  words <- words[!words %in% stopwords_to_remove]
  paste(words, collapse = " ")
}

reviews.checked$review <- sapply(reviews.checked$review, remove_stopwords)

# 12. Delete completely empty reviews
reviews.final <- reviews.checked[reviews.checked$review != "", ]

# 13. Rename to reviews_final (as assignment requires)
reviews_final <- reviews.final

# 14. Save to correct location
save(reviews_final, file = "01_data/reviews_final.RData")

cat("Cleaning complete!\n")
cat("Original reviews:", nrow(game.rev), "\n")
cat("Cleaned reviews:", nrow(reviews_final), "\n")
cat("Saved to: 01_data/reviews_final.RData\n")

# Create a vector with all words in the reviews
all.words <- unlist(str_split(reviews.final$review, " "))


# sort the words in alphabetical order
all.words <- sort(all.words)

# Keep only words with at least 3 letters or more
all.words.wo <- all.words[nchar(all.words) >= 3]

all.words <- unlist(str_extract_all(all.words, '\\w{3,}'))


# compute the frequence of each word
word.freq <- data.frame(table(all.words))

wordcloud2(data=word.freq, size=1.2,  minSize=3, 
           color = "random-light", backgroundColor = "black")

#
#* with Text Mining Package tm
#---------------------------------- 

# remove the filling words 
all.words.wof <- all.words[!(all.words %in% stopwords("english")[stopwords("english") != "not"])]

# compute word frequency
word.freq.wof <- data.frame(table(all.words.wof))

wordcloud2(data=word.freq.wof, size=1.2, minSize=3, color = "random-light", backgroundColor = "black")


# Wordcloud with word stem
#---------------------------------
word.stems <- unlist(hunspell_stem(all.words.wof))
word.freq.stems <- data.frame(table(word.stems))

wc_stem <- wordcloud2(
  data = word.freq.stems,
  size = 1.2,
  minSize = 3,
  color = "random-light",
  backgroundColor = "black"
)

htmlwidgets::saveWidget(
  wc_stem,
  file = "03_report/wordcloud_stemmed.html",
  selfcontained = TRUE
)