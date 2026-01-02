# Clear workspace
rm(list = ls())

# -----------------------------
# Setup
# -----------------------------
# Set working directory where data and scripts are stored

## setwd()

load("01_data/reviews_final.RData")



# Load bing word lists
bing_neg <- readLines("01_data/raw/negative-words.txt")
bing_pos <- readLines("01_data/raw/positive-words.txt")

!grepl("^;", bing_neg)
# Clean negative word list
bing_neg <- bing_neg[!grepl("^;", bing_neg)]       # taking out the comments
bing_neg <- bing_neg[bing_neg != ""]               # Keeps only lines that are not empty
bing_neg <- tolower(bing_neg)                      # have them all in lowercase

# Clean positive word list
bing_pos <- bing_pos[!grepl("^;", bing_pos)]
bing_pos <- bing_pos[bing_pos != ""]
bing_pos <- tolower(bing_pos)




#    function for sentiment analysis based on bing! - it will:
#      1) take one review and check if it is not empty or NA
#      2) split it into words vector 
#      3) correct for "not", condition the word counting to it
#      4) count positive words
#      5) count negative words
#      6) compute one sentiment score
#      7) return that score
#      All inside the same function.





sentiment_bing <- function(review_text) {
  
  # Handle empty or missing reviews
  if (is.na(review_text) || review_text == "") return(NA)
  
  # Normalize case
  review_text <- tolower(review_text)
  
  # Tokenize review into words
  words <- unlist(strsplit(review_text, "\\s+"))
  
  # Initialize counters
  n_pos <- 0
  n_neg <- 0
  
  #  handling "not"
  i <- 1
  while (i <= length(words)) {
    w <- words[i]
    
    if (w == "not" && i < length(words)) {
      next_word <- words[i + 1]
      if (next_word %in% bing_pos) n_neg <- n_neg + 1    # "not" would change the meaning
      if (next_word %in% bing_neg) n_pos <- n_pos + 1
      i <- i + 2
    } else {
      if (w %in% bing_pos) n_pos <- n_pos + 1
      if (w %in% bing_neg) n_neg <- n_neg + 1
      i <- i + 1
    }
  }
  
  # Compute sentiment score
  if ((n_pos + n_neg) == 0) return(0)
  
  round((n_pos - n_neg) / (n_pos + n_neg), 2)
}



# Apply sentiment analysis to each review
sentiment_manual <- sapply(reviews_final$review, sentiment_bing)

# Add sentiment score to dataset
reviews_final$sentiment_manual <- sentiment_manual

reviews_final$sentiment_manual


save(reviews_final,
     file = "01_data/reviews_final_sentiment_manual.RData")

