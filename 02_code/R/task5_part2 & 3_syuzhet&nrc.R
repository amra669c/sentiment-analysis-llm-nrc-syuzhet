rm(list=ls())


# Requires the 'syuzhet' package
library(syuzhet)


# -----------------------------
# Setup
# -----------------------------
# Set working directory where data and scripts are stored

## setwd()

load("01_data/reviews_final_sentiment_manual.RData")

#-------------------------------------
##sentiment_syuzhet- method "bing"
#-------------------------------------

sentiment_syuzhet_bing <- get_sentiment(
  reviews_final$review,
  method = "bing"
)

# add it as a new column
reviews_final$sentiment_syuzhet <- sentiment_syuzhet_bing



summary(reviews_final$sentiment_manual)
summary(reviews_final$sentiment_syuzhet)


# The sentiment_manual is normalised and range between -1 and 1, but the score get form "syuzhet is not
# normalized and depends on the number of setiment words in the review



#### Normalization of "sentiment_syuzhet"####

# to make them to some extend comparable, we try to normalise the "sentiment_syuzhet" with tanh!!!
# it returns  values between -1 and 1

summary(tanh(reviews_final$sentiment_syuzhet))

# interestingly both methods indicate a clearly positive overall sentiment,
# but the syuzhet-based approach produces more moderate scores compared to the manual implementation.

reviews_final$sentiment_syuzhet_bing_tanh <- tanh(reviews_final$sentiment_syuzhet)

#-------------------------------------
##sentiment_syuzhet- method "nrc"
#------------------------------------

#Sentiment analysis

sentiment_nrc <- get_sentiment(
  reviews_final$review, 
  method = "nrc")

reviews_final$sentiment_nrc <- sentiment_nrc


#Emotion analysis

nrc_emotions <- get_nrc_sentiment(reviews_final$review)
reviews_final <- cbind(reviews_final, nrc_emotions)



summary(reviews_final$sentiment_nrc)

# The NRC sentiment shows that most reviews are neutral to slightly positive,
# with a few very enthusiastic reviews creating high values.
# Overall, the game is perceived positively, but the scores vary because
# NRC counts emotion words and depends on review length.

#-------------------------------------------
# Add a column containing the normalized nrc
#-------------------------------------------
reviews_final$sentiment_nrc_tanh <- tanh(reviews_final$sentiment_nrc)

# save the file
save(reviews_final,
     file = "01_data/reviews_final_sentiment_syuzhet.RData")










