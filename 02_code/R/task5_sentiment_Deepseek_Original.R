# Clear workspace
rm(list = ls())

# Set working directory
setwd("C:/Users/golna.GOLNAZ/Desktop/Hohenheim/Data Science/Assignment")

# Load required libraries
library(parallel)
library(httr)
library(jsonlite)

# Load cleaned reviews
load("01_data/reviews_final_sentiment_syuzhet.RData")

# Load DeepSeek function (PROVIDED BY THE COURSE)
source("02_code/R/251201_sentiment_deepseek.R")

# Check that the function is loaded
exists("sentiment_deepseek")   # should return TRUE


# Use only the most recent 1000 reviews
reviews_llm <- tail(reviews_final, 1000)   


# -------------------------------------------------------------
# Parallel setup 
# it was tried several time but end up with error- timeout issues
# -------------------------------------------------------------

n.cores <- round(detectCores()/ 2)
cl <- makeCluster(n.cores)

clusterEvalQ(cl, {
   library(httr)
   library(jsonlite)
 })

sent.deepseek <- parLapply(
   cl,
   reviews_llm$review,
   sentiment_deepseek
 )

stopCluster(cl)



# Save results 
save(
  sent.deepseek,
  file = "01_data/sent_deepseek.RData"
)

cat("DeepSeek sentiment analysis completed.\n")

# View the function to check the prompt
print(sentiment_deepseek)
