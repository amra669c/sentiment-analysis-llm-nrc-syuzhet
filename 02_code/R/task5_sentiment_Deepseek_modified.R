# -------------------------------------------------
# Sentiment analysis with deepseek
# -------------------------------------------------

# This script performs sentiment analysis using an external LLM API.
# It is designed to be restart-safe, meaning it can resume after timeouts
# without losing previously computed results.


# -------------------------------------------------
# Clear workplace
# -------------------------------------------------
# Remove all existing objects to ensure a clean run
rm(list = ls())

# Load required libraries for parallel processing and API communication
library(parallel)
library(httr)
library(jsonlite)

# -----------------------------
# Setup
# -----------------------------
# Set working directory where data and scripts are stored
setwd("C:/Users/golna.GOLNAZ/Desktop/Hohenheim/Data Science/Assignment")

# Load pre-cleaned reviews dataset
load("01_data/reviews_final_sentiment_syuzhet.RData")

# Load the DeepSeek sentiment analysis function (provided by the course)
source("02_code/R/251201_sentiment_deepseek.R")

# Check that the sentiment function is available
exists("sentiment_deepseek")   # should return TRUE


# -----------------------------
# Select data
# -----------------------------
# Use only the most recent 1000 reviews to limit API load
# and reduce the risk of long execution times
reviews_llm <- tail(reviews_final, 1000)


# -------------------------------------------------
# EXTRA CLEANING FOR LLM / JSON SAFETY
# -------------------------------------------------
# This function ensures that text inputs are safe to send
# to a JSON-based API without causing parsing errors
clean_for_llm <- function(x) {
  # Enforce UTF-8 encoding to avoid invalid byte sequences
  x <- enc2utf8(x)
  
  # Remove invisible control characters
  x <- gsub("[[:cntrl:]]", "", x)
  
  # Replace double quotes to prevent malformed JSON strings
  x <- gsub('"', "'", x)
  
  # Remove line breaks and tabs to keep input on one line
  x <- gsub("[\r\n\t]", " ", x)
  
  # Remove leading and trailing whitespace
  trimws(x)
}

# Apply the LLM-safe cleaning function to all reviews
reviews_llm$review <- vapply(
  reviews_llm$review,
  clean_for_llm,
  character(1)
)
# -------------------------------------------------


# -------------------------------------------------
# FINAL INPUT VALIDATION (REQUIRED)
# -------------------------------------------------
# Remove reviews that are empty or NA after cleaning.
# Such reviews contain no semantic information and would
# cause logical errors inside the sentiment function.
valid_idx <- which(
  !is.na(reviews_llm$review) &
    nchar(trimws(reviews_llm$review)) > 0
)

reviews_llm <- reviews_llm[valid_idx, ]
# -------------------------------------------------


# -----------------------------
# Prepare batching
# -----------------------------
# Define batch size to control the number of API calls at once
batch_size <- 20

# Extract review text as a vector
reviews <- reviews_llm$review

# Total number of valid reviews to be processed
n <- length(reviews)


# -------------------------------------------------
# Resume logic (SAFE)
# -------------------------------------------------
# If partial results exist from a previous run, reload them
# so the analysis can resume after a crash or timeout

if (file.exists("sent_deepseek_partial.RData")) {
  load("sent_deepseek_partial.RData")
} else {
  # Otherwise, initialize an empty result list
  sent.deepseek <- vector("list", n)
}

# Determine the index from which processing should resume
# If no results exist yet, start from the first review
done_idx <- which(!sapply(sent.deepseek, is.null))
start_i <- if (length(done_idx) == 0) 1 else max(done_idx) + 1
# -------------------------------------------------


# -----------------------------
# Parallel setup
# -----------------------------
# Create a parallel cluster to speed up API calls
# (Number of cores is chosen by the user)
n.cores <- round(detectCores() / 2)
cl <- makeCluster(n.cores)

# Load required libraries on each worker node
clusterEvalQ(cl, {
  library(httr)
  library(jsonlite)
})

# Make the sentiment function available on all workers
clusterExport(cl, "sentiment_deepseek")


# -----------------------------
# Run in batches
# -----------------------------
# Process reviews batch by batch to control API load
for (i in seq(start_i, n, by = batch_size)) {
  
  # Determine indices for the current batch
  idx <- i:min(i + batch_size - 1, n)
  
  # Print progress information
  cat("Running batch:", idx[1], "to", idx[length(idx)], "\n")
  
  # Apply sentiment analysis in parallel for the current batch
  batch_res <- parLapply(
    cl,
    reviews[idx],
    sentiment_deepseek
  )
  
  # Store results in the main result list
  sent.deepseek[idx] <- batch_res
  
  # Save intermediate results after each batch
  # to avoid losing progress if execution stops unexpectedly
  save(sent.deepseek, file = "sent_deepseek_partial.RData")
  Sys.sleep(2)  # 2-second pause between batches to respects API rate limits
}

# -----------------------------
# Cleanup
# -----------------------------
# Stop the parallel cluster and release system resources
stopCluster(cl)

# Save the final sentiment results
save(sent.deepseek, file = "01_data/sent_deepseek_final.RData")


# -----------------------------
# Checks
# -----------------------------
# Check how many reviews have been successfully processed
sum(!sapply(sent.deepseek, is.null))

# Inspect the status of results (processed vs. unprocessed)
table(
  sapply(sent.deepseek, function(x) {
    if (is.null(x)) "NULL"
    else if (length(x) == 1 && is.na(x)) "NA"
    else "OK"
  })
)
load("01_data/sent_deepseek_final.RData")
