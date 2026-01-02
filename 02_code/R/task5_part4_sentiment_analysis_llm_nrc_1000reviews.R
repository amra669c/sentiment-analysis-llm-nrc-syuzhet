graphics.off()
rm(list = ls())



# -----------------------------
# Setup
# -----------------------------
# Set working directory where data and scripts are stored


## setwd()


# =================================================
# Helper: extract LLM sentiment (defined ONCE)
# =================================================
get_llm_sentiment <- function(sent.deepseek) {
  sapply(sent.deepseek, function(x) {
    if (!is.list(x)) return(NA)
    if (is.numeric(x$sentiment)) return(x$sentiment)
    if (!is.null(x$sentiment$value)) return(as.numeric(x$sentiment$value))
    if (!is.null(x$sentiment$sentiment)) return(as.numeric(x$sentiment$sentiment))
    NA
  })
}

# =================================================
# Output path 
# =================================================
output_path <- "03_report/graphs"
dir.create(output_path, showWarnings = FALSE, recursive = TRUE)


# =================================================
# Load ALL data ONCE
# =================================================
load("01_data/sent_deepseek_final.RData")
load("01_data/reviews_final_sentiment_manual.RData")
load("01_data/reviews_final_sentiment_syuzhet.RData")

# =================================================
# Extract LLM sentiment ONCE
# =================================================
llm_sentiment <- get_llm_sentiment(sent.deepseek)

# =================================================
# Figure 1: LLM sentiment distribution
# =================================================
sentiment_scores <- llm_sentiment

mean(sentiment_scores, na.rm = TRUE)
median(sentiment_scores, na.rm = TRUE)
summary(sentiment_scores)

par(mar = c(5, 4, 4, 2) + 0.1)

hist(
  sentiment_scores,
  breaks = 30,
  freq = FALSE,
  col = "lightblue",
  border = "white",
  main = "Distribution of Sentiment Scores",
  xlab = "Sentiment score (-1 = negative, +1 = positive)"
)

lines(density(sentiment_scores, na.rm = TRUE), lwd = 2)

# =================================================
# Figure 2: Manual Bing vs LLM
# =================================================
manual_sentiment <- tail(
  reviews_final$sentiment_manual,
  length(llm_sentiment)
)

keep <- is.finite(manual_sentiment) & is.finite(llm_sentiment)

# pdf(file.path(output_path, "manual_vs_llm_density.pdf"), width = 7, height = 5)

par(mar = c(5, 5, 4, 2) + 0.1)

plot(
  density(manual_sentiment[keep]),
  col = "darkgray",
  lwd = 2,
  lty = 2,
  xlim = c(-1, 1),
  main = "Manual Bing vs LLM Sentiment",
  xlab = "Sentiment score",
  ylab = "Density"
)

lines(
  density(llm_sentiment[keep]),
  col = "black",
  lwd = 2,
  lty = 1
)

legend(
  "topleft",
  legend = c("Manual Bing", "LLM (DeepSeek)"),
  col = c("darkgray", "black"),
  lwd = 2,
  lty = c(2, 1),
  bty = "n"
)

# dev.off()

# =================================================
# Figure 3: syuzhet raw vs normalized
# =================================================
syuzhet_raw  <- reviews_final$sentiment_syuzhet
syuzhet_norm <- tanh(syuzhet_raw)

syuzhet_raw  <- syuzhet_raw[is.finite(syuzhet_raw)]
syuzhet_norm <- syuzhet_norm[is.finite(syuzhet_norm)]

# pdf(file.path(output_path, "syuzhet_raw_vs_normalized.pdf"),
#     width = 10, height = 4.5)

par(
  mfrow = c(1, 2),
  mar = c(4, 4, 3, 1) + 0.1
)

plot(
  density(syuzhet_raw),
  col = "darkgray",
  lwd = 2,
  main = "syuzhet Bing Sentiment (Raw)",
  xlab = "Raw sentiment score",
  ylab = "Density"
)

plot(
  density(syuzhet_norm),
  col = "black",
  lwd = 2,
  main = "syuzhet Bing Sentiment (Normalized)",
  xlab = "Normalized sentiment score (-1 to +1)",
  ylab = "Density",
  xlim = c(-1, 1)
)

par(mfrow = c(1, 1))

# dev.off()

# =================================================
# Figure 4: syuzhet (normalized) vs LLM
# =================================================
syuzhet_llm <- tanh(
  tail(reviews_final$sentiment_syuzhet, length(llm_sentiment))
)

keep <- is.finite(syuzhet_llm) & is.finite(llm_sentiment)

# pdf(file.path(output_path, "syuzhet_norm_vs_llm_density.pdf"),
#     width = 7, height = 5)

par(mar = c(5, 5, 4, 2) + 0.1)

plot(
  density(syuzhet_llm[keep]),
  col = "darkgray",
  lwd = 2,
  lty = 2,
  xlim = c(-1, 1),
  main = "syuzhet (Normalized) vs LLM Sentiment",
  xlab = "Sentiment score (-1 to +1)",
  ylab = "Density"
)

lines(
  density(llm_sentiment[keep]),
  col = "black",
  lwd = 2,
  lty = 1
)

legend(
  "topleft",
  legend = c("syuzhet (normalized)", "LLM (DeepSeek)"),
  col = c("darkgray", "black"),
  lwd = 2,
  lty = c(2, 1),
  bty = "n"
)

# dev.off()
#====================================================
# Figure 5: NRC vs LLM
# =================================================


nrc_sentiment <- tail(
  reviews_final$sentiment_nrc,
  length(llm_sentiment)
)

keep <- is.finite(nrc_sentiment) & is.finite(llm_sentiment)

#pdf(file.path(output_path, "nrc_vs_llm_density.pdf"),
#    width = 7, height = 5)

par(mar = c(5, 5, 4, 2) + 0.1)

plot(
  density(nrc_sentiment[keep]),
  col = "darkgray",
  lwd = 2,
  lty = 2,
  xlim = c(-1, 1),
  ylim = c(0, 1.5),
  main = "NRC Sentiment vs LLM Sentiment",
  xlab = "Sentiment score",
  ylab = "Density"
)

lines(
  density(llm_sentiment[keep]),
  col = "black",
  lwd = 2,
  lty = 1
)

legend(
  "topleft",
  legend = c("NRC sentiment", "LLM (DeepSeek)"),
  col = c("darkgray", "black"),
  lwd = 2,
  lty = c(2, 1),
  bty = "n"
)

#dev.off()


#====================================
# user recommendation
#===================================
# Align metadata to the same 1000 reviews
votes_up_llm <- tail(reviews_final$votes_up, length(llm_sentiment))
voted_up_llm <- tail(reviews_final$voted_up, length(llm_sentiment))


# Keep valid cases
keep <- is.finite(llm_sentiment) & is.finite(votes_up_llm)

# Create sentiment categories
sentiment_cat <- cut(
  llm_sentiment[keep],
  breaks = c(-Inf, -0.3, 0.3, Inf),
  labels = c("Negative", "Neutral", "Positive")
)

# Mean helpful votes per category
mean_votes <- tapply(votes_up_llm[keep], sentiment_cat, mean, na.rm = TRUE)

# Plot
par(mar = c(5, 4, 4, 2) + 0.1)

barplot(
  mean_votes,
  col = c("darkgray", "gray80", "black"),
  main = "Review Helpfulness by LLM Sentiment Category",
  xlab = "Sentiment category",
  ylab = "Mean helpful votes",
  ylim = c(0, max(mean_votes) * 1.2)
)


#===================================
# Sentiment and review helpfulness
#====================================

# Keep valid cases
keep <- is.finite(llm_sentiment) & !is.na(voted_up_llm)

par(mar = c(5, 5, 4, 2) + 0.1)

boxplot(
  llm_sentiment[keep] ~ voted_up_llm[keep],
  names = c("Not recommended", "Recommended"),
  col = c("lightgray", "darkgray"),
  main = "LLM Sentiment by User Recommendation",
  xlab = "User recommendation",
  ylab = "LLM sentiment score",
  ylim = c(-1, 1)
)

abline(h = 0, lty = 2, col = "gray40")




