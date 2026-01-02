graphics.off()
rm(list = ls())

# =================================================
# Set working directory
# =================================================
setwd("C:/Users/golna.GOLNAZ/Desktop/Hohenheim/Data Science/Assignment")

# =================================================
# Load data (FULL DeepSeek)
# =================================================
load("01_data/sentiment_deepseek_255710.RData")
load("01_data/reviews_final_sentiment_manual.RData")
load("01_data/reviews_final_sentiment_syuzhet.RData")

# =================================================
# Extract LLM sentiment (CORRECT for this dataset)
# =================================================
llm_sentiment_all <- sentiment.ds$sentiment

# Sanity check
str(llm_sentiment_all)
summary(llm_sentiment_all)

# =================================================
# Figure 1: LLM sentiment distribution (ALL reviews)
# =================================================
sentiment_scores <- llm_sentiment_all

par(mar = c(5, 4, 4, 2) + 0.1)

hist(
  sentiment_scores,
  breaks = 30,
  freq = FALSE,
  col = "lightblue",
  border = "white",
  main = "Distribution of Sentiment Scores (All DeepSeek Reviews)",
  xlab = "Sentiment score (-1 = negative, +1 = positive)"
)

lines(
  density(sentiment_scores, na.rm = TRUE),
  lwd = 2
)

# =================================================
# Align data for comparisons
# =================================================
n_compare <- nrow(reviews_final)
llm_sentiment <- tail(llm_sentiment_all, n_compare)

# =================================================
# Figure 2: Manual Bing vs LLM
# =================================================
manual_sentiment <- reviews_final$sentiment_manual
keep <- is.finite(manual_sentiment) & is.finite(llm_sentiment)
sum(keep)
length(keep)

par(mar = c(5, 5, 4, 2) + 0.1)

plot(
  density(manual_sentiment[keep]),
  ylim = c(0, 4),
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
  lwd = 2
)

legend(
  "topleft",
  legend = c("Manual Bing", "LLM (DeepSeek)"),
  col = c("darkgray", "black"),
  lwd = 2,
  lty = c(2, 1),
  bty = "n"
)

# =================================================
# Figure 3: syuzhet 
# =================================================
syuzhet <- reviews_final$sentiment_syuzhet


par(mar = c(4, 4, 3, 1) + 0.1)

plot(
  density(syuzhet, na.rm = TRUE),
  col = "darkgray",
  lwd = 2,
  main = "syuzhet Bing Sentiment (Raw)",
  xlab = "Raw sentiment score",
  ylab = "Density"
)



# =================================================
# Figure 4: syuzhet vs LLM
# =================================================

par(mar = c(5, 5, 4, 2) + 0.1)

plot(
  density(syuzhet, na.rm = TRUE),
  ylim = c(0, 4),
  col = "darkgray",
  lwd = 2,
  lty = 2,
  xlim = c(-1, 1),
  main = "syuzhet vs LLM Sentiment",
  xlab = "Sentiment score (-1 to +1)",
  ylab = "Density"
)

lines(
  density(llm_sentiment),
  col = "black",
  lwd = 2
)

legend(
  "topleft",
  legend = c("syuzhet", "LLM (DeepSeek)"),
  col = c("darkgray", "black"),
  lwd = 2,
  lty = c(2, 1),
  bty = "n"
)

# =================================================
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
  ylim = c(0, 4),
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

dev.off()
