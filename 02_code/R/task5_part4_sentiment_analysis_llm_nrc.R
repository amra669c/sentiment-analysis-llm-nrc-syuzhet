# ---------------------------
# Clear workspace
# ---------------------------
rm(list = ls())
graphics.off()

# ---------------------------
# Set working directory
# ---------------------------
#setwd()

# ---------------------------------------------------------------------------
# Load data
# ---------------------------------------------------------------------------

# Load DeepSeek sentiment results
# NOTE: this file loads an object called "sentiment.ds"
load("01_data/sentiment_deepseek_255710.RData")

# Load reviews with manual and NRC sentiment
load("01_data/reviews_final_sentiment_manual.RData")
load("01_data/reviews_final_sentiment_syuzhet.RData")

# Rename DeepSeek object for clarity and consistency
sentiment_deepseek_255710 <- sentiment.ds
rm(sentiment.ds)

# ---------------------------------------------------------------------------
# 1) Merge DeepSeek sentiment with reviews
# ---------------------------------------------------------------------------

reviews_merged <- merge(
  reviews_final,
  sentiment_deepseek_255710,
  by = "recommendationid"
)

# ---------------------------------------------------------------------------
# 2) Summary statistics of LLM sentiment
# ---------------------------------------------------------------------------

summary(reviews_merged$sentiment)
sd(reviews_merged$sentiment, na.rm = TRUE)

# ---------------------------------------------------------------------------
# 3) Histogram of LLM sentiment scores
# ---------------------------------------------------------------------------

hist(
  reviews_merged$sentiment,
  breaks = 8,
  main   = "sentiment_LLM",
  xlab   = "Sentiment score (-1 to 1)",
  col    = "grey",
  xlim   = c(-1, 1),
  ylim   = c(0, 5000)
)

# ---------------------------------------------------------------------------
# 4) NRC dominant emotion vs LLM emotion
# ---------------------------------------------------------------------------

# NRC emotion columns
emotion_cols <- c(
  "anger", "anticipation", "disgust", "fear",
  "joy", "sadness", "surprise", "trust"
)

# Identify dominant NRC emotion per review
reviews_merged$nrc_emotion_dominant <- apply(
  reviews_merged[emotion_cols],
  1,
  function(x) {
    if (all(x == 0)) {
      NA_character_
    } else {
      emotion_cols[which.max(x)]
    }
  }
)

# Agreement between NRC dominant emotion and LLM emotion
reviews_merged$emotion_agree <- ifelse(
  is.na(reviews_merged$nrc_emotion_dominant) | is.na(reviews_merged$emotion),
  NA,
  reviews_merged$nrc_emotion_dominant == reviews_merged$emotion
)

mean(reviews_merged$emotion_agree, na.rm = TRUE)

# ---------------------------------------------------------------------------
# NRC emotion frequency plot
# ---------------------------------------------------------------------------

nrc_counts <- table(reviews_merged$nrc_emotion_dominant, useNA = "no")

barplot(
  nrc_counts,
  main = "Dominant emotions (NRC)",
  xlab = "Emotion",
  ylab = "Frequency",
  col  = "lightblue",
  las  = 2,
  ylim = c(0, 5000)
)


# Most frequent NRC emotion
sum(reviews_merged$nrc_emotion_dominant == "anticipation", na.rm = TRUE)

# ---------------------------------------------------------------------------
# LLM emotion frequency
# ---------------------------------------------------------------------------

# Extract first emotion from LLM emotion list
reviews_merged$emotion_LLM <- vapply(
  reviews_merged$emotions,
  function(x) {
    if (is.null(x) || length(x) == 0) NA_character_
    else as.character(x)[1]
  },
  FUN.VALUE = character(1)
)

llm_counts <- table(reviews_merged$emotion_LLM, useNA = "no")


plot_llm_emotions <- function() {
  par(mar = c(8, 6, 4, 2))
  
  barplot(
    llm_counts,
    main = "Emotions (LLM)",
    xlab = "",
    ylab = "",
    col  = "lightgreen",
    las  = 2,
    ylim = c(0, 5000)
  )
  
  mtext("Emotion",   side = 1, line = 6)
  mtext("Frequency", side = 2, line = 5)
  
  par(mar = c(5, 4, 4, 2))
}


plot_llm_emotions()


# Most frequent LLM emotion
sum(reviews_merged$emotion_LLM == "joy", na.rm = TRUE)

# ---------------------------------------------------------------------------
# 5) Sentiment vs voted_up
# ---------------------------------------------------------------------------

# Mean sentiment by voted_up
tapply(
  reviews_merged$sentiment,
  reviews_merged$voted_up,
  mean,
  na.rm = TRUE
)

# Median sentiment by voted_up
tapply(
  reviews_merged$sentiment,
  reviews_merged$voted_up,
  median,
  na.rm = TRUE
)

# Boxplot of sentiment by voted_up
boxplot(
  sentiment ~ voted_up,
  data = reviews_merged,
  main = "sentiment_LLM scores",
  ylab = "Sentiment score"
)

# Add mean points
means_LLM <- tapply(
  reviews_merged$sentiment,
  reviews_merged$voted_up,
  mean,
  na.rm = TRUE
)

points(
  x = 1:2,
  y = means_LLM,
  col = "red",
  pch = 19
)


# ---------------------------------------------------------------------------
# 6) Extreme sentiment and helpfulness
# ---------------------------------------------------------------------------

# Absolute sentiment strength
reviews_merged$sentiment_LLM_extreme <- abs(reviews_merged$sentiment)

# Correlation between helpfulness and sentiment strength
cor(
  reviews_merged$votes_up,
  reviews_merged$sentiment_LLM_extreme,
  use    = "complete.obs",
  method = "pearson"
)

# Define extreme sentiment (> |0.9|)
reviews_merged$sentiment_LLM_extreme <- ifelse(
  abs(reviews_merged$sentiment) > 0.9, 1, 0
)

# Define helpful review
reviews_merged$helpful_dummy <- ifelse(
  reviews_merged$votes_up > 0, 1, 0
)

# Proportion table
tab_ext_help_LLM <- table(
  Extreme  = reviews_merged$sentiment_LLM_extreme,
  Helpful = reviews_merged$helpful_dummy
)

prop.table(tab_ext_help_LLM, margin = 1)

# ---------------------------------------------------------------------------
# 7) Time analysis
# ---------------------------------------------------------------------------

# Convert timestamp
reviews_merged$timestamp_created.y <- as.POSIXct(
  reviews_merged$timestamp_created.y,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Extract date
reviews_merged$date <- as.Date(reviews_merged$timestamp_created.y)

# Daily average sentiment
daily_sentiment_LLM <- aggregate(
  sentiment ~ date,
  data = reviews_merged,
  mean,
  na.rm = TRUE
)

# Plot sentiment over time
plot(
  daily_sentiment_LLM$date,
  daily_sentiment_LLM$sentiment,
  type = "l",
  xlab = "Date",
  ylab = "Average sentiment (LLM)",
  main = "Sentiment over time (daily averages)"
)

# Linear trend model
reviews_merged$time_num <- as.numeric(reviews_merged$timestamp_created.y)

model_trend_LLM <- lm(
  sentiment ~ time_num,
  data = reviews_merged
)

summary(model_trend_LLM)

# ---------------------------------------------------------------------------
# Plots used in the report (ggplot)
# ---------------------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(tidyr)

df_long <- data.frame(
  score = c(
    reviews_final$sentiment_manual,
    reviews_final$sentiment_nrc,
    reviews_merged$sentiment
  ),
  method = rep(
    c("Manual", "NRC", "LLM"),
    c(nrow(reviews_final), nrow(reviews_final), nrow(reviews_merged))
  )
)

p_density <- ggplot(df_long, aes(x = score, color = method)) +
  geom_density(size = 1.2) +
  scale_color_manual(values = c(
    "Manual" = "lightgreen",
    "NRC"    = "lightcoral",
    "LLM"    = "grey"
  )) +
  xlim(-1, 1) +
  labs(
    title = "Sentiment Distributions (Density Lines)",
    x = "Sentiment score (-1 to 1)",
    y = "Density"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

# show the plot
print(p_density)

# save the same plot
ggsave(
  filename = "03_report/graphs/density_sentiment_comparison.png",
  plot     = p_density,
  width    = 7,
  height   = 5,
  dpi      = 300
)

# ---------------------------------------------------------------------------
# Barplot: Emotion distribution comparison (LLM vs NRC)
# ---------------------------------------------------------------------------

emotion_df <- rbind(
  data.frame(
    emotion = names(llm_counts),
    count = as.numeric(llm_counts),
    method = "LLM"
  ),
  data.frame(
    emotion = names(nrc_counts),
    count = as.numeric(nrc_counts),
    method = "NRC"
  )
)

p_emotion <- ggplot(emotion_df, aes(x = reorder(emotion, count, FUN = mean),
                                    y = count,
                                    fill = method)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("LLM" = "lightgreen", "NRC" = "lightblue")) +
  coord_flip() +
  ylim(0, 6000) +
  labs(
    title = "Emotion Distribution Comparison",
    x = "Emotion",
    y = "Frequency",
    fill = "Method"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

# show
print(p_emotion)

# save
ggsave(
  "03_report/graphs/emotion_comparison.png",
  plot   = p_emotion,
  width  = 7,
  height = 5,
  dpi    = 300
)


# ---------------------------------------------------------------------------
# Prepare data for boxplot (LLM vs NRC by voted_up)
# ---------------------------------------------------------------------------

df_box <- bind_rows(
  
  # LLM sentiment (already in [-1, 1])
  reviews_merged %>%
    transmute(
      voted_up,
      sentiment_score = sentiment,
      method = "LLM"
    ),
  
  # NRC sentiment (tanh-normalized to [-1, 1])
  reviews_merged %>%
    transmute(
      voted_up,
      sentiment_score = sentiment_nrc_tanh,
      method = "NRC"
    )
)

# ---------------------------------------------------------------------------
# Boxplot
# ---------------------------------------------------------------------------

p_box <- ggplot(
  df_box,
  aes(x = voted_up, y = sentiment_score, fill = method)
) +
  geom_boxplot(
    alpha = 0.7,
    position = position_dodge(width = 0.8)
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 19,
    size = 3,
    color = "red",
    position = position_dodge(width = 0.8)
  ) +
  scale_fill_manual(
    values = c("LLM" = "lightblue", "NRC" = "lightcoral")
  ) +
  labs(
    x = "Voted Up",
    y = "Sentiment score (-1 to 1)",
    fill = "Method"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

# show plot
print(p_box)

ggsave(
  "03_report/graphs/sentiment_boxplot_LLM_NRC.png",
  plot = p_box,
  width = 7,
  height = 5,
  dpi = 300
)




