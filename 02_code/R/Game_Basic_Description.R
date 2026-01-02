# Clear workspace
rm(list = ls())

# -----------------------------
# Setup
# -----------------------------
# Set working directory where data and scripts are stored

## setwd()


# Load the Datasets
load("01_data/raw/gamedetails.RData")
load("01_data/raw/gamereviews.RData")
load("01_data/raw/revsummary.RData")
load("01_data/raw/top100.RData")

#-------------------------------------
# What is the name of your video game?
#-------------------------------------

names(gamedetails)
game_name <- gamedetails$name
game_name    # Cities: Skylines


#--------------------------------------------------------
# What is the game about? To which genre does it belong?
#-------------------------------------------------------

about_the_game <- gamedetails$about_the_game
about_the_game

#clean the content
about_clean <- gsub("<[^>]+>", " ", about_the_game)
about_clean
about_clean <- gsub("\\s+", " ", about_clean)
about_clean

about_the_game <- about_clean




#------------------------
# Who developed the game?
#------------------------
names(gamedetails)

developers <- gamedetails$developers
developers     #"Colossal Order"




#-------------------------------
# How many people own the game?
# How many reviews did you collect?
#------------------------------
# There is no owners variable here.
# Therefore, the exact number of people who own the game cannot be calculated.

# Total number of reviews written for the game on Steam (popularity indicator)
total_reviews_steam <- revsummary$total_reviews


# The game is not free, so users must purchase it to own it
gamedetails$is_free

# Number of reviews collected in this study
n_reviews_collected <- nrow(game.rev)


# Number of unique users who wrote a review in the collected dataset
# This is a lower-bound proxy for engaged owners,
# because not all owners write reviews.
n_unique_reviewers <- length(unique(game.rev$author.steamid))


#----------------------
# When was it released?
#----------------------
names(gamedetails)
gamedetails$release_date  # "10 Mar, 2015"




#----------------------------------------------------------------------------------
# When was the first review in your dataset written? When was the last one written?
#----------------------------------------------------------------------------------
str(game.rev)
names(game.rev)

#first review
first_review_date <- min(game.rev$timestamp_created)
first_review_date  # "2024-01-24 00:27:48 UTC"

# The last review
last_review_date <- max(game.rev$timestamp_created)
last_review_date   # "2025-12-12 19:47:42 UTC"



#------------------------------------------------------------------------------
# For how long have users who wrote a review played the game? How long did the
# users play the game before writing their review?
#-----------------------------------------------------------------------------
#### 1. playtime_at_review   
playtime_at_review  <- game.rev$author.playtime_at_review

summary(playtime_at_review)   # the data is skewed 
hist(playtime_at_review)      # therefore the visualization is not that informative so transforming
                              # the data would enhance it


# Log transformation
playtime_rev_log <- log1p(playtime_at_review)

hist(playtime_rev_log,
     breaks = "FD",
     main = "Playtime_at_Review (Log-transformed)",
     xlab = "Playtime (minutes, log scale)",
     xaxt = "n")

ticks_min <- c(10, 100, 1000, 10000, 100000)
ticks_log <- log1p(ticks_min)
axis(1, at = ticks_log, labels = ticks_min)
# most of the feedback received after 1000 to 10000 minutes playing the game



#### 2. playtime_forever

playtime_forever <- game.rev$author.playtime_forever

summary(playtime_forever)  # Median: 4051;  Mean: 14236 


hist(playtime_forever)  # clearly skewed data, so log transform would provide a better visualization

# Log transform
forever_playtime_log <- log1p(playtime_forever)

# Plot the transformed distribution
hist(forever_playtime_log, main = "Log-transformed total playtime",
     breaks = "FD", 
     xlab = "log(1 + playtime in minutes)",
     xaxt = "n")
ticks_min <- c(10, 100, 1000, 10000, 100000)
ticks_log <- log1p(ticks_min)
axis(1, at = ticks_log, labels = ticks_min)





#---------------------------------------------------------------------------------
# How many positive reviews are in your collected reviews? How many positive reviews
# are written for your game in total
#---------------------------------------------------------------------------------

summary(revsummary)
View(revsummary)

revsummary$total_reviews    # 97480
revsummary$total_positive   # 90689
revsummary$total_negative   # 6791
positive_reviews_collected <- sum(game.rev$voted_up == TRUE, na.rm = TRUE)
positive_reviews_collected  # 9075, Number of positive reviews in the collected dataset
