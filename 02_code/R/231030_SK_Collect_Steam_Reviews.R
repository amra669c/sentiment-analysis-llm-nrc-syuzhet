#*******************************************************************************
#* Loop to collect more game reviews
#*
#*******************************************************************************
#*

# clear workspace
rm(list = ls())

# Set working directory to your Assignment folder
setwd("C:/Users/golna.GOLNAZ/Desktop/Hohenheim/Data Science/Assignment")
# Create required folders if they don't exist
dir.create("01_data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("02_code/R", recursive = TRUE, showWarnings = FALSE)
dir.create("03_report/graphs", recursive = TRUE, showWarnings = FALSE)


# load necessary packages
library(httr)
library(jsonlite)
install.packages("lubridate")
library(lubridate)

# gameid of Dota 2 - you can change it!
gameid = 255710


# Number of requests
n = 100

# create an empty data frame
game.rev <- data.frame() 


# establish the base path URL
rev.url1 = "https://store.steampowered.com/appreviews/"

# establish the URL extension
rev.url2 = "?json=1&filter=recent&num_per_page=100&cursor="


for (i in 1:n) {
  
  # create a conditional statement to assign initial query cursor to cursor=* only for i == 1
  if(i == 1){cursor = "*"} 
  
  # run the API query for batch i.
  rev.request <- GET(url = paste0(rev.url1, gameid, rev.url2, cursor))
  
  # convert query from Unicode to a string, save as tibble.
  reviews.raw <- content(rev.request, as = "text", encoding = "UTF-8")
  reviews.list <- fromJSON(reviews.raw)
  reviews <- reviews.list$reviews
  
  if(i == 1){
    revsummary <- reviews.list$query_summary
    save(revsummary, file = "01_data/raw/revsummary.RData")
  }
  
  # unnest data frame
  reviews <- do.call("data.frame", reviews)
  
  # # Having issues with 100 reviews per page. Running out of pages and function is aborting.
  # # Must design if/else statement to check if 'recommendationid' exists. If TRUE, continue with loop,
  # # If false, then break.
  if (('recommendationid' %in% names(reviews)) == TRUE) {
  
  reviews$recommendationid <- as.character(reviews$recommendationid)
  reviews$weighted_vote_score     <- as.numeric(reviews$weighted_vote_score)
  
  # convert Unix timestamp to date.time format.
  reviews$timestamp_created  <- as_datetime(reviews$timestamp_created)
  reviews$timestamp_updated  <- as_datetime(reviews$timestamp_updated)
  reviews$author.last_played <- as_datetime(reviews$author.last_played)
  
  
  # to request the next n reviews, need to extract a custom cursor that is provided within the previous request
  cursor <- fromJSON(content(rev.request, as = "text", encoding = "UTF-8"))$cursor
  
  
  # some cursors return characters that are not URL encoded. 
  # Must replace problem pagination "+" with correct character "%2B.
  cursor <- gsub('\\+','%2B', cursor)
  
  # check if the number of columns are the same
  if(i > 1 & ncol(game.rev) != ncol(reviews)){vars <- intersect(names(reviews),names(game.rev))
  game.rev <- game.rev[,names(game.rev)%in% vars]
  reviews <-reviews[,names(reviews)%in% vars]
  }
  
  game.rev <- rbind(game.rev, reviews)
  
  # if recommendationid does not exist in the data frame, then break.
  }else {



    print(paste0("No further recent reviews are available for App ID #",
                 as.character(gameid), ". Query ", as.character(i), " of ",
                 as.character(n), " aborted. No further queries possible."))

    break}
  
  # Printing status code.
  message(".", appendLF = FALSE) 
  Sys.sleep(time = 0.5)
  message(".", appendLF = FALSE) 
  Sys.sleep(time = 0.5)
  message(".", appendLF = FALSE) 
  Sys.sleep(time = 0.5)
  
} 

game.rev <- game.rev[duplicated(game.rev) == F, ]

save(game.rev, file = "01_data/raw/gamereviews.RData")

print(paste("Saved", nrow(game.rev), "reviews to 01_data/raw/gamereviews.RData"))


# See structure
str(game.rev) # Shows all columns and data types
names(game.rev)                  # Just column names
nrow(game.rev)                   # Number of reviews
head(game.rev, 5)                # First 5 rows
tail(game.rev, 5)                # Last 5 rows

# Key columns to check:
unique(game.rev$voted_up)        # TRUE/FALSE for positive/negative
summary(game.rev$votes_up)       # Helpfulness votes
summary(game.rev$votes_funny)    # Funny votes
range(game.rev$timestamp_created) # Date range of reviews

View(game.rev)          
View(revsummary)






#* Collect game details (REQUIRED for Step 4)
#* -------------------------------------------

details.url <- paste0(
  "https://store.steampowered.com/api/appdetails?appids=",
  gameid
)

details.raw <- httr::content(
  httr::GET(details.url),
  as = "text",
  encoding = "UTF-8"
)

details.list <- fromJSON(details.raw)
gamedetails <- details.list[[as.character(gameid)]]$data

save(gamedetails, file = "01_data/raw/gamedetails.RData")


View(gamedetails)


# Steam Charts API: top played games - top 100 games
#----------------------------------------------------
url <- "https://api.steampowered.com/ISteamChartsService/GetMostPlayedGames/v1/"

# request data
response <- GET(url)
raw_text <- httr::content(response, as = "text", encoding = "UTF-8")

parsed <- fromJSON(raw_text)

# extract top 100 games
top100 <- as.data.frame(parsed$response$ranks)

# save dataset
save(top100, file = "01_data/raw/top100.RData")

nrow(top100)





