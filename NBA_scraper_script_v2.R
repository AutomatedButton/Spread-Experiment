if(!require(rvest)) install.packages("rvest")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(googlesheets4)) install.packages("googlesheets4")
if(!require(googledrive)) install.packages("googledrive")
if(!require(r2r)) install.packages("r2r")

library(rvest, tidyverse)
#missing: googlesheets4
library(lubridate, googledrive)
library(r2r)

#NOTE: Dependent on r2r!
teamHash <- hashmap()
# I hate that there's probably a better way to do this, but I can't find it.
insert(teamHash, "Hawks", "Atlanta Hawks")
insert(teamHash, "Hornets", "Charlotte Hornets")
insert(teamHash, "Heat", "Miami Heat")
insert(teamHash, "Magic", "Orlando Magic")
insert(teamHash, "Wizards", "Washington Wizards")
insert(teamHash, "Bulls", "Chicago Bulls")
insert(teamHash, "Cavaliers", "Cleveland Cavaliers")
insert(teamHash, "Pistons", "Detroit Pistons")
insert(teamHash, "Pacers", "Indiana Pacers")
insert(teamHash, "Celtics", "Boston Celtics")
insert(teamHash, "Nets", "Brooklyn Nets")
insert(teamHash, "Knicks", "New York Knicks")
insert(teamHash, "ers", "Philadelphia 76ers")
insert(teamHash, "Raptors", "Toronto Raptors")
insert(teamHash, "Mavericks", "Dallas Mavericks")
insert(teamHash, "Rockets", "Houston Rockets")
insert(teamHash, "Grizzlies", "Memphis Grizzlies")
insert(teamHash, "Pelicans", "New Orleans Pelicans")
insert(teamHash, "Spurs", "San Antonio Spurs")
insert(teamHash, "Warriors", "Golden State Warriors")
insert(teamHash, "Clippers", "LA Clippers")
insert(teamHash, "Lakers", "Los Angeles Lakers")
insert(teamHash, "Suns", "Phoenix Suns")
insert(teamHash, "Kings", "Sacramento Kings")
insert(teamHash, "Nuggets", "Denver Nuggets")
insert(teamHash, "Timberwolves", "Minnesota Timberwolves")
insert(teamHash, "Thunder", "Oklahoma City Thunder")
insert(teamHash, "Trail Blazers", "Portland Trail Blazers")
insert(teamHash, "Jazz", "Utah Jazz")


ESPN_Link <- read_html("https://www.espn.com/nba/lines")
Vegas_Insider_Link <- read_html("https://www.vegasinsider.com/nba/odds/las-vegas/")

test_df <- ESPN_Link %>% html_node("Card__Content")


#Testing Vegas Insider Scraping
Vegas_df <- Vegas_Insider_Link %>% html_nodes(".odds-table-moneyline--0") %>% html_table()
Vegas_df <- as.data.frame(Vegas_df)
#print"(Vegas_df)

Vegas_df_pruned <- dplyr::filter(Vegas_df, !((Vegas_df$X2 == "") | (grepl("Matchup", Vegas_df$X2))))
Vegas_df_pruned <- subset.data.frame(Vegas_df_pruned, select = -c(X2, X11, X12))



#Renaming the columns, not future proofed, would love to see if it could be
colnames(Vegas_df_pruned) <- c("Team", "Bet365", "FanDuel", "BetMGM", "Caesar's Sportsbook", "PointsBet", "DraftKings", "Hard Rock Bet", "BetRivers")

#Need to think of a better name for the Dataframe later
Vegas_df_3 <- subset.data.frame(Vegas_df_pruned, select = c(Team))
Vegas_df_3$Team <- gsub("([0-9]+)", "", Vegas_df_3$Team)
Vegas_df_3$Team <- substr(Vegas_df_3$Team, 2, 30)


Vegas_df_pruned <- subset.data.frame(Vegas_df_pruned, select = -c(Team))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub(" ", "", x))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("\\+", "", x))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("even", 100, x))

#Some might call 4 of these next 6 lines stupid, or overkill, or both.
#They might be correct.
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("-10000", "minus ten thousand", x))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("-1000", "minus one thousand", x))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("-100", 100, x))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("minus ten thousand", -10000, x))
Vegas_df_pruned <- apply(Vegas_df_pruned, 2, function(x) gsub("minus one thousand", -1000, x))

Vegas_df_3 <- cbind(Vegas_df_3, Vegas_df_pruned)

#Fucking around with Vegas_df_3 data manipulation
Vegas_df_4 <- subset.data.frame(Vegas_df_3, select = c(Team))


Vegas_df_4$"Best Odds" <- NA
Vegas_df_4$Sportsbook <- NA

temp_df <- subset.data.frame(Vegas_df_3, select = -c(Team))

Vegas_df_4$"Best Odds" <- apply(temp_df, 1, function(x) max(x))
Vegas_df_4$Sportsbook <- apply(temp_df, 1, function(x) colnames(temp_df)[which.max(x)])
Vegas_df_4$Team <- trimws(Vegas_df_4$Team, "l")
Vegas_df_4$Team <- mapply(function(x) query(teamHash, x), Vegas_df_4$Team)

#Actual scraping 
df <- ESPN_Link %>% html_nodes(".margin-date") %>% html_nodes(".Table") %>% html_table()
dates <- ESPN_Link %>% html_nodes(".margin-subtitle") %>% html_text()
dates <- lapply(dates, function(x) sub('.*, ', '', x))
dates <- lapply(dates, function(x) as.character.POSIXt(strptime(x, format = "%B %d")))


lastTime <- as.character.POSIXt(strptime("12:00 AM", format = "%I:%M %p"))
isCurrentDate <- TRUE 
currentTime <- Sys.time()


#Resetting df2
df2 <- NULL

# Long ass line so quick helper to make it look clean, also want to expand this
# function
clean_date <- function(dateString) {
  
  dateString <- as.character.POSIXt(strptime(dateString, format = "%I:%M %p"))
  #print(as.numeric(difftime(lastTime, dateString, units = "hours")))
  if (as.numeric(difftime(currentTime, dateString)) < 0) {
    # Create new flag
  }
  
  if (as.numeric(difftime(lastTime, dateString)) > 0) {
    isCurrentDate <<- FALSE
  }
  
  lastTime <<- dateString
  #print(lastTime)
  return(dateString)
}

next_date <- function(dateString, newDate) {
  
  if (as.numeric(difftime(lastTime, dateString)) < 0) {
    
  }
}

#It's so inefficient but who cares?
#I wish I could get map or foldl/r working on this bit
for (val in 1:length(df)) {
  df[[val]]$"Game Time" <- clean_date(colnames(df[[val]])[1])
  df[[val]]$"Opponent" <- ""
  df[[val]]$"Location" <- "Home"
  df[[val]][1,8] <- "Away"
  df[[val]][1,7] <- df[[val]][2,1]
  df[[val]][2,7] <- df[[val]][1,1]
  colnames(df[[val]])[1] <- "Team"
  
  if (isCurrentDate) {
    df2 <- rbind(x=df[[val]],y= df2)
  }
}

df2$"Time of Collection" <- currentTime

#Filtering out game's without lines, Needs further testing
df3 <- dplyr::filter(df2, !(df2$ML == "--"))
#print(df3)


df3 <- na.omit(df2)

# TODO: Merge Vegas_df_4 with comp_df by team name, also compare ESPN BET's line
#       with whatever non-ESPN BET line was the best from Vegas Insider
combined_df <- merge.data.frame(df3, Vegas_df_4, by.x = 'Team')

line_determiner <- function(combined_row) {
  espn_odds <- combined_row[4]
  other_odds <- combined_row[10]
  sportsbook <- combined_row[11]
  best_line <- max(espn_odds, other_odds)
  #print(espn_odds, other_odds, sportsbook)
  
  if(espn_odds >= other_odds) {
    combined_row[10] <- espn_odds
    combined_row[11] <- "ESPN Bet"
  }
  
  return(combined_row)
}

combined_df <- apply(combined_df, 1, function(x) line_determiner(x))
combined_df <- as.data.frame(t(combined_df))
#class(combined_df$`Best Odds`) = "Numberic"
combined_df <- subset.data.frame(combined_df, select = -c(ML))

#Working with implied edge calculations
combined_df$"Implied Probability" <- 0
combined_df$"Implied Edge" <- 0

for (x in 1:nrow(combined_df)) {
  moneyline <- as.numeric(combined_df[x, 9])
  impliedProbability <- combined_df[x, 11]
  
  if (moneyline > 0) {
    impliedProbability <- 100/(moneyline + 100)
  }
  else {
    impliedProbability <- (moneyline * -1)/((moneyline * -1) + 100)
  }
  combined_df[x,11] <- impliedProbability
  combined_df[x,12] <- (as.numeric(sub("%","",combined_df[x, 4]))/100) - impliedProbability
}

#Writing comp_df to a csv file, final step in data collection

#To start with, you need to set col.names to TRUE so that the row names appear in the file
#write.table(combined_df, "Data/data_v_2.csv", append = TRUE, sep = ",", col.names = FALSE, row.names = FALSE)

