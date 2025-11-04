#install.packages("rvest", "tidyverse")
library(rvest, tidyverse)
library(lubridate)

ESPN_Link <- read_html("https://www.espn.com/nba/lines")

test_df <- ESPN_Link %>% html_node("Card__Content")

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

comp_df <- df3
comp_df$"Implied Probability" <- 0
comp_df$"Implied Edge" <- 0

for (x in 1:nrow(comp_df)) {
  moneyline <- comp_df[x, 4]
  impliedProbability <- comp_df[x, 10]
  
  if (moneyline > 0) {
    impliedProbability <- 100/(moneyline + 100)
  }
  else {
    impliedProbability <- (moneyline * -1)/((moneyline * -1) + 100)
  }
  comp_df[x,10] <- impliedProbability
  comp_df[x,11] <- (as.numeric(sub("%","",comp_df[x, 5]))/100) - impliedProbability
  #print(as.numeric(comp_df [x,5]))
}

write.table(comp_df, "Data/testdata.csv", append = TRUE, sep = ",", col.names = TRUE, row.names = FALSE)