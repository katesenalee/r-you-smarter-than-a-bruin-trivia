# asks for user input on number of players and returns players and their starting scores

# use stringr package
library(stringr)

setup_players <- function() {
  # asks for user to enter a number of players between 2 and 5
  num_players <- as.integer(readline(prompt = "How many players (2-5)? "))
  
  # checks that the user's input is valid
  while (!(num_players %in% 2:5)) {
    num_players <- as.integer(readline(prompt = "Please enter a number of players between 2-5: "))
  }
  
  # declares scores vector of 0s
  scores <- rep(0, num_players)
  
  # loops through number of players
  for (i in 1:num_players) {
    # asks for player names, removes spaces, and capitalizes first letter(s)
    name <- str_to_title(trimws(readline(prompt = paste0("Enter a name for player ", i, ": "))))
    
    if (name %in% names(scores)) { # checks for duplicate names
      # counter for duplicates
      duplicate_count <- 2
      
      # while there are duplicates
      while (paste(name, duplicate_count) %in% names(scores)) {
        # increase duplicate count
        duplicate_count <- duplicate_count + 1
      }
      # assign a duplicate number 
      names(scores)[i] <- paste(name, duplicate_count)
      
      # prints duplicate message
      cat(paste0(name, " is taken. Player ", i, ": ", names(scores)[i], "\n"))
      
    } else if (name == "") { # checks for blank entries
        # assigns default name
        names(scores)[i] <- paste("Player", i)
        
        # tells the user that a default name was assigned
        cat("No name entered, default name assigned: Player", i, "\n")
      
    } else { # all other entries
      # assigns user input to player name
      names(scores)[i] <- name
      
      # tells the user the name has been assigned
      cat(paste0("Player ", i, ": ", names(scores)[i], "\n"))
    }
  }
  return(scores)
}

# Test
# scores <- setup_players()