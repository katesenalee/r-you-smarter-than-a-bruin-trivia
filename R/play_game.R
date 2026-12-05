play_game <- function() {
  # setup the game
  
  # welcome message
  cat("==========================================\n")
  cat("   Welcome to R You Smarter Than a Bruin?\n")
  cat("==========================================\n")
  cat("Answer UCLA trivia across 5 categories!\n")
  cat("- On your turn, pick a category and a point value.\n")
  cat("- Answer by typing a, b, c or d.\n")
  cat("- Get it right to earn the points.\n")
  cat("- Type quit at any point to end the game early.\n")
  cat("- The player with the most points wins!\n\n")
  
  # load questions
  questions <- load_questions()
  # setup players and scores 
  scores <- setup_players()
  # setup the 5x5 matrix with no used questions
  tracker <- matrix(FALSE, nrow = 5, ncol = 5)
  # set the default current player 
  current_player <- 1
  
  # track whether a player ended the game early
  quit_early <- FALSE
  
  # main loop
  
  # while not all squares are used, the game continues
  while(!all(tracker) && !quit_early) {
    # pull player name 
    player_name <- names(scores)[current_player]
    
    # print player turn message
    cat(player_name, "'s turn!\n\n", sep = "")
    
    # show the board and the scores 
    show_board(tracker)
    show_scores(scores)
    
    # ask the question, save as result
    result <- ask_question(questions, tracker)
    
    # handle a quit request from the player
    if (isTRUE(result$quit)) {
      # ask the player to confirm until they type "y" for yes or "n" for no
      confirm <- ""
      while (!(confirm %in% c("y", "n"))) {
        confirm <- tolower(trimws(readline("End the game early? (y/n): ")))
      }
      # end the game if they confirmed
      if (confirm == "y") {
        quit_early <- TRUE
        break
      }
      # if not, start this player's turn over
      next
    }

    
    # mark the result as TRUE on the board
    tracker[result$row, result$col] <- TRUE
    
    # check if player is right/wrong
    correct <- check_answer(result$response, result$answer)
    
    if (correct) {
      cat("Correct! ", "+", result$points, " points.\n", sep = "")
    } else {
      cat("Incorrect :( The correct answer was (", result$answer, "). +0 points.\n", sep = "")
    }
    # print fun fact
    cat("\n", result$explanation, "\n\n", sep = "")
    
    # update score
    scores <- update_scores(scores, player_name, result$points, correct)
    
    # switch player, make sure number of players is not exceeded
    current_player <- current_player %% length(scores) + 1
  }
  
  # game finish
  
  # announce game over
  if (quit_early) {
    cat("\nGame ended early :( Here are the final results.\n")
  } else {
    cat("\nGame over! All questions have been answered.\n")
  }
  
  # save final scores
  final_scores <- sort(scores, decreasing = TRUE)
  
  # check for tie, print winner
  if (final_scores[1] == final_scores[2]) {
    # find winners
    winners <- names(final_scores)[final_scores == final_scores[1]]
    
    # winner names for print message
    winner_names <- paste0(paste(winners[-length(winners)], collapse = ", "), " and ", winners[length(winners)])
    
    # find next player after tie
    next_place <- length(winners) + 1
    
    cat("\n", winner_names, " are the winners with ", final_scores[1], " points!\n\n", sep = "")
  } else {
    # set next place to player after winner
    next_place <- 2
    
    cat("\n", names(final_scores)[1], " is the winner with ", final_scores[1], " points!\n\n", sep = "")
  }
  
  # print remaining scores
  if (next_place <= length(final_scores)) {
    for (i in next_place:length(final_scores)) {
      cat(i, ". ", names(final_scores)[i], ": ", final_scores[i], " points.\n" , sep = "")
    }
  }
}