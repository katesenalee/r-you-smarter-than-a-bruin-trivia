play_game <- function() {
  # setup the game
  
  # load questions
  questions <- load_questions()
  # setup players and scores 
  scores <- setup_players()
  # setup the 5x5 matrix with no used questions
  tracker <- matrix(FALSE, nrow = 5, ncol = 5)
  # set the default current player 
  current_player <- 1
  
  # main loop
  
  # while not all squares are used, the game continues
  while(!all(tracker)) {
    # pull player name 
    player_name <- names(scores)[current_player]
    
    # print player turn message
    cat(player_name, "'s turn!\n", sep = "")
    
    # show the board and the scores 
    show_board(tracker)
    show_scores(scores)
    
    # ask the question, save as result
    result <- ask_question(questions, tracker)
    
    # mark the result as TRUE on the board
    tracker[result$row, result$col] <- TRUE
    
    # switch player, make sure number of players is not exceeded
    current_player <- current_player %% length(scores) + 1
  }
  
  # game finish
}