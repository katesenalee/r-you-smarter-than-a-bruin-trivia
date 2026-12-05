# asks a question: the player picks a category and point value, then sees the
# question and its choices and types a letter
# typing quit at any prompt returns list(quit = TRUE)

ask_question <- function(questions, tracker) {
  # same order as the columns in show_board
  categories <- c("history", "sports", "locations", "food", "misc")
  point_values <- c("100", "200", "300", "400", "500")
  
  # keep asking until the player picks a square that hasn't been used yet
  taken <- TRUE
  while (taken) {
    # ask for a category until they type a real one (or quit)
    category <- tolower(trimws(readline("Pick a category (or type quit): ")))
    while (!(category %in% c(categories, "quit"))) {
      category <- tolower(trimws(readline("Not a category, try again: ")))
    }
    # end the game early if they typed quit
    if (category == "quit") {
      return(list(quit = TRUE))
    }
    
    # ask for a point value until they type a real one (or quit)
    points <- tolower(trimws(readline("Pick a point value (100-500): ")))
    while (!(points %in% c(point_values, "quit"))) {
      points <- tolower(trimws(readline("Pick 100, 200, 300, 400 or 500: ")))
    }
    # end the game early if they typed quit
    if (points == "quit") {
      return(list(quit = TRUE))
    }
    points <- as.numeric(points)
    
    # find this square on the board: row is the points, column is the category
    row <- points / 100
    col <- which(categories == category)
    
    # check the tracker to see if this square was already answered
    taken <- tracker[row, col]
    if (taken) {
      cat("That one's already been answered. Pick another.\n")
    }
  }
  
  # get the question for this square
  q <- questions[questions$category == category & questions$points == points, ]
  
  # show the question and the choices
  cat("\n", category, "for", points, "\n")
  cat(q$question, "\n")
  cat("a)", q$choice_a, "\n")
  cat("b)", q$choice_b, "\n")
  
  # true/false questions have no c or d
  if (q$choice_c == "") {
    allowed <- c("a", "b")
  } else {
    cat("c)", q$choice_c, "\n")
    cat("d)", q$choice_d, "\n")
    allowed <- c("a", "b", "c", "d")
  }
  
  # ask for a letter until they type one of the choices (or quit)
  response <- tolower(trimws(readline("Your answer: ")))
  while (!(response %in% c(allowed, "quit"))) {
    response <- tolower(trimws(readline("Type a letter from the choices: ")))
  }
  # end the game early if they typed quit
  if (response == "quit") {
    return(list(quit = TRUE))
  }
  
  # returns what the rest of the game needs
  return(list(
    row = row,                  # play_game_loop: tracker[row, col] <- TRUE
    col = col,
    points = points,            # update_scores adds these if correct
    response = response,        # check_answer compares these two letters
    answer = q$answer,
    explanation = q$response    # fun fact to show after answering
  ))
}

# test (run load_questions first)
# tracker <- matrix(F, nrow = 5, ncol = 5)
# result <- ask_question(questions, tracker)
# result
