# loads the trivia questions: the question bank has 3 questions for every
# square on the board, so this picks 1 of the 3 at random for each square

load_questions <- function(path = "question_bank.csv") {
  # stop if the file can't be found
  if (!file.exists(path)) {
    stop("Can't find the question bank: ", path)
  }
  
  # read in all 75 questions
  bank <- read.csv(path)
  
  # same order as the columns in show_board
  categories <- c("history", "sports", "locations", "food", "misc")
  point_values <- c(100, 200, 300, 400, 500)
  
  # start with nothing, then add one question for each square
  questions <- NULL
  
  for (category in categories) {
    for (points in point_values) {
      # the 3 questions for this square
      square <- bank[bank$category == category & bank$points == points, ]
      
      # pick one of them at random and add it to this game's questions
      pick <- sample(1:nrow(square), 1)
      questions <- rbind(questions, square[pick, ])
    }
  }
  
  # returns 25 questions, one for each square
  return(questions)
}

# test
# questions <- load_questions()
# nrow(questions)   # should be 25