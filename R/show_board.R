# displays the board: takes in tracker with T/F values and prints the corresponding matrix

show_board <- function(tracker) {
  # standard board displaying all point values
  board <- matrix(
    c(
      "100", "200", "300", "400", "500",
      "100", "200", "300", "400", "500",
      "100", "200", "300", "400", "500",
      "100", "200", "300", "400", "500",
      "100", "200", "300", "400", "500"
    ),
    nrow = 5,
    ncol = 5
  )
  # check if value in tracker is T (question already answered), replace with ---
  board[tracker] <- "---"
  
  # set column names and hide row
  colnames(board) <- c("History", "Sports", "Locations", "Food", "Misc")
  rownames(board) <- rep("", 5)
  
  # center each column's values under its header
  headers <- colnames(board)
  for (i in 1:ncol(board)) {
    w <- max(nchar(c(headers[i], board[, i])))
    board[, i] <- format(board[, i], width = w, justify = "centre")
    headers[i] <- format(headers[i], width = w, justify = "centre")
  }
  colnames(board) <- headers
  
  # print the board without quotations + skip a line
  print(noquote(board))
  cat("\n")
}

# test matrix
# tracker <- matrix(F, nrow = 5, ncol = 5)
# show_board(tracker)
