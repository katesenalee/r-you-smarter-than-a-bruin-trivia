# adding points to the player's score only if the answer is correct
update_scores <- function(scores, player, points, correct) {
  # adding points to the named player when they're correct
  if (correct) {
    scores[player] <- scores[player] + points
  }
  # returns the updated scores
  return(scores)
}