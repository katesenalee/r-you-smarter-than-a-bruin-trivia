# displays scores in descending order proportional to length of names

show_scores <- function(scores) {
  # title name
  title <- " SCORES "
  
  # sort scores in descending order
  sorted_scores <- sort(scores, decreasing = TRUE)
  
  # determine the longest name 
  longest_name_length <- max(nchar(names(scores)))
  
  # pad names
  padded_names <- format(names(sorted_scores), width = longest_name_length)
  
  # determine longest score
  longest_score <- max(nchar(scores))
  
  # determine total width (+2 accounts for space and colon)
  total_width <- longest_name_length + 2 + longest_score
  
  # reassign total_width with longest of total_width and title
  total_width <- max(total_width, nchar(title))
  
  # total width - title length
  leftover <- total_width - nchar(title)
  
  # number of left dashes
  num_left_dashes <- leftover %/% 2
  
  # saves score lines 
  score_lines <- paste0(padded_names, ": ", sorted_scores)
  
  # prints formatted header and scores
  cat(strrep("-", num_left_dashes), title, strrep("-", leftover - num_left_dashes), "\n", sep = "")
  cat(score_lines, sep = "\n")
  cat(strrep("-", total_width), "\n")
}
