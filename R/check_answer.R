# returns TRUE if the player's entered/typed letter matches the correct answer
check_answer <- function(user_input, correct_answer) {
  # counting missing/empty inputs as incorrect
  if (length(user_input) == 0 || is.na(user_input)) {
    return(FALSE)
  }
  # trimming spaces and lowercasing the inputs
  cleaned <- tolower(trimws(user_input))
  # accepting/taking only one letter a-d, optionally followed by ")" or "."
  if (!grepl("^[a-d][).]?$", cleaned)) {
    return(FALSE)
  }
  # keeping just the letter after trimming "irregular" inputs
  cleaned <- substr(cleaned, 1, 1)
  # cleaning the correct answer as well
  correct <- tolower(trimws(correct_answer))
  # returns TRUE if the letters match
  return(cleaned == correct)
}