# The fields of a partial time, in the order its matrix holds them.
field_names <- c("year", "month", "day", "hour", "min", "sec", "tzhour")

# The fields of a partial time without the row names of the matrix that holds
# them, which differ with the way a value was made.
fields_of <- function(x) {
  m <- vctrs::field(x, "pttm_mat")
  rownames(m) <- NULL
  m
}

# A condition message as one line.  The package wraps its messages to the
# console width, so the line breaks fall where the width puts them.
one_line <- function(text) gsub("\\s+", " ", text)
