# A comparison that is settled, uncertain, settled the other way, missing and
# uncertain, with what possibly() and definitely() make of each.
subset_comparison <- function() {
  as.parttime(c("2019", "2020", "2021", NA, "2020-06-15")) < as.parttime("2020-06")
}

subset_expected <- function() {
  rbind(
    data.frame(raw = TRUE, possibly = TRUE, definitely = TRUE),
    data.frame(raw = NA, possibly = TRUE, definitely = FALSE),
    data.frame(raw = FALSE, possibly = FALSE, definitely = FALSE),
    data.frame(raw = NA, possibly = NA, definitely = NA),
    data.frame(raw = NA, possibly = TRUE, definitely = FALSE)
  )
}

subset_indices <- function() {
  list(
    "integer" = 1:2,
    "one integer" = 4L,
    "reordered and repeated" = c(5L, 2L, 2L, 1L),
    "logical" = c(TRUE, FALSE, TRUE, FALSE, TRUE),
    "recycled logical" = c(FALSE, TRUE),
    "negative" = -1L,
    "several negative" = c(-1L, -5L),
    "empty integer" = integer(0),
    "all dropped" = -(1:5),
    "all FALSE" = rep(FALSE, 5),
    "zero" = 0L
  )
}

test_that("the comparison being subset is what the cases say", {
  cmp <- subset_comparison()
  expected <- subset_expected()

  expect_identical(as.logical(cmp), expected$raw)
  expect_identical(possibly(cmp), expected$possibly)
  expect_identical(definitely(cmp), expected$definitely)
})

test_that("a subset of a comparison keeps its class and resolves as its elements do", {
  cmp <- subset_comparison()
  expected <- subset_expected()
  indices <- subset_indices()

  for (how in names(indices)) {
    i <- indices[[how]]
    sub <- cmp[i]

    expect_s3_class(sub, "partial_time_logical")
    expect_identical(as.logical(sub), expected$raw[i], info = how)
    expect_identical(possibly(sub), expected$possibly[i], info = how)
    expect_identical(definitely(sub), expected$definitely[i], info = how)
  }
})

test_that("a subset keeps the answers at every resolution of its elements", {
  cmp <- subset_comparison()
  by_field <- unname(attr(cmp, "pttm_lgl"))
  indices <- subset_indices()

  for (how in names(indices)) {
    i <- indices[[how]]
    sub <- cmp[i]

    expect_identical(
      unname(attr(sub, "pttm_lgl")),
      by_field[seq_along(cmp)[i], , drop = FALSE],
      info = how
    )
    expect_identical(possibly(sub, by = "month"), possibly(cmp, by = "month")[i], info = how)
    expect_identical(definitely(sub, by = "month"), definitely(cmp, by = "month")[i], info = how)
  }
})

test_that("an empty subset resolves to an empty logical", {
  empty <- subset_comparison()[integer(0)]

  expect_s3_class(empty, "partial_time_logical")
  expect_length(empty, 0L)
  expect_identical(as.logical(empty), logical(0))
  expect_identical(possibly(empty), logical(0))
  expect_identical(definitely(empty), logical(0))
})

test_that("a subset with no index is the whole comparison", {
  cmp <- subset_comparison()
  expect_identical(cmp[], cmp)
})

test_that("an index beyond the end or missing selects a missing comparison", {
  cmp <- subset_comparison()

  for (i in list(7L, NA_integer_, c(1L, 9L))) {
    sub <- cmp[i]
    expect_s3_class(sub, "partial_time_logical")
    expect_identical(as.logical(sub), as.logical(cmp)[i])
    expect_identical(possibly(sub), possibly(cmp)[i])
    expect_identical(definitely(sub), definitely(cmp)[i])
  }
})

test_that("a subset of an equality comparison resolves as its elements do", {
  x <- as.parttime(c("2019", "2019-03", NA, "2021"))
  cmp <- x == as.parttime("2019")

  expect_identical(as.logical(cmp), c(NA, NA, NA, FALSE))
  expect_identical(possibly(cmp[c(1L, 4L)]), c(TRUE, FALSE))
  expect_identical(definitely(cmp[c(1L, 4L)]), c(FALSE, FALSE))
  expect_identical(possibly(cmp[-3L]), c(TRUE, TRUE, FALSE))
  expect_identical(definitely(cmp[c(FALSE, FALSE, TRUE, TRUE)]), c(NA, FALSE))
})

test_that("head(), tail() and rev() of a comparison keep its class", {
  cmp <- subset_comparison()

  expect_identical(possibly(head(cmp, 2)), c(TRUE, TRUE))
  expect_identical(definitely(tail(cmp, 2)), c(NA, FALSE))
  expect_identical(definitely(rev(cmp)), c(FALSE, NA, FALSE, FALSE, TRUE))
})

assignment_message <- paste0(
  "A partial time comparison cannot be assigned into, because one value does ",
  "not give its answer at every resolution. Convert it with `possibly()`, ",
  "`definitely()` or `as.logical()` first."
)

test_that("assigning into a comparison with `[<-` stops, for every kind of index", {
  indices <- c(subset_indices(), list("beyond the end" = 7L))

  for (how in names(indices)) {
    cmp <- subset_comparison()
    expect_error(cmp[indices[[how]]] <- TRUE, assignment_message, fixed = TRUE, info = how)
  }

  cmp <- subset_comparison()
  expect_error(cmp[] <- FALSE, assignment_message, fixed = TRUE)
  expect_error(cmp[2] <- NA, assignment_message, fixed = TRUE)
  expect_error(cmp[is.na(cmp)] <- FALSE, assignment_message, fixed = TRUE)
  expect_error(cmp[1:2] <- cmp[2:1], assignment_message, fixed = TRUE)
})

test_that("assigning into a comparison with `[[<-` stops", {
  cmp <- subset_comparison()

  expect_error(cmp[[2]] <- TRUE, assignment_message, fixed = TRUE)
  expect_error(cmp[[1]] <- NA, assignment_message, fixed = TRUE)
  expect_error(cmp[[7]] <- FALSE, assignment_message, fixed = TRUE)
})

test_that("assigning into an empty or a one-element comparison stops too", {
  empty <- subset_comparison()[integer(0)]
  one <- subset_comparison()[1]

  expect_error(empty[1] <- TRUE, assignment_message, fixed = TRUE)
  expect_error(empty[[1]] <- TRUE, assignment_message, fixed = TRUE)
  expect_error(one[1] <- FALSE, assignment_message, fixed = TRUE)
  expect_error(one[[1]] <- FALSE, assignment_message, fixed = TRUE)
})

test_that("a refused assignment leaves the comparison as it was", {
  cmp <- subset_comparison()
  before <- cmp

  expect_error(cmp[2] <- TRUE, assignment_message, fixed = TRUE)
  expect_error(cmp[[2]] <- TRUE, assignment_message, fixed = TRUE)
  expect_identical(cmp, before)
  expect_identical(possibly(cmp), subset_expected()$possibly)
  expect_identical(definitely(cmp), subset_expected()$definitely)
})

test_that("ifelse() on a comparison stops, and answers once it is converted", {
  cmp <- subset_comparison()

  expect_error(ifelse(cmp, "before", "after"), assignment_message, fixed = TRUE)
  expect_identical(
    ifelse(as.logical(cmp), "before", "after"),
    c("before", NA, "after", NA, NA)
  )
  expect_identical(
    ifelse(possibly(cmp), "before", "after"),
    c("before", "before", "after", NA, "before")
  )
})

test_that("a converted comparison takes an assignment", {
  cmp <- subset_comparison()

  settled <- possibly(cmp)
  settled[2] <- FALSE
  expect_identical(settled, c(TRUE, FALSE, FALSE, NA, TRUE))

  plain <- as.logical(cmp)
  plain[[4]] <- TRUE
  expect_identical(plain, c(TRUE, NA, FALSE, TRUE, NA))

  certain <- definitely(cmp)
  certain[is.na(certain)] <- FALSE
  expect_identical(certain, c(TRUE, FALSE, FALSE, FALSE, FALSE))
})
