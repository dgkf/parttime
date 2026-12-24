test_that("the S3 methods of the package's internal generics are registered", {
  # a method that is only defined is found from inside the namespace and not
  # by a generic called from anywhere else
  registered <- asNamespace("parttime")[[".__S3MethodsTable__."]]
  methods <- c(
    "minimally_increment.matrix",
    "minimally_increment.partial_time",
    "includes.timespan"
  )
  for (method in methods) {
    expect_true(exists(method, envir = registered, inherits = FALSE), info = method)
  }
})
