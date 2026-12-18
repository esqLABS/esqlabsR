# It aborts when `value` has more than one element

    Code
      getIndexClosestToValue(value = value, array = array, thresholdRel = 0.1)
    Condition
      Error in `ospsuite.utils::validateIsOfLength()`:
      ! Object should be of length 1, but is of length 2 instead.

# .assertFlag() refuses anything but a single TRUE or FALSE, naming the argument

    Code
      .assertFlag(NA, "copyAssets")
    Condition
      Error:
      ! `copyAssets` must be a single `TRUE` or `FALSE`.
    Code
      .assertFlag(c(TRUE, FALSE), "copyAssets")
    Condition
      Error:
      ! `copyAssets` must be a single `TRUE` or `FALSE`.
    Code
      .assertFlag("yes", "copyAssets")
    Condition
      Error:
      ! `copyAssets` must be a single `TRUE` or `FALSE`.

# .assertNotNA() refuses a value holding NA, naming the argument

    Code
      .assertNotNA(c(TRUE, NA), "steadyState")
    Condition
      Error:
      ! `steadyState` must not be `NA`.

