# .assertIdVector rejects empty, NA, or non-character ids

    Code
      .assertIdVector(character(0))
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

---

    Code
      .assertIdVector(c("a", NA))
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

---

    Code
      .assertIdVector(c("a", ""))
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

---

    Code
      .assertIdVector(1:3)
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

# .assertAuthoringFieldsNamed names the unnamed positions

    Code
      .assertAuthoringFieldsNamed(list("Rat"))
    Condition
      Error:
      ! Every field must be named.
      x No name on field 1.
      i Pass each field as `name = value`.

---

    Code
      .assertAuthoringFieldsNamed(list(species = "Rat", "UNKNOWN"))
    Condition
      Error:
      ! Every field must be named.
      x No name on field 2.
      i Pass each field as `name = value`.

# .assertSingleId says what an id must be for a value that is not one

    Code
      .assertSingleId(character(0), "addScenario", "scenario")
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

---

    Code
      .assertSingleId(notAnId, "addIndividual", "individual")
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

---

    Code
      .assertSingleId(record, "addScenario", "scenario")
    Condition
      Error:
      ! `id` must be a non-empty character vector with no NA or empty element.

# .assertSingleId names the function and the definition for several ids

    Code
      .assertSingleId(c("aciclovir_iv", "aciclovir_po"), "addScenario", "scenario")
    Condition
      Error:
      ! `id` must be a single id, but 2 were given.
      i `addScenario()` adds one scenario per call. Call it once for each scenario.

---

    Code
      .assertSingleId(c("healthy_adult", "renal_impaired", "elderly"),
      "setIndividual", "individual")
    Condition
      Error:
      ! `id` must be a single id, but 3 were given.
      i `setIndividual()` changes one individual per call. Call it once for each individual.

---

    Code
      .assertSingleId(records, "addScenario", "scenario")
    Condition
      Error:
      ! `id` must be a single id, but 2 were given.
      i `addScenario()` adds one scenario per call. Call it once for each scenario.

# .assertSingleValueFields names a field with several, no or a list of values

    Code
      .assertSingleValueFields(list(species = "Human", weight = c(73, 81)))
    Condition
      Error:
      ! `weight` must be a single value.
      x It has 2 values.

---

    Code
      .assertSingleValueFields(list(weight = numeric(0)))
    Condition
      Error:
      ! `weight` must be a single value.
      x It has 0 values.

---

    Code
      .assertSingleValueFields(list(gender = list("MALE")))
    Condition
      Error:
      ! `gender` must be a single value.
      x It is a list.

---

    Code
      .assertSingleValueFields(list(population = new.env()))
    Condition
      Error:
      ! `population` must be a single value.
      x It is an environment.

---

    Code
      .assertSingleValueFields(list(population = data.frame(weight = c(73, 81))))
    Condition
      Error:
      ! `population` must be a single value.
      x It is a data frame.

# .assertSingleValueFields lets the named fields hold several values

    Code
      .assertSingleValueFields(list(gender = c("MALE", "FEMALE"), parameterSets = c(
        "global", "aciclovir")), except = "parameterSets")
    Condition
      Error:
      ! `gender` must be a single value.
      x It has 2 values.

# .assertSingleValueFields does not skip a field without a name

    Code
      .assertSingleValueFields(list(species = "Human", c("MALE", "FEMALE")))
    Condition
      Error:
      ! Every field must be named.
      x No name on field 2.
      i Pass each field as `name = value`.

# an invalid overwrite names the add*() function in the error

    Code
      addParameterSet(project, "aciclovir", overwrite = NA)
    Condition
      Error in `addParameterSet()`:
      ! `overwrite` must be a single `TRUE` or `FALSE`.

