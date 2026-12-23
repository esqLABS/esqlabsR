# addIndividual aborts when the id already exists

    Code
      addIndividual(project, "indiv1", species = "Human", gender = "MALE")
    Condition
      Error in `addIndividual()`:
      ! Individual "indiv1" already exists.
      i Pass `overwrite = TRUE` to replace it.

# addIndividual rejects a non-logical overwrite passed through ...

    Code
      addIndividual(project, "newi", species = "Human", overwrite = "TRUE")
    Condition
      Error in `addIndividual()`:
      ! `overwrite` must be a single `TRUE` or `FALSE`.

# addIndividual aborts when gender is not a valid GenderInt token

    Code
      addIndividual(project, "newi", species = "Human", gender = "banana")
    Condition
      Error in `addIndividual()`:
      ! Cannot add individual "newi":
      x gender must be one of MALE, FEMALE, UNKNOWN

# addIndividual stops when several ids are given

    Code
      addIndividual(project, c("adult_female", "adult_male"), species = "Human",
      gender = "FEMALE")
    Condition
      Error in `addIndividual()`:
      ! `id` must be a single id, but 2 were given.
      i `addIndividual()` adds one individual per call. Call it once for each individual.

# addIndividual stops on a field passed without a name

    Code
      addIndividual(project, "adult_male", "Human", "MALE")
    Condition
      Error in `addIndividual()`:
      ! Every field must be named.
      x No name on field 2.
      i Pass each field as `name = value`.

# addIndividual refuses parameter sets it cannot resolve

    Code
      addIndividual(project, "adult_male", "Human", parameterSets = "ckd")
    Condition
      Error in `addIndividual()`:
      ! Parameter set "ckd" is not in the project.
      i Add it first with `addParameterSet()`.

---

    Code
      addIndividual(project, "adult_male", "Human", parameterSets = list(c("global",
        "aciclovir")))
    Condition
      Error in `addIndividual()`:
      ! `parameterSets` must be a character vector of set ids

# addIndividual refuses a list of protein ontogenies

    Code
      addIndividual(project, "adult_male_ontogeny", species = "Human",
        proteinOntogenies = list("CYP3A4:CYP3A4"))
    Condition
      Error in `addIndividual()`:
      ! `proteinOntogenies` must be a character vector of "Protein:Ontogeny" entries.
      x It is a list.
      i One entry per ontogeny, e.g. `c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")`, or the same pairs as one comma-joined string.

# setIndividual aborts on a non-existent individual

    Code
      setIndividual(project, "Ghost", weight = 80)
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `setIndividual()`:
      ! Individual "ghost" is not in the project.
      i Add it first with `addIndividual()`.

# setIndividual rejects an empty gender like addIndividual

    Code
      setIndividual(project, "indiv1", gender = "")
    Condition
      Error in `setIndividual()`:
      ! `gender` must be a non-empty string

# setIndividual rejects a gender that is not a valid GenderInt token

    Code
      setIndividual(project, "indiv1", gender = "banana")
    Condition
      Error in `setIndividual()`:
      ! `gender` must be one of "MALE", "FEMALE", and "UNKNOWN"

# setIndividual rejects a non-numeric weight like addIndividual

    Code
      setIndividual(project, "indiv1", weight = "80kg")
    Condition
      Error in `setIndividual()`:
      ! weight must be a single finite number

# setIndividual aborts on an undefined parameter set

    Code
      setIndividual(project, "indiv1", parameterSets = "Ghost")
    Condition
      Warning:
      Canonicalized 1 id to a safe form:
      * "Ghost" -> "ghost"
      Error in `setIndividual()`:
      ! Parameter set "ghost" is not in the project.
      i Add it first with `addParameterSet()`.

# setIndividual stops when several ids are given

    Code
      setIndividual(project, c("indiv1", "renal_impaired"), weight = 80)
    Condition
      Error in `setIndividual()`:
      ! `id` must be a single id, but 2 were given.
      i `setIndividual()` changes one individual per call. Call it once for each individual.

# setIndividual stops when a field has several values

    Code
      setIndividual(project, "indiv1", weight = c(80, 90))
    Condition
      Error in `setIndividual()`:
      ! `weight` must be a single value.
      x It has 2 values.

# setIndividual refuses ontogenies it cannot store

    Code
      setIndividual(project, "indiv1", proteinOntogenies = list("CYP3A4:CYP3A4"))
    Condition
      Error in `setIndividual()`:
      ! `proteinOntogenies` must be a character vector of "Protein:Ontogeny" entries.
      x It is a list.
      i One entry per ontogeny, e.g. `c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")`, or the same pairs as one comma-joined string.

---

    Code
      setIndividual(project, "indiv1", proteinOntogenies = ospsuite::MoleculeOntogeny$
        new(molecule = "CYP3A4", ontogeny = ospsuite::StandardOntogeny$CYP3A4))
    Condition
      Error in `setIndividual()`:
      ! `proteinOntogenies` must be a character vector of "Protein:Ontogeny" entries.
      x It is a <MoleculeOntogeny> object.
      i One entry per ontogeny, e.g. `c("CYP3A4:CYP3A4", "CYP2D6:CYP2C8")`, or the same pairs as one comma-joined string.

# setIndividual refuses a list for a single-value field

    Code
      setIndividual(project, "indiv1", weight = list(80))
    Condition
      Error in `setIndividual()`:
      ! `weight` must be a single value.
      x It is a list.

# setIndividual refuses parameter sets given as one list element

    Code
      setIndividual(project, "indiv1", parameterSets = list(c("global", "aciclovir")))
    Condition
      Error in `setIndividual()`:
      ! `parameterSets` must be a character vector of set ids

# setIndividual names a misspelled field and the allowed fields

    Code
      setIndividual(project, "indiv1", Weight = 80)
    Condition
      Error in `setIndividual()`:
      ! Cannot change individual "indiv1":
      x Unknown field: "Weight".
      i Allowed fields: "species", "population", "gender", "weight", "height", "age", "seed", "proteinOntogenies", and "parameterSets".

---

    Code
      setIndividual(project, "indiv1", wieght = c(70, 80))
    Condition
      Error in `setIndividual()`:
      ! Cannot change individual "indiv1":
      x Unknown field: "wieght".
      i Allowed fields: "species", "population", "gender", "weight", "height", "age", "seed", "proteinOntogenies", and "parameterSets".

---

    Code
      setIndividual(project, "indiv1", wieght = 70, hieght = 175)
    Condition
      Error in `setIndividual()`:
      ! Cannot change individual "indiv1":
      x Unknown fields: "wieght" and "hieght".
      i Allowed fields: "species", "population", "gender", "weight", "height", "age", "seed", "proteinOntogenies", and "parameterSets".

# setIndividual stops on a field without a name

    Code
      setIndividual(project, "indiv1", "Rat")
    Condition
      Error in `setIndividual()`:
      ! Every field must be named.
      x No name on field 1.
      i Pass each field as `name = value`.

# addIndividual stops when a field holds several values

    Code
      addIndividual(project, "adult", species = "Human", gender = c("MALE", "FEMALE"))
    Condition
      Error in `addIndividual()`:
      ! `gender` must be a single value.
      x It has 2 values.

# addIndividual names an unknown field even when it holds several values

    Code
      addIndividual(project, "adult", species = "Human", wieght = c(70, 80))
    Condition
      Error in `addIndividual()`:
      ! Cannot add individual "adult":
      x unknown fields: wieght. Allowed: species, population, gender, weight, height, age, seed, proteinOntogenies, parameterSets

# print.Individual renders the configured fields

    Code
      print(project$definitions$individuals[["indiv1"]])
    Output
      <Individual>
        * Species: Human
        * Population: European_ICRP_2002
        * Gender: MALE
        * Weight: 73
        * Height: 176
        * Age: 30
        * Seed: <empty string>
        * Parameter Sets: indiv1_default

# print.Individual renders a minimal individual

    Code
      print(project$definitions$individuals[["minimal"]])
    Output
      <Individual>
        * Species: Human
        * Population: <empty string>
        * Gender: MALE
        * Weight: <empty string>
        * Height: <empty string>
        * Age: <empty string>
        * Seed: <empty string>
        * Parameter Sets: <empty string>

# addIndividual aborts on a NaN numeric field

    Code
      addIndividual(project, "nanweight", "Human", weight = NaN)
    Condition
      Error in `addIndividual()`:
      ! Cannot add individual "nanweight":
      x weight must be a single finite number

# setIndividual aborts on a NaN numeric field and keeps the old value

    Code
      setIndividual(project, "keepweight", weight = NaN)
    Condition
      Error in `setIndividual()`:
      ! weight must be a single finite number

# addIndividual and setIndividual refuse a seed that is not a whole number

    Code
      addIndividual(project, "seeded_adult", species = "Human", gender = "MALE",
        seed = 1.5)
    Condition
      Error in `addIndividual()`:
      ! Cannot add individual "seeded_adult":
      x seed must be a whole number

---

    Code
      setIndividual(project, "indiv1", seed = 1e+10)
    Condition
      Error in `setIndividual()`:
      ! seed must be a whole number

