test_that("canonicalize_logger_type() maps synonyms to canonical values", {
   type_synonyms <- tibble::tribble(
      ~type,   ~synonym,
      "Plat",  "Plat",
      "Plat",  "plat",
      "Plat",  "Platform",
      "Creek", "Creek",
      "Creek", "chan",
      "Baro",  "baro"
   )

   expect_equal(
      canonicalize_logger_type(
         c("plat", "Platform", "chan", "Plat"),
         type_synonyms
      ),
      c("Plat", "Plat", "Creek", "Plat")
   )
})

test_that("canonicalize_logger_type() errors on an unmapped value", {
   type_synonyms <- tibble::tribble(
      ~type,  ~synonym,
      "Plat", "Plat"
   )

   expect_error(
      canonicalize_logger_type(c("Plat", "mystery"), type_synonyms),
      "mystery"
   )
})
