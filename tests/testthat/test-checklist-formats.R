legacy_checklist <- function() {
  data.frame(
    type_species = c(NA, NA),
    Species = c("Ablepharus alaicus", "Iguana iguana"),
    Author = c("ELPATJEVSKY 1901", "(LINNAEUS 1758)"),
    Subspecies = c(paste("Ablepharus alaicus kucenkoi NIKOLSKY 1902",
                        "Ablepharus alaicus alaicus ELPATJEVSKY 1901",
                        sep = "\n"), NA),
    order = c("Sauria", "Sauria"),
    Family = c("Scincidae", "Iguanidae"),
    changes = c(NA_character_, NA_character_),
    "sp#" = c(11256, 1), check.names = FALSE
  )
}

modern_checklist <- function() {
  data.frame(
    type_species = c(NA, NA),
    Species = c("Ablepharus alaicus", "Iguana iguana"),
    Author = c("ELPATJEVSKY", "(LINNAEUS)"),
    Year = c(1901, 1758),
    order = c("Sauria", "Sauria"),
    Family = c("Scincidae", "Iguanidae"),
    change = c(NA_character_, NA_character_),
    sp_id = c(11256, 1), photos_rdb = c(3, 10)
  )
}

test_that("legacy headers preserve subspecies and embedded years", {
  x <- clean_reptile_data(legacy_checklist())
  expect_equal(nrow(x), 3L)
  expect_equal(ncol(x), 13L)
  expect_equal(x$species_name_year, c("1901", "1901", "1758"))
  expect_equal(x$subspecies_name, c("kucenkoi", "alaicus", NA_character_))
  expect_equal(x$subspecies_year, c("1902", "1901", NA_character_))
  expect_equal(x$rdb_sp_id, c(11256, 11256, 1))
})

test_that("modern headers preserve years and mark unavailable subspecies", {
  x <- clean_reptile_data(modern_checklist())
  expect_equal(nrow(x), 2L)
  expect_equal(names(x), names(clean_reptile_data(legacy_checklist())))
  expect_equal(x$species_name_year, c("1901", "1758"))
  expect_equal(as.character(x$species_author), c("Elpatjevsky", "Linnaeus"))
  expect_equal(as.character(x$genus), c("Ablepharus", "Iguana"))
  expect_equal(as.character(x$epithet), c("alaicus", "iguana"))
  expect_equal(x$rdb_sp_id, c(11256, 1))
  for (column in c("subspecies_name", "subspecie_author_info",
                   "subspecies_name_author", "subspecies_year")) {
    expect_identical(x[[column]], rep(NA_character_, 2))
  }
})

test_that("column order and extra columns do not affect cleaning", {
  for (raw in list(legacy_checklist(), modern_checklist())) {
    expected <- clean_reptile_data(raw)
    raw$extra <- "ignored"
    expect_equal(clean_reptile_data(raw[rev(names(raw))]), expected)
  }
})

test_that("standardized input works without renaming", {
  raw <- modern_checklist()
  names(raw) <- tolower(names(raw))
  names(raw)[names(raw) == "sp_id"] <- "rdb_sp_id"
  expect_equal(clean_reptile_data(raw, rename_cols = FALSE),
               clean_reptile_data(modern_checklist()))
})

test_that("separate years take precedence with fallback to author", {
  raw <- legacy_checklist()
  raw$Year <- c("1903", NA_character_)
  x <- clean_reptile_data(raw)
  expect_equal(x$species_name_year, c("1903", "1903", "1758"))
})

test_that("incomplete and ambiguous schemas fail explicitly", {
  raw <- modern_checklist()
  raw$sp_id <- NULL
  expect_error(clean_reptile_data(raw), "Missing required columns: rdb_sp_id")
  raw <- legacy_checklist()
  raw$Subspecies <- NULL
  expect_error(clean_reptile_data(raw), "subspecies or year")
  raw <- modern_checklist()
  raw$rdb_sp_id <- raw$sp_id
  expect_error(clean_reptile_data(raw), "Duplicate column names")
})
