test_that("write_refs() works", {
  lines <- read_refs("testdata/eviatlas.txt")
  evi_ris <- write_refs(lines, format = "ris", write = FALSE)
  evi_bib <- write_refs(lines, format = "bib", write = FALSE)
  expect_equal(detect_parser(evi_ris), "parse_ris")
  expect_equal(detect_parser(evi_bib), "parse_bibtex")
  expect_true(any(grep("ER ", evi_ris, ignore.case = FALSE)))
})

# Fix for Issue #22
test_that("write_refs() successfully writes from a tibble", {
  df <-  read_refs("testdata/eviatlas.txt")
  write_refs(df, "TEST_TIBBLE.bib")
  expect_true(file.exists("TEST_TIBBLE.bib"))
  unlink("TEST_TIBBLE.bib")
})

# Fix for Issue #30
test_that("write_refs() formats FirstName LastName bibtex authors as LastName, FirstName in RIS", {
  bib_lines <- c(
    "@Manual{single,",
    "  title = {Single Author Package},",
    "  author = {Martin Westgate},",
    "  year = {2023}",
    "}",
    "@Manual{multi,",
    "  title = {synthesisr: Import, Assemble, and Deduplicate Bibliographic Datasets},",
    "  author = {Martin Westgate and Eliza Grames and Neal R. Haddaway and Johannes Diderik van der Waals and Martin Luther King Jr. and John Smith II and Martin Luther King III and John Smith IV},",
    "  year = {2023}",
    "}",
    "@Article{and_in_name,",
    "  title = {Penicillin},",
    "  author = {Alexander Fleming},",
    "  year = {1929}",
    "}"
  )
  tmp <- tempfile(fileext = ".bib")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(bib_lines, tmp)

  df <- read_refs(tmp)
  ris_from_df <- write_refs(df, format = "ris", write = FALSE)
  expect_true("AU  - Westgate, Martin" %in% ris_from_df)
  expect_true("AU  - Grames, Eliza" %in% ris_from_df)
  expect_true("AU  - Haddaway, Neal R." %in% ris_from_df)
  expect_true("AU  - van der Waals, Johannes Diderik" %in% ris_from_df)
  expect_true("AU  - King, Martin Luther, Jr." %in% ris_from_df)
  expect_true("AU  - Smith, John, II" %in% ris_from_df)
  expect_true("AU  - King, Martin Luther, III" %in% ris_from_df)
  expect_true("AU  - Smith, John, IV" %in% ris_from_df)
  expect_true("AU  - Fleming, Alexander" %in% ris_from_df)
  expect_false("AU  - Martin Westgate" %in% ris_from_df)

  bib_obj <- read_refs(tmp, return_df = FALSE)
  ris_from_bib <- write_refs(bib_obj, format = "ris", write = FALSE)
  expect_equal(ris_from_bib, ris_from_df)
})

test_that("write_refs() preserves existing RIS and LastName Initials author formats", {
  scopus_df <- read_refs("testdata/Scopus_bib_example.bib")
  scopus_ris <- write_refs(scopus_df, format = "ris", write = FALSE)
  expect_true("AU  - Li, W." %in% scopus_ris)
  expect_true("AU  - Dou, Z." %in% scopus_ris)

  evi_df <- read_refs("testdata/eviatlas.txt")
  evi_ris <- write_refs(evi_df, format = "ris", write = FALSE)
  expect_true("AU  - Haddaway, Neal R." %in% evi_ris)
  expect_true("AU  - Westgate, Martin J." %in% evi_ris)

  rsm_df <- read_refs("testdata/res_synth_methods.txt")
  rsm_ris <- write_refs(rsm_df, format = "ris", write = FALSE)
  expect_true("AU  - McGuinness LA" %in% rsm_ris)
  expect_true("AU  - Westgate MJ" %in% rsm_ris)

  corp_df <- tibble::tibble(
    author = c("{World Health Organization}", "Anonymous", "Smith II", "Westgate MJ Jr."),
    title = c("Report 1", "Report 2", "Report 3", "Report 4")
  )
  corp_ris <- write_refs(corp_df, format = "ris", write = FALSE)
  expect_true("AU  - {World Health Organization}" %in% corp_ris)
  expect_true("AU  - Anonymous" %in% corp_ris)
  expect_true("AU  - Smith II" %in% corp_ris)
  expect_true("AU  - Westgate MJ Jr." %in% corp_ris)
})
