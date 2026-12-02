test_that("distribution omissions retain source identity and usable documents", {
  f <- document_fixture()
  entry <- extract_source(f$source, "fixture", "one", documentation_rights = "Synthetic fixture")
  original <- entry$documentation_corpus$documents[[1]]
  entry$maintainer_evidence <- list(author = "Optional fixture metadata", maintainer = "Fixture maintainer")
  policy <- list(schema_version = 1L, source_sha256 = list(original$source_sha256),
    metadata_sha256 = list(content_hash(entry$maintainer_evidence$author)))
  result <- apply_bundled_document_policy(list(entry), policy)[[1]]
  doc <- result$documentation_corpus$documents[[1]]
  expect_identical(doc$storage, "indexed_not_bundled")
  expect_identical(doc$source_sha256, original$source_sha256)
  expect_identical(doc$rights_basis, original$rights_basis)
  expect_null(doc$content)
  expect_null(doc$content_sha256)
  expect_null(result$maintainer_evidence$author)
  expect_identical(result$maintainer_evidence$maintainer, "Fixture maintainer")
  expect_identical(result$source_files, entry$source_files)
  expect_true(validate_document_corpus(result$documentation_corpus))
  expect_equal(result$documentation_corpus$coverage$stored, entry$documentation_corpus$coverage$stored - 1L)
  expect_identical(apply_bundled_document_policy(list(result), policy)[[1]], result)
})

test_that("invalid distribution policy cannot be applied", {
  expect_error(apply_bundled_document_policy(list(), list(schema_version = 2L)),
    class = "cttir_catalog_corrupt")
})
