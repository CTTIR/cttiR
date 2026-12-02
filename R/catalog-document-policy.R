# Distribution choices preserve the identity of indexed source documents.
apply_bundled_document_policy <- function(packages, policy = NULL) {
  if (is.null(policy)) policy <- read_document(resource_file("extdata", "bundled-document-policy.json"))
  if (!identical(policy$schema_version, 1L)) {
    abort_cttir("Bundled document policy is invalid.", "cttir_catalog_corrupt")
  }
  blocked <- unlist(policy$source_sha256, use.names = FALSE)
  omitted <- unlist(policy$metadata_sha256, use.names = FALSE)
  lapply(packages, function(package) {
    documents <- package$documentation_corpus$documents
    drop <- vapply(documents, function(doc) doc$source_sha256 %in% blocked, logical(1))
    if (any(drop)) {
      keep <- vapply(documents[!drop], function(doc) doc$path, "")
      package$documentation_corpus <- compact_document_corpus(
        package$documentation_corpus, keep, "not_included_in_distribution")
      package$documentation_corpus$documents <- lapply(package$documentation_corpus$documents, function(doc) {
        if (identical(doc$reason, "not_included_in_distribution")) {
          doc$rights_note <- paste("Document text is not included in this bundled snapshot.",
            "The recorded source identity and rights basis are retained.")
        }
        doc
      })
    }
    for (field in names(package$maintainer_evidence)) {
      value <- package$maintainer_evidence[[field]]
      if (is.character(value) && length(value) == 1L && content_hash(value) %in% omitted) {
        package$maintainer_evidence[[field]] <- NULL
      }
    }
    package
  })
}
