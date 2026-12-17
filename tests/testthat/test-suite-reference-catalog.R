test_that("suite reference additions preserve API pins and workflow approvals", {
  withr::local_options(cttiR.catalog_dir = tempfile("unused-catalog-"))
  old <- catalog_snapshot("37ffd87ebffa2cabb5df7fe8d55c0c7b7a91b2ac50b17ed970bbb8b86ac7dc2a")
  current <- catalog_snapshot("fac5463d56def2f579f4b1b2d7231c159c0fb319e25e6919cd6b3d6d0468cd82")
  expect_identical(approved_callables(current), approved_callables(old))
  pick <- function(catalog) Filter(function(p) p$name == "brainwritR", catalog$packages)[[1]]
  before <- pick(old); after <- pick(current)
  expect_identical(before$exports, after$exports)
  expect_identical(before$source_hash, after$source_hash)
  expect_identical(before$source_files, after$source_files)
  expect_true(length(after$documentation_notices) > 0L)
  context <- assistant_context("Explain brainwritR::topic_for", approved_only = FALSE)
  expect_length(context$references, 1L)
  expect_identical(context$references[[1]]$revision, before$revision)
  expect_false(context$references[[1]]$callables[[1]]$workflow_approved)
  expect_length(assistant_context("Explain brainwritR::topic_for", approved_only = TRUE)$references, 0L)
})

test_that("structural review stays pending when required documents are not distributed", {
  withr::local_options(cttiR.catalog_dir = tempfile("unused-catalog-"))
  before <- approved_callables(catalog_snapshot("fac5463d56def2f579f4b1b2d7231c159c0fb319e25e6919cd6b3d6d0468cd82"))
  current <- resolve_catalog()
  after <- approved_callables(current)
  expect_identical(after, before)
  recorded <- character()
  for (name in c("cellspecR", "gatekeepR")) {
    p <- Filter(function(p) p$name == name, current$packages)[[1L]]
    expect_true(p$documentation_corpus$coverage$source_manifest_complete)
    expect_length(p$approvals, 1L)
    approval <- p$approvals[[1L]]
    expect_identical(approval$role, "cell_structure")
    expect_identical(approval$status, "approved")
    recorded <- c(recorded, paste0(name, "::", approval_text(approval$required_callables)))
    coverage <- approval_coverage(p, approval)
    expect_identical(coverage$state, "incomplete")
    expect_identical(coverage$missing$documents, list("DESCRIPTION"))
    expect_true(all(lengths(coverage$missing[names(coverage$missing) != "documents"]) == 0L))
    expect_identical(effective_approvals(p)[[approval$approval_id]]$status, "pending")
    expect_length(approved_export_index(p), 0L)
  }
  expect_setequal(recorded,
    c("cellspecR::cs_new", "cellspecR::cs_validate", "gatekeepR::gk_cellspec"))
})
