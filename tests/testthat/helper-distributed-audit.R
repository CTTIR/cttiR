# Distributed catalogues retain the recorded structural decisions, but omit
# their DESCRIPTION text. Audit failure must stay confined to that evidence gap.
expect_distributed_approval_failure <- function(report) {
  expect_identical(report$overall_status, "fail")
  failed <- report$checks[report$checks$status == "fail", , drop = FALSE]
  expect_identical(failed$id, "KB-006")
  evidence <- jsonlite::fromJSON(failed$evidence[[1L]])
  expect_setequal(unlist(evidence$incomplete), c(
    "cellspecR:1.0.0:cell_structure:89194a30c77d",
    "gatekeepR:1.0.0:cell_structure:363c713489cd"))
  other_required <- report$checks$required & report$checks$id != "KB-006"
  expect_true(all(report$checks$status[other_required] %in% c("pass", "not_applicable")))
}
