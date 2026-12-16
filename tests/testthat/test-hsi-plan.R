test_that("hyperspectral previews never promote the specialist registry", {
  entry <- capability_registry()$capabilities[["cttir.imaging.hyperspectral"]]
  expect_identical(entry$status, "candidate")
  expect_null(entry$adapter)
  expect_identical(hsi_plan()$missing, "choose_operation")
  expect_identical(hsi_plan(operation = "inspect")$missing, "indexed_source_required")
  for (op in c("live", "transport", "synchronise", "registered", "model", "unknown")) {
    x <- hsi_plan(operation = op)
    expect_false(x$executable)
    expect_null(x$proposal)
    expect_identical(x$state, "blocked")
  }
  expect_identical(capability_registry()$capabilities[[entry$id]], entry)
})

hsi_test_matrix <- function() {
  data.frame(feature = c("scan", "stored", "recorded", "static"),
    package = c("tivis.r", "cuvis.r", "hypervideoR", "hyperspectR"),
    version = "1.0", installed = TRUE, linked = c(TRUE, FALSE, TRUE, TRUE),
    readable = NA, qualified = FALSE, reason = "requires_input_check", fingerprint = "abc")
}

hsi_test_descriptor <- function() {
  structure(list(backend = "tivita", topology = "single_scan", stream = "cube",
    source_sha256 = strrep("a", 64), interpretation = strrep("b", 64),
    metadata = list(reader = "1.0", path = "private-locator", qc = list(log_status = "missing")),
    frames = data.frame(state = "present", frame_flags = NA_integer_),
    quantity = list(domain = "unknown"), bands = data.frame(wavelength = c(500, 970)),
    band_valid = matrix(TRUE, 2, 1)), class = "hv_sequence")
}

test_that("scan inspection survives a missing SDK, excludes private fields and detects stale probes", {
  matrix <- hsi_test_matrix()
  source <- hsi_test_descriptor()
  local_mocked_bindings(hsi_installed_matrix = function() matrix, hsi_verified = function(...) TRUE)
  x <- hsi_plan(source, "inspect", 970)
  expect_identical(x$state, "review_required")
  expect_false(x$approved)
  expect_false(x$qualified)
  expect_false(x$executable)
  expect_true("scan_log_evidence_missing" %in% x$warnings)
  expect_false(any(grepl("private-locator", utils::capture.output(utils::str(x)))))
  prior <- matrix
  prior$fingerprint[1] <- "changed"
  expect_identical(hsi_plan(source, "inspect", capabilities = prior)$missing, "stale_capability_matrix")
  prior <- rbind(matrix, matrix[1, ])
  expect_identical(hsi_plan(source, "inspect", capabilities = prior)$missing, "stale_capability_matrix")
  source$metadata$reader <- "legacy"
  expect_identical(hsi_plan(source, "inspect")$missing, "reader_version_changed")
  matrix <- matrix[-1, ]
  expect_identical(hsi_plan(source, "inspect")$missing, "missing_adapter")
})

test_that("a stub or warning is never an implicit clearance for Cubert analysis", {
  matrix <- hsi_test_matrix()
  source <- hsi_test_descriptor()
  source$backend <- "cuvis"
  source$metadata$mode <- "stored"
  source$frames$frame_flags <- 80L
  source$bands$wavelength[2] <- 910
  local_mocked_bindings(hsi_installed_matrix = function() matrix, hsi_verified = function(...) TRUE)
  expect_identical(hsi_plan(source, "inspect")$missing, "stored_missing_or_incompatible")
  matrix$linked[2] <- TRUE
  expect_identical(hsi_plan(source, "inspect", 970)$missing, "unsupported_band")
  expect_true("frame_warning_or_unknown" %in% hsi_plan(source, "inspect")$warnings)
  expect_identical(hsi_plan(source, "recorded")$missing, "ordered_recording_required")
  source$frames <- source$frames[c(1,1), ]
  source$topology <- "snapshot_series"
  expect_identical(hsi_plan(source, "recorded")$state, "review_required")
  local_mocked_bindings(hsi_verified = function(...) FALSE)
  expect_identical(hsi_plan(source, "recorded")$missing, "descriptor_validation_failed")
})
