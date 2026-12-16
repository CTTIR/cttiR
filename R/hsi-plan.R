# The only code loaded here comes from the installed, versioned suite contract.
# Never evaluate an input path, capability field or user-supplied expression.
hsi_installed_matrix <- function() {
  path <- system.file("contracts", "hsi", "v1", "qualify.R", package = "hyperloom")
  if (!nzchar(path)) return(NULL)
  env <- new.env(parent = baseenv())
  sys.source(path, envir = env, keep.source = FALSE)
  env$hyperloom_capabilities()
}

hsi_matrix_valid <- function(x) {
  text <- c("feature", "package", "version", "reason", "fingerprint")
  logical_fields <- c("installed", "linked", "readable", "qualified")
  is.data.frame(x) && !anyDuplicated(names(x)) &&
    all(c(text, logical_fields) %in% names(x)) &&
    all(vapply(x[text], is.character, logical(1))) &&
    all(vapply(x[logical_fields], is.logical, logical(1))) &&
    !anyNA(x$feature) && !anyDuplicated(x$feature)
}

hsi_verified <- function(x, purpose) {
  tryCatch(isTRUE(getExportedValue("hypervideoR", "hv_validate")(x, purpose = purpose)),
    error = function(e) FALSE)
}

#' Prepare a candidate hyperspectral workflow for specialist review
#'
#' Checks a sealed hypervideoR descriptor against the installed hyperloom
#' capability matrix. This opt-in preview does not open files, initialise
#' a device, approve calls, alter the workflow registry or run an analysis.
#' Operations outside this boundary stay blocked. Inspection reports unresolved
#' units and acquisition warnings even when spectral data are readable.
#'
#' @param source An indexed hypervideoR sequence for a stored Cubert recording
#'   or TIVITA scan. Supply the descriptor, never a path or a live reader.
#' @param operation One explicit operation, "inspect", "static" or "recorded".
#'   Omission requests a decision. A static proposal needs a specific slot
#'   on multi-frame recordings and independent measurement evidence.
#' @param target_nm Optional positive native band centres in nanometres.
#'   Only exact, unique and usable spectral support is accepted.
#' @param capabilities Optional saved hyperloom capability data frame.
#'   The relevant rows must match a fresh local probe.
#' @param slot Optional original one-based physical slot for a static read.
#' @return A non-executable list with review state, unmet requirements,
#'   warnings, proposed callables and a digest of relevant capability rows.
#'   A reviewable plan grants no execution approval or scientific qualification.
#' @examples
#' hsi_plan()$missing
#' hsi_plan(operation = "live")$state
#' @export
hsi_plan <- function(source = NULL, operation = NULL, target_nm = NULL,
                     capabilities = NULL, slot = NULL) {
  key <- "cttir.imaging.hyperspectral"
  result <- list(capability = key, state = "blocked", operation = NULL, approved = FALSE,
    qualified = FALSE, executable = FALSE, missing = character(), warnings = character(),
    required = character(), fingerprint = NULL, proposal = NULL)
  blocked <- function(why) {
    result$missing <- unique(why)
    result
  }
  if (is.null(operation)) return(blocked("choose_operation"))
  if (!is.character(operation) || length(operation) != 1L || is.na(operation) ||
      !operation %in% c("inspect", "static", "recorded", "live", "transport", "synchronise",
                        "registered", "annotation", "segmentation", "model", "render")) {
    return(blocked("unsupported_operation"))
  }
  result$operation <- operation
  if (!operation %in% c("inspect", "static", "recorded")) {
    return(blocked(paste0(operation, "_requires_separate_adapter_and_evidence")))
  }
  if (!inherits(source, "hv_sequence") || !is.list(source)) return(blocked("indexed_source_required"))
  current <- tryCatch(hsi_installed_matrix(), error = function(e) NULL)
  if (!hsi_matrix_valid(current)) return(blocked("hyperloom_v1_matrix_unavailable"))
  if (!hsi_verified(source, "inspect")) return(blocked("descriptor_validation_failed"))
  backend <- switch(source$backend, tivita = "scan", cuvis = "stored", NULL)
  if (is.null(backend) || !identical(source$stream, "cube")) return(blocked("native_cube_required"))
  required <- c(backend, "recorded", if (operation == "static") "static")
  result$required <- required
  packages <- c(scan = "tivis.r", stored = "cuvis.r", recorded = "hypervideoR", static = "hyperspectR")
  rows <- function(x) {
    y <- x[match(required, x$feature), , drop = FALSE]
    rownames(y) <- NULL
    y
  }
  active <- rows(current)
  if (!identical(active$package, unname(packages[required]))) return(blocked("missing_adapter"))
  if (!is.null(capabilities) &&
      (!hsi_matrix_valid(capabilities) || !identical(rows(capabilities), active))) {
    return(blocked("stale_capability_matrix"))
  }
  bad <- which(!active$installed | !active$linked | active$readable %in% FALSE |
    is.na(active$installed) | is.na(active$linked) | is.na(active$version) |
    is.na(active$fingerprint) | !nzchar(active$fingerprint))
  if (length(bad)) return(blocked(paste0(required[bad], "_missing_or_incompatible")))
  result$fingerprint <- digest::digest(active, algo = "sha256", serializeVersion = 2L)
  if (!identical(source$metadata$reader, active$version[1L])) return(blocked("reader_version_changed"))
  if (operation == "static") {
    reader <- if (backend == "scan") "hs_read_tivita" else "hs_read_cubert"
    if (!reader %in% getNamespaceExports("hyperspectR")) return(blocked("missing_static_reader"))
  }
  if (backend == "stored" && !identical(source$metadata$mode, "stored")) {
    return(blocked("stored_measurement_required"))
  }

  frames <- source$frames
  n <- nrow(frames)
  if (is.null(slot) && operation == "static" && n != 1L) return(blocked("select_one_slot"))
  if (!is.null(slot) && (!is.numeric(slot) || length(slot) != 1L ||
      !is.finite(slot) || slot != floor(slot) || slot < 1L || slot > n)) {
    return(blocked("invalid_slot"))
  }
  if (!is.null(slot) && operation == "recorded") return(blocked("whole_recording_required"))
  slots <- if (is.null(slot)) seq_len(n) else as.integer(slot)
  missing <- character()
  if (any(frames$state[slots] != "present")) missing <- "unavailable_slots"
  if (operation == "recorded" && (n < 2L || !identical(source$topology, "snapshot_series") ||
      !hsi_verified(source, "time"))) missing <- c(missing, "ordered_recording_required")
  wl <- source$bands$wavelength
  if (!is.null(target_nm)) {
    if (!is.numeric(target_nm) || !length(target_nm) || !is.null(dim(target_nm)) ||
        any(!is.finite(target_nm) | target_nm <= 0)) return(blocked("invalid_target_nm"))
    idx <- match(target_nm, wl)
    if (anyNA(idx) || anyDuplicated(wl) || !isTRUE(all(source$band_valid[idx, slots, drop = FALSE]))) {
      missing <- c(missing, "unsupported_band")
    }
  }
  if (!all(is.finite(wl)) || any(diff(wl) <= 0)) result$warnings <- "wavelength_evidence_missing"
  if (!identical(source$quantity$domain, "reflectance") ||
      !identical(source$quantity$unit, "fraction") || !isTRUE(is.finite(source$quantity$gain) &&
        source$quantity$gain > 0) || !isTRUE(is.finite(source$quantity$offset)) ||
      !isFALSE(source$quantity$applied)) {
    result$warnings <- c(result$warnings, "fractional_reflectance_unresolved")
  }
  if (backend == "scan") {
    qc <- source$metadata$qc
    if (!identical(qc$log_status, "matched") || !identical(qc$mode, "reflectance")) {
      result$warnings <- c(result$warnings, "scan_log_evidence_missing")
    }
    if (!isFALSE(qc$ambient)) result$warnings <- c(result$warnings, "ambient_warning_or_unknown")
  } else if (anyNA(frames$frame_flags[slots]) || any(frames$frame_flags[slots] != 0)) {
    result$warnings <- c(result$warnings, "frame_warning_or_unknown")
  }
  if (operation == "static") missing <- c(missing, result$warnings)
  if (length(missing)) return(blocked(missing))
  result$state <- "review_required"
  result$proposal <- list(schema = "hsi/v1", topology = source$topology, slots = slots,
    target_nm = target_nm, source_sha256 = source$source_sha256,
    interpretation = source$interpretation,
    calls = if (operation == "static") {
      c(paste0("hyperspectR::", reader), "hyperspectR::hs_physical",
        if (!is.null(target_nm)) "hyperspectR::hs_support")
    } else c("hypervideoR::hv_open", "hypervideoR::hv_read_block", "hypervideoR::hv_close"),
    versions = stats::setNames(active$version, required))
  result
}
