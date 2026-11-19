#' Geocode addr vectors with Census TIGER address features
#'
#' @description
#' `geocode()` geocodes addr vectors using Census TIGER address
#' features (see `?taf`) by:
#' 1. searching for a matching street (see `?match_addr_street`) in the input
#' ZIP code, then in enabled place-derived and typographical ZIP candidates
#' 2. using the address number to select the best address feature range and
#' side of the street (even/odd), breaking ties on smallest width and spread
#' 3. linearly interpolating a geographic point along the best range line based
#' on the actual and potential range of address numbers
#' 4. offsetting the interpolated point from the range line perpendicularly
#'
#' Only matched input addresses return non-missing matched ZIP code and street
#' values. Missing or unmatched ZIP codes return missing matched ZIP code,
#' street, geography, and s2 cell values. If no matching street has a valid
#' range for the address number, the best street-only match is retained and
#' only the geography and s2 cell values return `NA`.
#' @param x an addr vector (`?as_addr`)
#' @param offset number of meters to offset geocode from street line
#' @param progress logical; show progress messages and a ZIP-code progress bar
#'   while geocoding?
#' @param zip_variants logical; consider typographical variants of the input ZIP
#'   code after exact and enabled place-derived candidates? Defaults to `TRUE`.
#' @param zip_variant nonempty character vector selecting typographical ZIP
#'   variants; see [zipcode_variant()]. Requested order determines precedence.
#' @param place_zip_variants logical; consider ZCTAs associated with the exact
#'   normalized place and state after the input ZIP and before typographical ZIP
#'   variants? Defaults to `TRUE`.
#' @param place_zip_variant nonempty character vector containing `"place"`
#'   and/or `"county-sub"`. `"place"` uses Census places and `"county-sub"`
#'   uses Census county subdivisions. Requested order determines precedence;
#'   the default uses both in that order.
#' @param taf_install logical; install missing county TAF files needed for
#'   input ZIP codes and all selected place-derived and typographical ZIP
#'   candidates before geocoding? If `FALSE`, geocoding proceeds with installed
#'   files only and warns when needed county files are missing.
#' @param taf_redownload logical; replace existing durable managed local copies
#'   of TIGER ZIP files when installing missing TAF counties?
#' @param add_s2_cell logical; add an `s2_cell` column computed from matched
#'   geographies? Defaults to `TRUE`; set to `FALSE` to skip this final
#'   computation.
#' @inheritParams match_addr_street
#' @inheritParams match_zipcodes
#' @inheritParams taf
#' @returns A tibble with columns `addr` (the input addr vector),
#'   `matched_zipcode` (character vector), `matched_street` (`addr_street`
#'   vector), and `matched_geography` (`s2_geography` point vector). When
#'   `add_s2_cell = TRUE`, the tibble also includes `s2_cell` (`s2_cell`
#'   vector).
#' @details
#' `geocode()` groups addr vectors by ZIP code and processes those groups
#' serially by default. Configure mirai daemons before calling `geocode()`
#' to process ZIP groups in parallel, as described below.
#' Before ZIP grouping, `geocode()` deduplicates formatted `addr` values
#' internally and restores the output to the original input order and length.
#' Exact duplicates therefore do not trigger repeated TAF reads, street
#' matching, or range interpolation, so callers usually do not need to call
#' `unique()` themselves for geocoding performance.
#'
#' ZIP matching uses ordered candidate tiers. The exact input ZIP is first.
#' When `place_zip_variants = TRUE`, ZCTAs whose normalized Census place or
#' county-subdivision name exactly equals the input place and whose state equals
#' the input state are next, in `place_zip_variant` order. Typographical ZIP
#' candidates from [zipcode_variant()] follow in `zip_variant` order when
#' `zip_variants = TRUE`. Place matching is deliberately conservative: it does
#' not use fuzzy matching or infer a ZIP when the input ZIP is missing.
#'
#' Valid address ranges are preferred over street-only matches across all
#' enabled tiers. Among valid ranges, exact ZIP wins, followed by the requested
#' place geography order and then the requested typographical variant order.
#' Consequently, a valid place-derived or typographical range can beat an
#' earlier street-only match, but an exact-ZIP valid range always wins. If no
#' candidate has a valid range, the earliest tier's best street-only match is
#' retained.
#'
#' The `"place"` selector accepts ZCTAs supported by the Census place file or
#' by both relationship files. The `"county-sub"` selector accepts ZCTAs
#' supported by the county-subdivision file or by both files. A ZCTA supported
#' by both is assigned to the first requested selector so it is tried only
#' once. Input place names are uppercased, whitespace is normalized, and a
#' trailing Census `CITY`, `VILLAGE`, `TOWN`, `TOWNSHIP`, `BOROUGH`, or `CDP`
#' suffix is removed before exact matching. Internal punctuation, diacritics,
#' and other descriptors are preserved.
#'
#' If the mirai package is installed and mirai daemons have already been
#' configured by the caller, `geocode()` uses them for ZIP-code-level
#' parallel processing. Otherwise it falls back to sequential processing.
#'
#' `geocode()` downloads and installs TIGER address
#' features by county (`?taf_install`) as needed based on the input addr ZIP
#' codes and all enabled candidate tiers. TAF install checks run before reading
#' TAF ZIP files so parallel geocoding workers do not try to download county
#' files at the same time. Because both place-derived and typographical ZIP
#' variants are enabled by default, a geocode call can consider many ZCTAs and
#' download many county TAF files. Common place/state names can increase this
#' substantially. Disable
#' `place_zip_variants`, `zip_variants`, or both when that broader search and
#' its downloads are not wanted. Preview missing counties without network
#' access with [taf_missing_counties()] using the same candidate settings.
#' The first automatic installation in each R session prints a notice about
#' retained sources and processed data; it does not request confirmation.
#' Use [stow::stow_info()] to inventory sources and [taf_remove()] to preview
#' or remove processed counties from a year that is no longer needed.
#'
#' @export
#' @examples
#' # Two street-and-ZIP inputs from Hamilton County, Ohio.
#' x <- as_addr(c(
#'   "3333 BURNET AVE 45229",
#'   "2900 HIGHLAND AVE 45219"
#' ))
#' taf_missing_counties(x)
#'
#' \donttest{
#' if (requireNamespace("withr", quietly = TRUE) &&
#'     requireNamespace("sf", quietly = TRUE)) {
#'   withr::with_tempdir({
#'     withr::with_envvar(c(R_USER_DATA_DIR = getwd()), {
#'       # Install one county and prevent additional county downloads.
#'       taf_install("39061", "2025")
#'       gcd <- geocode(
#'         x, year = "2025", taf_install = FALSE,
#'         place_zip_variants = FALSE, zip_variants = FALSE
#'       )
#'       gcd
#'       table(geocode_stage(gcd))
#'       geocode_table(gcd)
#'
#'       if (requireNamespace("leaflet", quietly = TRUE) &&
#'           requireNamespace("wk", quietly = TRUE)) {
#'         points <- wk::wk_coords(gcd$matched_geography)
#'         points$address <- as.character(gcd$addr)[points$feature_id]
#'         leaflet::leaflet(points) |>
#'           leaflet::addTiles() |>
#'           leaflet::addCircleMarkers(lng = ~x, lat = ~y, label = ~address)
#'       }
#'
#'       # Start workers only when the caller has not already configured them.
#'       if (requireNamespace("mirai", quietly = TRUE) && !mirai::daemons_set()) {
#'         tryCatch({
#'           mirai::daemons(2)
#'           geocode(
#'             x, year = "2025", taf_install = FALSE,
#'             place_zip_variants = FALSE, zip_variants = FALSE
#'           )
#'         }, finally = mirai::daemons(0))
#'       }
#'     })
#'   })
#' }
#' }
geocode <- function(
  x,
  name_phonetic_dist = 1L,
  name_fuzzy_dist = 2L,
  match_street_type = c("exact", "compatible", "ignore"),
  match_street_directional = c("exact", "swap", "ignore"),
  place_zip_variants = TRUE,
  place_zip_variant = c("place", "county-sub"),
  zip_variants = TRUE,
  zip_variant = c("minus1", "plus1", "sub5", "sub4", "swap"),
  year = as.character(2025:2011),
  version = "v2",
  taf_install = TRUE,
  taf_redownload = FALSE,
  offset = 10L,
  add_s2_cell = TRUE,
  progress = interactive()
) {
  stopifnot(
    "x must be an addr vector" = inherits(x, "addr"),
    "zip_variants must be TRUE or FALSE" = is.logical(zip_variants) &&
      length(zip_variants) == 1L &&
      !is.na(zip_variants),
    "place_zip_variants must be TRUE or FALSE" = is.logical(
      place_zip_variants
    ) &&
      length(place_zip_variants) == 1L &&
      !is.na(place_zip_variants),
    "taf_install must be TRUE or FALSE" = is.logical(taf_install) &&
      length(taf_install) == 1L &&
      !is.na(taf_install),
    "taf_redownload must be TRUE or FALSE" = is.logical(taf_redownload) &&
      length(taf_redownload) == 1L &&
      !is.na(taf_redownload),
    "add_s2_cell must be TRUE or FALSE" = is.logical(add_s2_cell) &&
      length(add_s2_cell) == 1L &&
      !is.na(add_s2_cell),
    "version must be a character vector" = is.character(version),
    "version must be length one" = length(version) == 1L,
    "version must not be missing" = !is.na(version),
    "progress must be TRUE or FALSE" = is.logical(progress) &&
      length(progress) == 1L &&
      !is.na(progress)
  )
  x <- as_addr(x)
  year <- match.arg(year)
  zip_variant <- validate_zip_variant(zip_variant)
  place_zip_variant <- validate_place_zip_variant(place_zip_variant)
  validate_geocode_offset(offset)
  match_args <- validate_match_addr_street_args(
    name_phonetic_dist = name_phonetic_dist,
    name_fuzzy_dist = name_fuzzy_dist,
    match_street_type = match_street_type,
    match_street_directional = match_street_directional
  )
  if (progress) {
    progress_step <- geocode_progress_step_begin(
      "preparing geocoding input (",
      geocode_input_addr_count_text(length(x)),
      ")"
    )
  }
  plan <- geocode_plan(x)
  if (progress) {
    geocode_progress_step_end(
      progress_step,
      "preparing geocoding input (",
      geocode_input_addr_count_text(length(x)),
      "; ",
      geocode_addr_count_text(length(plan$unique_addr)),
      "; ",
      geocode_zip_group_count_text(length(plan$zip_groups)),
      ")"
    )
  }
  taf_addr <- geocode_plan_taf_addr(plan)
  if (length(taf_addr) > 0L) {
    if (progress) {
      progress_step <- geocode_progress_step_begin(
        geocode_prepare_taf_progress_text(
          taf_addr,
          taf_install = taf_install,
          zip_variants = zip_variants,
          place_zip_variants = place_zip_variants
        )
      )
    }
    geocode_prepare_taf(
      plan,
      year = year,
      version = version,
      zip_variants = zip_variants,
      zip_variant = zip_variant,
      place_zip_variants = place_zip_variants,
      place_zip_variant = place_zip_variant,
      taf_install = taf_install,
      taf_redownload = taf_redownload
    )
    if (progress) {
      geocode_progress_step_end(progress_step)
    }
  }

  gcd <- geocode_map(
    plan$zip_groups,
    geocode_zip,
    progress = progress,
    offset = offset,
    name_phonetic_dist = name_phonetic_dist,
    name_fuzzy_dist = name_fuzzy_dist,
    match_street_type = match_args$match_street_type,
    match_street_directional = match_args$match_street_directional,
    zip_variants = zip_variants,
    zip_variant = zip_variant,
    place_zip_variants = place_zip_variants,
    place_zip_variant = place_zip_variant,
    year = year,
    version = version,
    taf_install = FALSE,
    taf_redownload = taf_redownload,
    taf_check = FALSE
  )
  gcd <- geocode_assemble_results(
    plan,
    gcd,
    progress = progress
  )

  if (add_s2_cell) {
    if (progress) {
      progress_step <- geocode_progress_step_begin("computing S2 cells")
    }
    gcd$s2_cell <- s2::as_s2_cell(gcd$matched_geography)
    if (progress) {
      geocode_progress_step_end(progress_step)
    }
  }
  if (progress) {
    progress_step <- geocode_progress_step_begin(
      "restoring geocode output to ",
      geocode_input_addr_count_text(length(x))
    )
  }
  out <- gcd[plan$restore_idx, , drop = FALSE]
  if (progress) {
    geocode_progress_step_end(progress_step)
  }
  return(out)
}

geocode_plan <- function(x) {
  key <- as.character(x)
  unique_row <- !duplicated(key)
  unique_addr <- x[unique_row]
  unique_key <- key[unique_row]
  restore_idx <- match(key, unique_key)
  missing_zip <- is.na(unique_addr@place@zipcode) |
    unique_addr@place@zipcode == ""
  non_missing_zip_idx <- which(!missing_zip)
  zip <- unique_addr@place@zipcode[non_missing_zip_idx]
  zip_groups <- split(unique_addr[non_missing_zip_idx], zip, drop = TRUE)
  zip_group_idx <- split(non_missing_zip_idx, zip, drop = TRUE)

  list(
    unique_addr = unique_addr,
    restore_idx = restore_idx,
    missing_zip_idx = which(missing_zip),
    non_missing_zip_idx = non_missing_zip_idx,
    zip_groups = zip_groups,
    zip_group_idx = zip_group_idx
  )
}

geocode_plan_taf_addr <- function(x) {
  x$unique_addr[x$non_missing_zip_idx]
}

geocode_assemble_results <- function(
  plan,
  results,
  progress = FALSE
) {
  n <- length(plan$unique_addr)
  if (n == 0L || length(results) == 0L) {
    if (progress) {
      progress_step <- geocode_progress_step_begin(
        "creating no-match geocode results"
      )
    }
    out <- geocode_no_match(plan$unique_addr)
    if (progress) {
      geocode_progress_step_end(progress_step)
    }
    return(out)
  }
  result_names <- names(results)
  if (is.null(result_names) || any(result_names == "")) {
    result_names <- names(plan$zip_groups)
    if (length(result_names) != length(results)) {
      stop(
        "geocoding result group count does not match planned ZIP groups",
        call. = FALSE
      )
    }
    names(results) <- result_names
  }

  if (progress) {
    progress_step <- geocode_progress_step_begin(
      "validating geocode result groups (",
      geocode_result_group_count_text(length(results)),
      ")"
    )
  }
  result_rows <- vector("list", length(results))
  names(result_rows) <- names(results)
  for (zip in names(results)) {
    rows <- plan$zip_group_idx[[zip]]
    if (is.null(rows)) {
      stop(
        "geocoding returned an unexpected ZIP result group: ",
        zip,
        call. = FALSE
      )
    }
    result <- results[[zip]]
    geocode_check_result(result, rows, zip)
    result_rows[[zip]] <- rows
  }
  if (progress) {
    geocode_progress_step_end(progress_step)
  }

  if (progress) {
    progress_step <- geocode_progress_step_begin(
      "concatenating geocode result columns"
    )
  }
  row_order <- unlist(result_rows, use.names = FALSE)
  matched_zipcode <- unlist(
    lapply(results, `[[`, "matched_zipcode"),
    use.names = FALSE
  )
  matched_street <- geocode_c_addr_street(
    lapply(results, `[[`, "matched_street")
  )
  matched_geography <- geocode_c_s2_geography(
    lapply(results, `[[`, "matched_geography")
  )

  if (length(plan$missing_zip_idx) > 0L) {
    row_order <- c(row_order, plan$missing_zip_idx)
    matched_zipcode <- c(
      matched_zipcode,
      rep(NA_character_, length(plan$missing_zip_idx))
    )
    matched_street <- geocode_c_addr_street(list(
      matched_street,
      addr_street(rep(NA_character_, length(plan$missing_zip_idx)))
    ))
    matched_geography <- geocode_c_s2_geography(list(
      matched_geography,
      s2::as_s2_geography(rep(NA_character_, length(plan$missing_zip_idx)))
    ))
  }
  if (progress) {
    geocode_progress_step_end(progress_step)
  }

  if (progress) {
    progress_step <- geocode_progress_step_begin(
      "reordering geocode result rows"
    )
  }
  restore_unique_idx <- match(seq_len(n), row_order)
  if (anyNA(restore_unique_idx) || length(unique(row_order)) != n) {
    stop(
      "geocoding result rows do not match planned unique addr rows",
      call. = FALSE
    )
  }

  out <- tibble::tibble(
    addr = plan$unique_addr,
    matched_zipcode = matched_zipcode[restore_unique_idx],
    matched_street = matched_street[restore_unique_idx],
    matched_geography = matched_geography[restore_unique_idx]
  )
  if (progress) {
    geocode_progress_step_end(progress_step)
  }
  out
}

geocode_c_addr_street <- function(x) {
  x <- x[lengths(x) > 0L]
  if (length(x) == 0L) {
    return(addr_street(
      predirectional = character(),
      premodifier = character(),
      pretype = character(),
      name = character(),
      posttype = character(),
      postdirectional = character(),
      map_posttype = FALSE,
      map_directional = FALSE,
      map_pretype = FALSE,
      map_ordinal = FALSE
    ))
  }
  addr_street(
    predirectional = unlist(
      lapply(x, \(.) .@predirectional),
      use.names = FALSE
    ),
    premodifier = unlist(lapply(x, \(.) .@premodifier), use.names = FALSE),
    pretype = unlist(lapply(x, \(.) .@pretype), use.names = FALSE),
    name = unlist(lapply(x, \(.) .@name), use.names = FALSE),
    posttype = unlist(lapply(x, \(.) .@posttype), use.names = FALSE),
    postdirectional = unlist(
      lapply(x, \(.) .@postdirectional),
      use.names = FALSE
    ),
    map_posttype = FALSE,
    map_directional = FALSE,
    map_pretype = FALSE,
    map_ordinal = FALSE
  )
}

geocode_c_s2_geography <- function(x) {
  x <- x[lengths(x) > 0L]
  if (length(x) == 0L) {
    return(s2::as_s2_geography(character()))
  }
  do.call(c, x)
}

geocode_check_result <- function(x, rows, zip) {
  if (!is.data.frame(x)) {
    stop(
      "geocoding result for ZIP ",
      zip,
      " must be a data frame",
      call. = FALSE
    )
  }
  required <- c(
    "addr",
    "matched_zipcode",
    "matched_street",
    "matched_geography"
  )
  missing <- setdiff(required, names(x))
  if (length(missing) > 0L) {
    stop(
      "geocoding result for ZIP ",
      zip,
      " is missing required column(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  if (nrow(x) != length(rows)) {
    stop(
      "geocoding result for ZIP ",
      zip,
      " returned ",
      nrow(x),
      " rows for ",
      length(rows),
      " input rows",
      call. = FALSE
    )
  }
  stopifnot(
    "geocoding result addr column must be an addr vector" = inherits(
      x$addr,
      "addr"
    ),
    "geocoding result matched_street column must be an addr_street vector" = inherits(
      x$matched_street,
      "addr_street"
    ),
    "geocoding result matched_geography column must be an s2_geography vector" = inherits(
      x$matched_geography,
      "s2_geography"
    )
  )
  invisible(x)
}

geocode_map <- function(
  x,
  FUN,
  progress,
  ...
) {
  if (length(x) == 0L) {
    return(list())
  }
  if (geocode_use_mirai()) {
    return(geocode_map_mirai(
      x,
      FUN,
      progress = progress,
      ...
    ))
  }
  if (progress) {
    return(lapply_pb(x, FUN, ...))
  }
  lapply(x, function(.x) geocode_call_with_context(.x, FUN, ...))
}

geocode_use_mirai <- function() {
  requireNamespace("mirai", quietly = TRUE) &&
    mirai::daemons_set()
}

geocode_map_mirai <- function(
  x,
  FUN,
  progress,
  ...
) {
  geocode_args <- list(...)
  load_dev <- geocode_load_dev_workers()
  package_path <- if (load_dev) {
    getNamespaceInfo(asNamespace("addr"), "path")
  } else {
    NULL
  }
  out <- mirai::mirai_map(
    x,
    geocode_worker,
    .args = list(
      geocode_args = geocode_args,
      package_path = package_path,
      load_dev = load_dev
    )
  )
  out <- geocode_collect_mirai(out, x, progress = progress)
  if (progress) {
    progress_step <- geocode_progress_step_begin("restoring mirai geographies")
  }
  geocode_check_parallel_results(out)
  out <- lapply(out, geocode_restore_parallel_result)
  if (progress) {
    geocode_progress_step_end(progress_step)
  }
  out
}

geocode_load_dev_workers <- function() {
  requireNamespace("pkgload", quietly = TRUE) &&
    pkgload::is_dev_package("addr")
}

geocode_collect_mirai <- function(x, tasks, progress) {
  if (!progress) {
    return(x[])
  }

  total_groups <- length(x)
  task_sizes <- lengths(tasks)
  total_addr <- sum(task_sizes)
  done <- rep(FALSE, total_groups)
  out <- vector("list", total_groups)
  names(out) <- names(x)
  started <- proc.time()[["elapsed"]]
  last_completed <- NA_integer_
  last_update <- 0

  geocode_mirai_status_update(
    completed_groups = 0L,
    total_groups = total_groups,
    completed_addr = 0L,
    total_addr = total_addr,
    last_zip = NA_character_,
    last_addr = NA_integer_,
    elapsed = 0
  )
  on.exit(cat("\n"), add = TRUE)

  while (!all(done)) {
    resolved <- !vapply(x, mirai::unresolved, logical(1))
    newly_done <- which(resolved & !done)
    if (length(newly_done) > 0L) {
      for (i in newly_done) {
        out[[i]] <- x[[i]]$data
      }
      done[newly_done] <- TRUE
      last_completed <- newly_done[[length(newly_done)]]
    }

    elapsed <- proc.time()[["elapsed"]] - started
    should_update <- length(newly_done) > 0L ||
      elapsed - last_update >= geocode_mirai_progress_interval()
    if (should_update) {
      last_update <- elapsed
      last_zip <- if (is.na(last_completed)) {
        NA_character_
      } else {
        names(x)[[last_completed]]
      }
      last_addr <- if (is.na(last_completed)) {
        NA_integer_
      } else {
        task_sizes[[last_completed]]
      }
      geocode_mirai_status_update(
        completed_groups = sum(done),
        total_groups = total_groups,
        completed_addr = sum(task_sizes[done]),
        total_addr = total_addr,
        last_zip = last_zip,
        last_addr = last_addr,
        elapsed = elapsed
      )
    }

    if (!all(done)) {
      Sys.sleep(0.1)
    }
  }

  out
}

geocode_worker <- function(
  x,
  geocode_args,
  package_path = NULL,
  load_dev = FALSE
) {
  if (load_dev) {
    if (!requireNamespace("pkgload", quietly = TRUE)) {
      stop(
        "pkgload must be installed to use mirai workers with a dev-loaded addr package",
        call. = FALSE
      )
    }
    pkgload::load_all(
      path = package_path,
      reset = TRUE,
      compile = NA,
      attach = FALSE,
      export_all = FALSE,
      export_imports = FALSE,
      helpers = FALSE,
      attach_testthat = FALSE,
      quiet = TRUE,
      recompile = FALSE,
      warn_conflicts = FALSE
    )
  }
  ns <- loadNamespace("addr")
  geocode_zip_fn <- get("geocode_zip", envir = ns, inherits = FALSE)
  context_message_fn <- get(
    "geocode_context_error_message",
    envir = ns,
    inherits = FALSE
  )
  out <- tryCatch(
    do.call(geocode_zip_fn, c(list(x), geocode_args)),
    error = function(cnd) {
      stop(context_message_fn(x, cnd), call. = FALSE)
    }
  )
  out$matched_geography <- s2::s2_as_text(out$matched_geography)
  out
}

geocode_check_parallel_results <- function(x) {
  err <- vapply(x, inherits, logical(1), "miraiError")
  if (!any(err)) {
    return(invisible(x))
  }
  first_err <- x[[which(err)[1]]]
  msg <- attr(first_err, "message", exact = TRUE)
  if (is.null(msg) || !length(msg)) {
    msg <- as.character(first_err[[1]])
  }
  stop(
    "parallel geocoding failed in a mirai worker: ",
    msg,
    call. = FALSE
  )
}

geocode_restore_parallel_result <- function(x) {
  x$matched_geography <- s2::as_s2_geography(x$matched_geography)
  x
}

geocode_call_with_context <- function(x, FUN, ...) {
  tryCatch(
    FUN(x, ...),
    error = function(cnd) {
      stop(geocode_context_error_message(x, cnd), call. = FALSE)
    }
  )
}

geocode_context_error_message <- function(x, cnd) {
  zip <- unique(x@place@zipcode)
  zip <- zip[!is.na(zip) & zip != ""]
  zip <- if (length(zip) == 0L) {
    "<missing>"
  } else {
    paste(zip, collapse = ", ")
  }
  n_addr <- length(x)
  noun <- if (n_addr == 1L) "address" else "addresses"
  examples <- addr_problem_examples(format(x), seq_along(x))
  paste0(
    "geocoding failed for ZIP ",
    zip,
    " (",
    n_addr,
    " input ",
    noun,
    "). Affected address examples: ",
    examples,
    ". Original error: ",
    conditionMessage(cnd)
  )
}

lapply_pb <- function(x, FUN, ...) {
  total <- sum(lengths(x))
  processed <- 0L
  addr_progress_update(
    processed,
    total,
    "geocoding addr vectors",
    first = TRUE
  )
  on.exit(cat("\n"), add = TRUE)

  out <- vector("list", length(x))
  names(out) <- names(x)
  for (i in seq_along(x)) {
    zip <- names(x)[[i]]
    x_n <- length(x[[i]])
    text <- geocode_progress_text(zip, x_n, NA_integer_)
    progress_callback <- function(y_n) {
      text <<- geocode_progress_text(zip, x_n, y_n)
      addr_progress_update(
        processed,
        total,
        text,
        first = FALSE
      )
    }
    args <- c(list(x[[i]]), list(...))
    if ("progress_callback" %in% names(formals(FUN))) {
      args$progress_callback <- progress_callback
    }
    out[[i]] <- tryCatch(
      do.call(FUN, args),
      error = function(cnd) {
        stop(geocode_context_error_message(x[[i]], cnd), call. = FALSE)
      }
    )
    processed <- processed + x_n
    addr_progress_update(
      processed,
      total,
      text,
      first = FALSE
    )
  }
  out
}

geocode_progress_text <- function(zip, x_n, y_n) {
  sprintf(
    "geocoding %s (%s addr to %s addr_street)",
    zip,
    geocode_format_count(x_n),
    geocode_format_count(y_n)
  )
}

geocode_progress_step_begin <- function(...) {
  text <- geocode_progress_step_text(...)
  cat(text, sep = "")
  utils::flush.console()
  list(
    text = text,
    started = proc.time()[["elapsed"]]
  )
}

geocode_progress_step_end <- function(step, ...) {
  parts <- list(...)
  text <- if (length(parts) == 0L) {
    step$text
  } else {
    paste0(parts, collapse = "")
  }
  elapsed <- proc.time()[["elapsed"]] - step$started
  cat(
    "\r\033[2K",
    text,
    " (+",
    geocode_progress_duration_text(elapsed),
    ")\n",
    sep = ""
  )
  utils::flush.console()
  invisible(step)
}

geocode_progress_step_text <- function(...) {
  parts <- list(...)
  if (length(parts) == 0L) {
    return("")
  }
  paste0(parts, collapse = "")
}

geocode_progress_duration_text <- function(x) {
  if (x < 1) {
    return(sprintf("%.2fs", x))
  }
  if (x < 10) {
    return(sprintf("%.1fs", x))
  }
  if (x < 60) {
    return(sprintf("%ss", floor(x)))
  }
  geocode_elapsed_text(x)
}

geocode_format_count <- function(x) {
  prettyNum(x, big.mark = ",", preserve.width = "none")
}

geocode_prepare_taf_progress_text <- function(
  x,
  taf_install,
  zip_variants,
  place_zip_variants
) {
  has_zip <- !is.na(x@place@zipcode) & x@place@zipcode != ""
  zipcodes <- unique(x@place@zipcode[has_zip])
  install_text <- if (taf_install) {
    "installing missing county files if needed"
  } else {
    "using installed files only"
  }
  variant_types <- c(
    if (place_zip_variants) "place candidates",
    if (zip_variants) "typographical ZIP variants"
  )
  variant_text <- if (length(variant_types) > 0L) {
    paste0(" plus ", paste(variant_types, collapse = " and "))
  } else {
    ""
  }
  sprintf(
    "checking TIGER address feature files for %s%s (%s)",
    geocode_zip_count_text(length(zipcodes)),
    variant_text,
    install_text
  )
}

geocode_mirai_status_update <- function(
  completed_groups,
  total_groups,
  completed_addr,
  total_addr,
  last_zip,
  last_addr,
  elapsed
) {
  cat(
    "\r\033[2K",
    geocode_mirai_status_text(
      completed_groups = completed_groups,
      total_groups = total_groups,
      completed_addr = completed_addr,
      total_addr = total_addr,
      last_zip = last_zip,
      last_addr = last_addr,
      elapsed = elapsed
    ),
    sep = ""
  )
  utils::flush.console()
}

geocode_mirai_status_text <- function(
  completed_groups,
  total_groups,
  completed_addr,
  total_addr,
  last_zip,
  last_addr,
  elapsed
) {
  last_text <- if (is.na(last_zip) || is.na(last_addr)) {
    "last completed: none yet"
  } else {
    sprintf(
      "last completed: %s (%s)",
      last_zip,
      geocode_addr_count_text(last_addr)
    )
  }
  sprintf(
    "mirai geocoding: %s/%s ZIP groups complete; %s/%s unique addr complete; %s; elapsed %s",
    geocode_format_count(completed_groups),
    geocode_format_count(total_groups),
    geocode_format_count(completed_addr),
    geocode_format_count(total_addr),
    last_text,
    geocode_elapsed_text(elapsed)
  )
}

geocode_elapsed_text <- function(x) {
  if (x < 60) {
    return(sprintf("%ss", floor(x)))
  }
  sprintf("%sm %02ds", floor(x / 60), floor(x %% 60))
}

geocode_mirai_progress_interval <- function() {
  interval <- getOption("addr.geocode_mirai_progress_interval", 1)
  if (length(interval) == 0L) {
    return(1)
  }
  interval <- suppressWarnings(as.numeric(interval[[1]]))
  if (is.na(interval) || interval <= 0) {
    1
  } else {
    interval
  }
}

geocode_addr_count_text <- function(n) {
  paste(geocode_format_count(n), "unique addr")
}

geocode_input_addr_count_text <- function(n) {
  paste(geocode_format_count(n), "input addr")
}

geocode_result_group_count_text <- function(n) {
  sprintf(
    "%s result %s",
    geocode_format_count(n),
    if (n == 1L) "group" else "groups"
  )
}

geocode_zip_group_count_text <- function(n) {
  sprintf(
    "%s ZIP %s",
    geocode_format_count(n),
    if (n == 1L) "group" else "groups"
  )
}

geocode_zip_count_text <- function(n) {
  sprintf(
    "%s ZIP %s",
    geocode_format_count(n),
    if (n == 1L) "code" else "codes"
  )
}

geocode_no_match <- function(x) {
  tibble::tibble(
    addr = x,
    matched_zipcode = rep(NA_character_, length(x)),
    matched_street = addr_street(rep(NA_character_, length(x))),
    matched_geography = s2::as_s2_geography(rep(NA_character_, length(x)))
  )
}

#' Convert geocode objects to JSON-safe tables
#'
#' @description
#' `geocode_table()` converts the rich output from [geocode()] to a flat table
#' with only JSON-safe column types.
#'
#' @param x a data frame returned by [geocode()]
#' @returns A tibble with atomic columns suitable for JSON serialization.
#'   `geocode_table()` includes the input address, geocode stage, matched ZIP
#'   code, matched street, and, when present, S2 cell as character columns.
#' @export
geocode_table <- function(x) {
  stopifnot(
    "x must be a data frame" = is.data.frame(x),
    "x must contain an addr column" = "addr" %in% names(x),
    "x$addr must be an addr vector" = inherits(x$addr, "addr"),
    "x must contain a matched_zipcode column" = "matched_zipcode" %in% names(x),
    "x must contain a matched_street column" = "matched_street" %in% names(x),
    "x$matched_street must be an addr_street vector" = inherits(
      x$matched_street,
      "addr_street"
    ),
    "x must contain a matched_geography column" = "matched_geography" %in%
      names(x),
    "x$matched_geography must be an s2_geography vector" = inherits(
      x$matched_geography,
      "s2_geography"
    ),
    "x$s2_cell must be an s2_cell vector" = !("s2_cell" %in% names(x)) ||
      inherits(x$s2_cell, "s2_cell")
  )

  out <- data.frame(
    addr = as.character(x$addr),
    geocode_stage = as.character(geocode_stage(x)),
    matched_zipcode = x$matched_zipcode,
    matched_street = as.character(x$matched_street),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if ("s2_cell" %in% names(x)) {
    out$s2_cell <- as.character(x$s2_cell)
  }
  tibble::as_tibble(out)
}

#' Classify geocode stage
#'
#' Classify geocode results into staged outcomes returned by [geocode()]:
#' no match, street match, or interpolated range match, distinguishing exact
#' ZIP-code matches from ZIP-code variant matches.
#'
#' @param x a data frame returned by [geocode()]
#' @return an ordered factor with levels `none`, `street_variant`, `street`,
#'   `range_variant`, `range`
#' @export
geocode_stage <- function(x) {
  stopifnot(
    "x must be a data frame" = is.data.frame(x),
    "x must contain an addr column" = "addr" %in% names(x),
    "x$addr must be an addr vector" = inherits(x$addr, "addr"),
    "x must contain a matched_zipcode column" = "matched_zipcode" %in% names(x),
    "x must contain a matched_street column" = "matched_street" %in% names(x),
    "x$matched_street must be an addr_street vector" = inherits(
      x$matched_street,
      "addr_street"
    ),
    "x must contain a matched_geography column" = "matched_geography" %in%
      names(x),
    "x$matched_geography must be an s2_geography vector" = inherits(
      x$matched_geography,
      "s2_geography"
    )
  )

  matched_street <- as.character(x$matched_street)
  input_zipcode <- x$addr@place@zipcode
  has_zipcode <- !is.na(x$matched_zipcode) & x$matched_zipcode != ""
  has_street <- has_zipcode & !is.na(matched_street) & matched_street != ""
  has_exact_zipcode <- has_street &
    !is.na(input_zipcode) &
    input_zipcode != "" &
    x$matched_zipcode == input_zipcode
  has_variant <- has_street & !has_exact_zipcode
  has_range <- has_street & !is.na(x$matched_geography)

  out <- rep("none", nrow(x))
  out[has_street] <- "street"
  out[has_street & has_variant] <- "street_variant"
  out[has_range] <- "range"
  out[has_range & has_variant] <- "range_variant"
  ordered(
    out,
    levels = c(
      "none",
      "street_variant",
      "street",
      "range_variant",
      "range"
    )
  )
}

geocode_prepare_taf <- function(
  x,
  year,
  version,
  zip_variants,
  zip_variant,
  place_zip_variants,
  place_zip_variant,
  taf_install,
  taf_redownload
) {
  if (length(x) == 0L) {
    return(invisible(NULL))
  }

  taf_addr <- if (is.list(x) && !is.null(x$unique_addr)) {
    geocode_plan_taf_addr(x)
  } else {
    x
  }
  if (length(taf_addr) == 0L) {
    return(invisible(NULL))
  }

  candidates <- geocode_zip_candidates(
    taf_addr,
    zip_variants = zip_variants,
    zip_variant = zip_variant,
    place_zip_variants = place_zip_variants,
    place_zip_variant = place_zip_variant
  )
  has_place_candidates <- any(
    candidates$source_zip_variant %in% place_zip_variant_choices()
  )
  needed <- if (has_place_candidates) {
    taf_needed_counties_from_zipcodes(
      candidates,
      year = year,
      version = version
    )
  } else {
    taf_needed_counties(
      taf_addr,
      year = year,
      version = version,
      zip_variants = zip_variants,
      zip_variant = zip_variant
    )
  }
  missing <- geocode_missing_taf_counties(
    needed,
    year = year,
    version = version
  )

  if (taf_install) {
    geocode_install_missing_taf_counties(
      missing,
      year = year,
      version = version,
      redownload = taf_redownload
    )
    geocode_require_taf_installed(geocode_missing_taf_counties(
      needed,
      year = year,
      version = version
    ))
  } else {
    taf_warn_missing_counties(missing)
  }

  invisible(NULL)
}

geocode_missing_taf_counties <- function(needed, year, version) {
  if (nrow(needed) == 0L) {
    return(needed)
  }
  manifest <- taf_read_county_zip_manifest(year = year, version = version)
  installed_counties <- taf_installed_counties(
    manifest,
    year = year,
    version = version
  )
  missing_counties <- setdiff(
    unique(needed$county_fips),
    installed_counties
  )
  needed[needed$county_fips %in% missing_counties, , drop = FALSE]
}

geocode_install_missing_taf_counties <- function(
  missing,
  year,
  version,
  redownload
) {
  if (nrow(missing) == 0L) {
    return(invisible(missing))
  }
  geocode_data_notice(missing, year)
  taf_with_install_lock(year, version, {
    for (county in unique(missing$county_fips)) {
      taf_install(
        county = county,
        year = year,
        version = version,
        overwrite = FALSE,
        redownload = redownload
      )
    }
  })
  invisible(missing)
}

geocode_require_taf_installed <- function(missing) {
  if (nrow(missing) == 0L) {
    return(invisible(missing))
  }

  counties <- unique(missing$county_fips)
  zip_variants <- unique(paste0(
    missing$ZIP,
    " (",
    missing$source_zip_variant,
    " from ",
    missing$source_zip,
    ")"
  ))
  stop(
    "TAF files are still missing after installation for ",
    length(counties),
    " county/counties; geocoding cannot continue. Missing counties: ",
    taf_collapse_for_message(counties),
    ". Affected ZIPs: ",
    taf_collapse_for_message(zip_variants),
    ".",
    call. = FALSE
  )
}


# # convert s2 cell and point geographies to text
# gcd_tbl$s2_cell <- as.character(gcd_tbl$s2_cell)
# gcd_tbl$wkt <- s2::s2_as_text(x_s2_geo)

# Internal single-ZIP worker; the public interface is geocode().
geocode_zip <- function(
  x,
  offset = 10L,
  name_phonetic_dist = 1L,
  name_fuzzy_dist = 2L,
  match_street_type = c("exact", "compatible", "ignore"),
  match_street_directional = c("exact", "swap", "ignore"),
  zip_variants = TRUE,
  zip_variant = c("minus1", "plus1", "sub5", "sub4", "swap"),
  year = as.character(2025:2011),
  version = "v2",
  taf_install = TRUE,
  taf_redownload = FALSE,
  progress_callback = NULL,
  taf_check = TRUE,
  place_zip_variants = TRUE,
  place_zip_variant = c("place", "county-sub")
) {
  stopifnot("x must be an addr vector" = inherits(x, "addr"))
  x <- as_addr(x)
  stopifnot(
    "zip_variants must be TRUE or FALSE" = is.logical(zip_variants) &&
      length(zip_variants) == 1L &&
      !is.na(zip_variants),
    "place_zip_variants must be TRUE or FALSE" = is.logical(
      place_zip_variants
    ) &&
      length(place_zip_variants) == 1L &&
      !is.na(place_zip_variants),
    "taf_install must be TRUE or FALSE" = is.logical(taf_install) &&
      length(taf_install) == 1L &&
      !is.na(taf_install),
    "taf_redownload must be TRUE or FALSE" = is.logical(taf_redownload) &&
      length(taf_redownload) == 1L &&
      !is.na(taf_redownload),
    "taf_check must be TRUE or FALSE" = is.logical(taf_check) &&
      length(taf_check) == 1L &&
      !is.na(taf_check),
    "version must be a character vector" = is.character(version),
    "version must be length one" = length(version) == 1L,
    "version must not be missing" = !is.na(version)
  )
  year <- match.arg(year)
  zip_variant <- validate_zip_variant(zip_variant)
  place_zip_variant <- validate_place_zip_variant(place_zip_variant)
  validate_geocode_offset(offset)
  match_args <- validate_match_addr_street_args(
    name_phonetic_dist = name_phonetic_dist,
    name_fuzzy_dist = name_fuzzy_dist,
    match_street_type = match_street_type,
    match_street_directional = match_street_directional
  )
  street_match_args <- list(
    name_phonetic_dist = name_phonetic_dist,
    name_fuzzy_dist = name_fuzzy_dist,
    match_street_type = match_args$match_street_type,
    match_street_directional = match_args$match_street_directional
  )
  zpcd <- unique(x@place@zipcode)
  if (length(zpcd) != 1) {
    stop(
      "addr vectors passed to geocode_zip()",
      " must only have one unique zipcode;",
      " found ",
      length(zpcd),
      " unique zipcodes;",
      " use `geocode()` with more than one unique zipcode;",
      call. = FALSE
    )
  }

  out <- geocode_no_match(x)

  if (is.na(zpcd) || zpcd == "") {
    return(out)
  }

  if (taf_check) {
    geocode_prepare_taf(
      x,
      year = year,
      version = version,
      zip_variants = zip_variants,
      zip_variant = zip_variant,
      place_zip_variants = place_zip_variants,
      place_zip_variant = place_zip_variant,
      taf_install = taf_install,
      taf_redownload = taf_redownload
    )
  }

  ref_exact <- taf(zpcd, map = TRUE, year = year, version = version)
  ref_exact_streets <- geocode_unique_ref_streets(ref_exact)
  ref_exact_rng_idx <- geocode_ref_range_index(ref_exact)
  if (is.function(progress_callback)) {
    progress_callback(length(ref_exact$addr_street))
  }
  out$matched_street <- do.call(
    match_addr_street,
    c(list(x = x@street, y = ref_exact_streets$addr_street), street_match_args)
  )

  no <- which(is.na(out$matched_street))
  out$matched_zipcode <- zpcd

  variant_zipcodes <- if (zip_variants) {
    zipcode_variant(zpcd, variant = zip_variant)
  } else {
    character()
  }
  loaded_variant_zipcodes <- character()

  if (length(no) != 0 && zip_variants && length(variant_zipcodes) > 0L) {
    out$matched_zipcode[no] <- NA_character_
    loaded_variant_zipcodes <- variant_zipcodes
    ref_variant <- taf(
      variant_zipcodes,
      map = TRUE,
      year = year,
      version = version
    )
    ref_variant_streets <- geocode_unique_ref_streets(ref_variant)
    out$matched_street[no] <- do.call(
      match_addr_street,
      c(
        list(x = x@street[no], y = ref_variant_streets$addr_street),
        street_match_args
      )
    )
    out$matched_zipcode[no] <-
      ref_variant_streets[
        match(
          geocode_street_key(out$matched_street[no]),
          geocode_street_key(ref_variant_streets$addr_street)
        ),
        "ZIP",
        drop = TRUE
      ]
  } else if (length(no) != 0) {
    out$matched_zipcode[no] <- NA_character_
    ref_variant <- ref_exact[0, ]
    ref_variant_streets <- geocode_unique_ref_streets(ref_variant)
  } else {
    ref_variant <- ref_exact[0, ]
    ref_variant_streets <- geocode_unique_ref_streets(ref_variant)
  }

  ref_variant_rng_idx <- geocode_ref_range_index(ref_variant)

  out$matched_geography <-
    lapply(seq_along(x), \(.i) {
      sn <- to_int(x@number@digits[.i])
      if (
        is.na(sn) ||
          is.na(out$matched_zipcode[.i]) ||
          is.na(out$matched_street[.i])
      ) {
        return(s2::as_s2_geography(NA_character_))
      }
      if (out$matched_zipcode[.i] == zpcd) {
        cand_rows <- geocode_ref_range_rows(
          ref_exact_rng_idx,
          out$matched_zipcode[.i],
          out$matched_street[.i]
        )
        ref <- ref_exact
      } else {
        cand_rows <- geocode_ref_range_rows(
          ref_variant_rng_idx,
          out$matched_zipcode[.i],
          out$matched_street[.i]
        )
        ref <- ref_variant
      }
      if (length(cand_rows) == 0L) {
        return(s2::as_s2_geography(NA_character_))
      }
      sn_par <- ifelse(sn %% 2 == 0, "E", "O")
      cand0 <- ref[cand_rows, , drop = FALSE]
      has_range <- !is.na(cand0$FROMHN) & !is.na(cand0$TOHN)
      cand0$in_range <- has_range &
        sn >= pmin(cand0$FROMHN, cand0$TOHN) &
        sn <= pmax(cand0$FROMHN, cand0$TOHN)
      cand0$par_ok <- cand0$in_range &
        (is.na(cand0$PARITY) | cand0$PARITY %in% c("B", sn_par))
      cand0$width <- ifelse(
        cand0$in_range,
        abs(cand0$FROMHN - cand0$TOHN),
        NA_integer_
      )
      cand0$mid <- ifelse(
        cand0$in_range,
        (cand0$FROMHN + cand0$TOHN) / 2,
        NA_real_
      )
      cand0$mid_dist <- abs(sn - cand0$mid)
      cand0 <- cand0[cand0$par_ok, ]
      cand0 <- cand0[order(cand0$width, cand0$mid_dist, na.last = TRUE), ]
      if (nrow(cand0) == 0L) {
        return(s2::as_s2_geography(NA_character_))
      }
      brm <- cand0[1, ]
      geocode_interpolate_range(sn, brm, offset)
    }) |>
    do.call(c, args = _)

  candidates <- geocode_zip_candidates(
    x,
    zip_variants = zip_variants,
    zip_variant = zip_variant,
    place_zip_variants = place_zip_variants,
    place_zip_variant = place_zip_variant
  )
  place_rows <- unique(candidates$input_row[
    candidates$source_zip_variant %in% place_zip_variant_choices()
  ])
  if (length(place_rows) > 0L) {
    place_out <- geocode_zip_place_candidates(
      x,
      candidates = candidates,
      input_rows = place_rows,
      offset = offset,
      street_match_args = street_match_args,
      year = year,
      version = version,
      preloaded_ref = rbind(ref_exact, ref_variant),
      loaded_zips = c(zpcd, loaded_variant_zipcodes)
    )
    out$matched_zipcode[place_rows] <- place_out$matched_zipcode
    out$matched_street[place_rows] <- place_out$matched_street
    out$matched_geography[place_rows] <- place_out$matched_geography
  }

  out
}

geocode_zip_place_candidates <- function(
  x,
  candidates,
  input_rows,
  offset,
  street_match_args,
  year,
  version,
  preloaded_ref,
  loaded_zips
) {
  out <- geocode_no_match(x[input_rows])
  candidates <- candidates[candidates$input_row %in% input_rows, , drop = FALSE]
  candidate_zips <- unique(candidates$ZIP)
  missing_zips <- setdiff(candidate_zips, loaded_zips)
  ref_add <- if (length(missing_zips) > 0L) {
    taf(missing_zips, map = TRUE, year = year, version = version)
  } else {
    preloaded_ref[0, , drop = FALSE]
  }
  ref <- rbind(preloaded_ref, ref_add)
  ref <- ref[ref$ZIP %in% candidate_zips, , drop = FALSE]
  if (nrow(ref) == 0L) {
    return(out)
  }
  ref$source_row <- seq_len(nrow(ref))

  for (out_row in seq_along(input_rows)) {
    input_row <- input_rows[[out_row]]
    row_candidates <- candidates[
      candidates$input_row == input_row,
      ,
      drop = FALSE
    ]
    tier_ranks <- sort(unique(row_candidates$source_zip_variant_rank))
    street_only <- NULL
    best_range <- NULL
    number <- to_int(x@number@digits[[input_row]])

    for (tier_rank in tier_ranks) {
      tier_candidates <- row_candidates[
        row_candidates$source_zip_variant_rank == tier_rank,
        ,
        drop = FALSE
      ]
      tier_ref <- ref[ref$ZIP %in% tier_candidates$ZIP, , drop = FALSE]
      if (nrow(tier_ref) == 0L) {
        next
      }
      tier_ref$candidate_rank <- tier_candidates$candidate_rank[
        match(tier_ref$ZIP, tier_candidates$ZIP)
      ]
      tier_ref <- tier_ref[
        order(tier_ref$candidate_rank, tier_ref$ZIP, tier_ref$source_row),
        ,
        drop = FALSE
      ]
      tier_streets <- geocode_unique_ref_streets(tier_ref)
      matched_street <- do.call(
        match_addr_street,
        c(
          list(
            x = x@street[input_row],
            y = tier_streets$addr_street
          ),
          street_match_args
        )
      )
      matched_key <- geocode_street_key(matched_street)
      if (
        length(matched_street) == 0L ||
          is.na(matched_key) ||
          matched_key == ""
      ) {
        next
      }

      matched_ref <- tier_ref[
        geocode_street_key(tier_ref$addr_street) == matched_key,
        ,
        drop = FALSE
      ]
      if (nrow(matched_ref) == 0L) {
        next
      }
      if (is.null(street_only)) {
        street_only <- list(
          zipcode = matched_ref$ZIP[[1]],
          street = matched_street
        )
      }
      if (is.na(number)) {
        next
      }

      number_parity <- if (number %% 2 == 0) "E" else "O"
      has_range <- !is.na(matched_ref$FROMHN) & !is.na(matched_ref$TOHN)
      in_range <- has_range &
        number >= pmin(matched_ref$FROMHN, matched_ref$TOHN) &
        number <= pmax(matched_ref$FROMHN, matched_ref$TOHN)
      parity_ok <- in_range &
        (is.na(matched_ref$PARITY) |
          matched_ref$PARITY %in% c("B", number_parity))
      valid <- matched_ref[parity_ok, , drop = FALSE]
      if (nrow(valid) == 0L) {
        next
      }
      valid$parity_rank <- ifelse(
        valid$PARITY == number_parity,
        0L,
        ifelse(valid$PARITY == "B", 1L, 2L)
      )
      valid$width <- abs(valid$FROMHN - valid$TOHN)
      valid$mid_dist <- abs(number - (valid$FROMHN + valid$TOHN) / 2)
      valid <- valid[
        order(
          valid$parity_rank,
          valid$width,
          valid$mid_dist,
          valid$candidate_rank,
          valid$ZIP,
          valid$source_row,
          na.last = TRUE
        ),
        ,
        drop = FALSE
      ]
      best_range <- list(
        zipcode = valid$ZIP[[1]],
        street = matched_street,
        range = valid[1, , drop = FALSE],
        number = number
      )
      break
    }

    if (!is.null(best_range)) {
      out$matched_zipcode[[out_row]] <- best_range$zipcode
      out$matched_street[out_row] <- best_range$street
      out$matched_geography[out_row] <- geocode_interpolate_range(
        best_range$number,
        best_range$range,
        offset
      )
    } else if (!is.null(street_only)) {
      out$matched_zipcode[[out_row]] <- street_only$zipcode
      out$matched_street[out_row] <- street_only$street
    }
  }

  out
}

geocode_interpolate_range <- function(number, range, offset) {
  fraction <- geocode_range_fraction(number, range$FROMHN, range$TOHN)
  point <- s2::s2_interpolate_normalized(range$s2_geography, fraction)
  range_offset <- if (
    "OFFSET" %in%
      names(range) &&
      length(range$OFFSET) == 1L &&
      !is.na(range$OFFSET) &&
      range$OFFSET == "Y"
  ) {
    0
  } else {
    offset
  }
  side <- if ("side" %in% names(range)) range$side else NA_character_
  geocode_offset_point(
    point,
    range$s2_geography,
    fraction,
    side,
    range_offset
  )
}

geocode_unique_ref_streets <- function(x) {
  keep <- !duplicated(as.data.frame(x$addr_street, stringsAsFactors = FALSE))
  x[keep, c("ZIP", "addr_street"), drop = FALSE]
}

geocode_ref_range_index <- function(x) {
  if (nrow(x) == 0L) {
    return(list())
  }
  split(seq_len(nrow(x)), geocode_ref_range_key(x$ZIP, x$addr_street))
}

geocode_ref_range_rows <- function(index, zipcode, street) {
  rows <- index[[geocode_ref_range_key(zipcode, street)]]
  if (is.null(rows)) {
    integer()
  } else {
    rows
  }
}

geocode_ref_range_key <- function(zipcode, street) {
  paste(zipcode, geocode_street_key(street), sep = "\r")
}

geocode_street_key <- function(x) {
  format(x)
}

validate_geocode_offset <- function(offset) {
  stopifnot(
    "offset must be numeric" = is.numeric(offset),
    "offset must be length one" = length(offset) == 1L,
    "offset must not be missing" = !is.na(offset),
    "offset must be finite" = is.finite(offset),
    "offset must be non-negative" = offset >= 0
  )
}

geocode_range_fraction <- function(number, from, to) {
  if (is.na(number) || is.na(from) || is.na(to)) {
    return(NA_real_)
  }
  if (from == to) {
    return(0.5)
  }
  max(0, min(1, (number - from) / (to - from)))
}

geocode_offset_point <- function(point, line, fraction, side, offset) {
  if (offset == 0 || is.na(side) || !side %in% c("L", "R")) {
    return(point)
  }

  bearing <- geocode_line_bearing(line, fraction)
  if (is.na(bearing)) {
    return(point)
  }

  offset_bearing <- bearing + if (side == "L") -90 else 90
  geocode_direct_point(point, offset_bearing, offset)
}

geocode_line_bearing <- function(line, fraction) {
  delta <- 1e-6
  from <- s2::s2_interpolate_normalized(line, max(0, fraction - delta))
  to <- s2::s2_interpolate_normalized(line, min(1, fraction + delta))

  if (s2::s2_distance(from, to) == 0) {
    return(NA_real_)
  }

  geocode_bearing(from, to)
}

geocode_bearing <- function(from, to) {
  from_lon <- geocode_degrees_to_radians(s2::s2_x(from))
  from_lat <- geocode_degrees_to_radians(s2::s2_y(from))
  to_lon <- geocode_degrees_to_radians(s2::s2_x(to))
  to_lat <- geocode_degrees_to_radians(s2::s2_y(to))

  d_lon <- to_lon - from_lon
  x <- sin(d_lon) * cos(to_lat)
  y <- cos(from_lat) * sin(to_lat) - sin(from_lat) * cos(to_lat) * cos(d_lon)

  geocode_radians_to_degrees(atan2(x, y))
}

geocode_direct_point <- function(point, bearing, distance) {
  radius <- s2::s2_earth_radius_meters()
  angular_distance <- distance / radius
  lon <- geocode_degrees_to_radians(s2::s2_x(point))
  lat <- geocode_degrees_to_radians(s2::s2_y(point))
  bearing <- geocode_degrees_to_radians(bearing)

  out_lat <- asin(
    sin(lat) *
      cos(angular_distance) +
      cos(lat) * sin(angular_distance) * cos(bearing)
  )
  out_lon <- lon +
    atan2(
      sin(bearing) * sin(angular_distance) * cos(lat),
      cos(angular_distance) - sin(lat) * sin(out_lat)
    )

  s2::s2_geog_point(
    geocode_normalize_longitude(geocode_radians_to_degrees(out_lon)),
    geocode_radians_to_degrees(out_lat)
  )
}

geocode_degrees_to_radians <- function(x) {
  x * pi / 180
}

geocode_radians_to_degrees <- function(x) {
  x * 180 / pi
}

geocode_normalize_longitude <- function(x) {
  ((x + 540) %% 360) - 180
}


# The notice is delayed until data is actually missing, and is shown once per
# R session. stow remains responsible for downloading and retaining sources.
geocode_data_state <- new.env(parent = emptyenv())
geocode_data_state$notice_shown <- FALSE

geocode_data_notice <- function(missing, year) {
  if (nrow(missing) == 0L || geocode_data_state$notice_shown) {
    return(invisible(NULL))
  }
  message(
    "geocode() will install TIGER data for ",
    length(unique(missing$county_fips)), " missing county/counties (", year, ").\n",
    "Enabled ZIP and place variants can require counties beyond the input ZIPs.\n",
    "Source ZIPs are retained by stow; processed Parquet files are stored under:\n  ",
    tools::R_user_dir("addr", "data"), "\n",
    "Use stow::stow_info(package = 'addr') and taf_manifest() to inspect retained data; ",
    "see ?taf_remove for cleanup. Set taf_install = FALSE to use installed data only."
  )
  geocode_data_state$notice_shown <- TRUE
  invisible(NULL)
}
