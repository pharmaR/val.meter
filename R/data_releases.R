#' @include impl_data.R

# CRAN release history metrics implementation

# CRAN's package databases, cached for the session per CRAN source URL
cran_release_db_cache <- new.env(parent = emptyenv())
# Bioconductor package listings, cached for the session per set of repos
bioc_package_cache <- new.env(parent = emptyenv())

#' CRAN's current and archived package databases
#'
#' Wraps [`tools::CRAN_current_db()`] and [`tools::CRAN_archive_db()`], CRAN's
#' own record of every source tarball it has published. Both honour the
#' `R_CRAN_SRC` environment variable, so an internal CRAN mirror can be used.
#' The archive database is large (over 100 MB in memory), so both are fetched
#' once per session and cached.
#'
#' @return `list(current = <data.frame>, archive = <list of data.frames>)`.
#' @noRd
cran_release_dbs <- function() {
  key <- Sys.getenv("R_CRAN_SRC", "default")
  if (is.null(cran_release_db_cache[[key]])) {
    # cache failures too, so an unreachable CRAN is not re-downloaded (100+ MB)
    # for every package
    cran_release_db_cache[[key]] <- tryCatch(
      list(
        current = tools::CRAN_current_db(),
        archive = tools::CRAN_archive_db()
      ),
      error = identity
    )
  }
  dbs <- cran_release_db_cache[[key]]
  if (inherits(dbs, "error")) {
    stop(paste(
      "CRAN package databases could not be read:",
      conditionMessage(dbs)
    ))
  }
  dbs
}

#' Fetch a package's CRAN release history
#'
#' Reads every version of the package from CRAN's current and archived package
#' databases (see `cran_release_dbs()`), dated by the publication time of each
#' source tarball.
#'
#' @param name `character(1L)` package name.
#' @return A `data.frame` with columns `version` (`character`) and `date`
#'   (`Date`), one row per release, oldest first. A package that has never been
#'   on CRAN has zero rows.
#' @noRd
fetch_cran_releases <- function(name) {
  dbs <- cran_release_dbs()
  archived <- dbs$archive[[name]]
  # package names cannot contain "_", so the prefix identifies the package
  current <- dbs$current[
    startsWith(rownames(dbs$current), paste0(name, "_")), ,
    drop = FALSE
  ]

  # rbind() rather than c(): c(NULL, <POSIXct>) drops the date-time class
  # when the package has no archived versions
  tarballs <- rbind(
    archived[, "mtime", drop = FALSE],
    current[, "mtime", drop = FALSE]
  )
  if (!NROW(tarballs)) {
    return(cran_releases_frame())
  }

  # the archive also lists "ancestry" tarballs published under other names
  # (e.g. cxxPack's entry holds Rcpp_* files), so keep exact matches only
  escaped <- gsub(".", "\\.", name, fixed = TRUE)
  pattern <- sprintf("^%s_(.+)\\.tar\\.gz$", escaped)
  files <- basename(rownames(tarballs))
  is_own <- grepl(pattern, files)
  cran_releases_frame(
    version = sub(pattern, "\\1", files[is_own]),
    date = as.Date(tarballs$mtime[is_own])
  )
}

#' Is a package published on Bioconductor?
#'
#' Used to flag packages that moved between CRAN and Bioconductor, whose CRAN
#' history may not include their latest releases. The Bioconductor package
#' listing is cached for the session.
#'
#' @param name `character(1L)` package name.
#' @return `TRUE` or `FALSE`; `FALSE` if Bioconductor cannot be reached.
#' @noRd
is_on_bioconductor <- function(name) {
  repos <- get_bioc_repos()
  key <- paste(repos, collapse = " ")
  if (is.null(bioc_package_cache[[key]])) {
    bioc_package_cache[[key]] <- tryCatch(
      rownames(viable_revdep_packages(repos = repos)),
      error = function(e) {
        cli::cli_warn(c(
          "Bioconductor package listing could not be read.",
          "i" = "Packages that moved to Bioconductor will not be flagged.",
          "x" = conditionMessage(e)
        ))
        character(0L)
      }
    )
  }
  name %in% bioc_package_cache[[key]]
}

#' Construct a release history data.frame, sorted oldest first
#' @noRd
cran_releases_frame <- function(
  version = character(0L),
  date = as.Date(character(0L))
) {
  releases <- data.frame(version = version, date = date)
  releases <- releases[order(releases$date), , drop = FALSE]
  rownames(releases) <- NULL
  releases
}

#' Count increases of the major version across a release history
#'
#' R only requires versions to be two or more numbers, so not every package
#' follows semantic versioning. Some use calendar versions (e.g. `2026.09.1`),
#' whose first number is a year rather than a major version; for those the
#' count is meaningless, so `NA` is returned with a warning. Only four-digit
#' years are recognised: two-digit calendar versions (e.g. `22.9`) cannot be
#' told apart from ordinary major versions. Versions that cannot be parsed
#' (old archives have some, e.g. `3.0b8a-2`) are ignored.
#'
#' @param versions `character` versions, in release order.
#' @return `integer(1L)` number of releases whose major version is greater than
#'   that of the release before it (e.g. `1.4.2` to `2.0.0`), or `NA` for
#'   calendar versioning.
#' @noRd
count_major_version_bumps <- function(versions) {
  if (length(versions) < 2L) {
    return(0L)
  }
  major <- vapply(
    package_version(versions, strict = FALSE),
    function(v) {
      parts <- unlist(v)
      if (length(parts)) as.integer(parts[[1L]]) else NA_integer_
    },
    integer(1L)
  )
  is_calendar <- !is.na(major) & major >= 1000L
  if (any(is_calendar)) {
    cli::cli_warn(c(
      paste(
        "Versions look like calendar versioning",
        "(e.g. {.val {versions[is_calendar][[1L]]}})."
      ),
      "i" = "Major version bumps cannot be counted, returning {.val {NA}}."
    ))
    return(NA_integer_)
  }
  major <- major[!is.na(major)]
  sum(diff(major) > 0L)
}

impl_data(
  "cran_releases",
  class = class_data.frame,
  metric = FALSE,
  tags = c("lifecycle management", "transient", "version-independent"),
  permissions = c("network"),
  title = "CRAN Release History",
  description = paste(
    "Every version of the package published on \\acronym{CRAN}, with its",
    "publication date, from \\acronym{CRAN}'s own package databases",
    "(honouring \\code{R_CRAN_SRC} for internal mirrors). Warns when the",
    "package is also published on \\acronym{BioConductor}, as its latest",
    "releases may not be on \\acronym{CRAN}."
  )
)

impl_data(
  "cran_releases",
  for_resource = class_resource,
  function(pkg, resource, field, ...) {
    # the CRAN release history does not depend on where this package came
    # from, so it is fetched for any resource
    releases <- fetch_cran_releases(pkg$name)
    # e.g. STATegRa moved from CRAN to Bioconductor: its last CRAN release is
    # not its last release
    if (nrow(releases) > 0L && is_on_bioconductor(pkg$name)) {
      cli::cli_warn(c(
        "{.pkg {pkg$name}} is also published on Bioconductor.",
        "i" = "Its CRAN release history may not include its latest releases."
      ))
    }
    releases
  }
)

impl_data(
  "cran_releases",
  for_resource = mock_resource,
  function(pkg, resource, field, ...) {
    # simulate a release history of a few versions over the past years
    n <- rpois(1L, 6L) + 1L
    major <- cumsum(c(0L, rbinom(n - 1L, 1L, 0.15)))
    minor <- stats::ave(seq_len(n), major, FUN = seq_along) - 1L
    days_ago <- sort(sample.int(3650L, n), decreasing = TRUE)
    cran_releases_frame(
      version = paste(major, minor, 0L, sep = "."),
      date = Sys.Date() - days_ago
    )
  }
)


impl_data(
  "cran_release_count",
  class = class_integer,
  metric = TRUE,
  tags = c("lifecycle management", "transient", "version-independent"),
  permissions = c(),
  title = "CRAN Release Count",
  description = paste(
    "The total number of versions of the package published on",
    "\\acronym{CRAN}, including archived versions. Zero if the package has",
    "never been on \\acronym{CRAN}."
  ),
  function(pkg, resource, field, ...) {
    nrow(pkg$cran_releases)
  }
)

impl_data(
  "cran_release_count_recent",
  class = class_integer,
  metric = TRUE,
  tags = c("lifecycle management", "transient", "version-independent"),
  permissions = c(),
  title = "Recent CRAN Release Count",
  description = paste(
    "The number of versions of the package published on \\acronym{CRAN}",
    "within the recent window set by the \\code{val.meter.release_window}",
    "option (in days, 365 by default). Indicates how actively the package",
    "currently ships new versions."
  ),
  function(pkg, resource, field, ...) {
    since <- Sys.Date() - opt("release_window")
    sum(pkg$cran_releases$date >= since)
  }
)

impl_data(
  "cran_latest_release_date",
  class = class_character,
  metric = TRUE,
  tags = c("lifecycle management", "transient", "version-independent"),
  permissions = c(),
  title = "Latest CRAN Release Date",
  description = paste(
    "The date (\\code{YYYY-MM-DD}) the most recent version of the package",
    "was published on \\acronym{CRAN}. \\code{NA} if the package has never",
    "been on \\acronym{CRAN}."
  ),
  function(pkg, resource, field, ...) {
    dates <- pkg$cran_releases$date
    if (!length(dates)) {
      return(NA_character_)
    }
    format(max(dates))
  }
)

impl_data(
  "cran_major_version_bump_count",
  class = class_integer,
  metric = TRUE,
  tags = c("lifecycle management", "transient", "version-independent"),
  permissions = c(),
  title = "CRAN Major Version Bump Count",
  description = paste(
    "The number of \\acronym{CRAN} releases that increased the major version",
    "(for example \\code{1.4.2} to \\code{2.0.0}), across the package's",
    "release history. Major version bumps conventionally signal breaking",
    "changes. \\code{NA} for packages using calendar versioning (for example",
    "\\code{2026.09.1}), where the first number is a year."
  ),
  function(pkg, resource, field, ...) {
    count_major_version_bumps(pkg$cran_releases$version)
  }
)
