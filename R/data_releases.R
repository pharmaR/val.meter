#' @include impl_data.R

# CRAN release history metrics implementation

#' Fetch a package's CRAN release history
#'
#' Queries the \href{https://crandb.r-pkg.org}{crandb} API (the R-hub CRAN
#' metadata database, from the same family of services as the cranlogs API used
#' for download counts), which records the publication time of every version a
#' package has had on CRAN, including archived ones.
#'
#' @param name `character(1L)` package name.
#' @return A `data.frame` with columns `version` (`character`) and `date`
#'   (`Date`), one row per release, oldest first. A package that has never been
#'   on CRAN has zero rows.
#' @noRd
#' @importFrom httr2 request req_error req_perform resp_status resp_body_json
fetch_cran_releases <- function(name) {
  url <- sprintf("https://crandb.r-pkg.org/%s/all", utils::URLencode(name))
  resp <- httr2::request(url) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()

  status <- httr2::resp_status(resp)
  if (status == 404L) {
    return(cran_releases_frame())
  }
  if (status >= 400L) {
    stop(fmt("crandb request for {.pkg {name}} failed with HTTP {status}"))
  }

  timeline <- httr2::resp_body_json(resp)$timeline
  if (!length(timeline)) {
    return(cran_releases_frame())
  }

  cran_releases_frame(
    version = names(timeline),
    date = as.Date(substr(unlist(timeline, use.names = FALSE), 1L, 10L))
  )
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
#' @param versions `character` versions, in release order.
#' @return `integer(1L)` number of releases whose major version is greater than
#'   that of the release before it (e.g. `1.4.2` to `2.0.0`).
#' @noRd
count_major_version_bumps <- function(versions) {
  if (length(versions) < 2L) {
    return(0L)
  }
  major <- vapply(
    package_version(versions, strict = FALSE),
    function(v) as.integer(unlist(v)[[1L]]),
    integer(1L)
  )
  sum(diff(major) > 0L, na.rm = TRUE)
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
    "publication date, as recorded by the",
    "\\href{https://crandb.r-pkg.org}{crandb} API."
  )
)

impl_data(
  "cran_releases",
  for_resource = class_resource,
  function(pkg, resource, field, ...) {
    # the CRAN release history does not depend on where this package came
    # from, so it is fetched for any resource
    fetch_cran_releases(pkg$name)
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
    "changes."
  ),
  function(pkg, resource, field, ...) {
    count_major_version_bumps(pkg$cran_releases$version)
  }
)
