# A release history in the shape returned by fetch_cran_releases()
mock_release_history <- function() {
  data.frame(
    version = c("0.9.0", "1.0.0", "1.1.0", "1.2.0", "2.0.0", "2.0.1"),
    date = Sys.Date() - c(2000L, 1500L, 900L, 400L, 200L, 30L)
  )
}

local_release_pkg <- function(history, on_bioc = FALSE, env = parent.frame()) {
  testthat::local_mocked_bindings(
    fetch_cran_releases = function(name) history,
    is_on_bioconductor = function(name) on_bioc,
    .package = "val.meter",
    .env = env
  )
  pkg(
    cran_repo_resource(
      package = "relpkg",
      repo = "https://cloud.r-project.org/"
    ),
    permissions = permissions("network")
  )
}

describe("count_major_version_bumps", {
  it("counts increases of the major version", {
    expect_identical(
      count_major_version_bumps(c("0.9.0", "1.0.0", "1.2.0", "2.0.0")),
      2L
    )
  })

  it("is zero for fewer than two releases", {
    expect_identical(count_major_version_bumps(character(0L)), 0L)
    expect_identical(count_major_version_bumps("1.0.0"), 0L)
  })

  it("compares versions numerically, not as strings", {
    expect_identical(count_major_version_bumps(c("9.0.0", "10.0.0")), 1L)
  })

  it("accepts two-number and dash-separated versions", {
    expect_identical(count_major_version_bumps(c("0.9", "1.0-1", "2.1")), 2L)
  })

  it("ignores versions that cannot be parsed", {
    expect_identical(count_major_version_bumps(c("1.0", "3.0b8a-2", "2.0")), 1L)
  })

  it("is NA with a warning for calendar versioning", {
    expect_warning(
      bumps <- count_major_version_bumps(c("2025.12.1", "2026.09.0")),
      "calendar versioning"
    )
    expect_identical(bumps, NA_integer_)
  })
})

describe("fetch_cran_releases", {
  # minimal stand-ins for tools::CRAN_current_db() / CRAN_archive_db()
  local_cran_dbs <- function(env = parent.frame()) {
    current <- data.frame(
      mtime = as.POSIXct(c("2026-01-05", "2025-03-01"), tz = "UTC"),
      row.names = c("relpkg_2.0.0.tar.gz", "relpkg.extra_0.1.tar.gz")
    )
    archive <- list(relpkg = data.frame(
      mtime = as.POSIXct(
        c("2024-02-01", "2023-06-10", "2022-01-01", "2021-01-01"),
        tz = "UTC"
      ),
      # the last two are "ancestry" tarballs of other packages, as CRAN's
      # archive database records for some packages (e.g. cxxPack, calibFit)
      row.names = c(
        "relpkg/relpkg_1.1-2.tar.gz", "relpkg/relpkg_1.0.tar.gz",
        "relpkg/Ancestry/Relpkg_0.1.tar.gz", "relpkg/relpkgold_0.9.tar.gz"
      )
    ))
    testthat::local_mocked_bindings(
      cran_release_dbs = function() list(current = current, archive = archive),
      .package = "val.meter",
      .env = env
    )
  }

  it("combines current and archived releases, oldest first", {
    local_cran_dbs()
    releases <- fetch_cran_releases("relpkg")
    expect_identical(releases$version, c("1.0", "1.1-2", "2.0.0"))
    expect_identical(
      releases$date,
      as.Date(c("2023-06-10", "2024-02-01", "2026-01-05"))
    )
  })

  it("does not match packages sharing a name prefix", {
    local_cran_dbs()
    releases <- fetch_cran_releases("relpkg.extra")
    expect_identical(releases$version, "0.1")
    # no archived versions: dates must still be dates (regression)
    expect_identical(releases$date, as.Date("2025-03-01"))
  })

  it("ignores archived tarballs of other packages", {
    local_cran_dbs()
    expect_identical(
      fetch_cran_releases("relpkg")$version,
      c("1.0", "1.1-2", "2.0.0")
    )
  })

  it("has zero rows for a package never on CRAN", {
    local_cran_dbs()
    expect_identical(nrow(fetch_cran_releases("notapkg")), 0L)
  })
})

describe("cran_releases_frame", {
  it("sorts releases oldest first", {
    releases <- cran_releases_frame(
      version = c("1.1.0", "1.0.0"),
      date = as.Date(c("2025-06-01", "2024-01-01"))
    )
    expect_identical(releases$version, c("1.0.0", "1.1.0"))
  })

  it("has zero rows by default", {
    releases <- cran_releases_frame()
    expect_identical(nrow(releases), 0L)
    expect_s3_class(releases$date, "Date")
  })
})

describe("release metrics", {
  it("are derived from the release history", {
    p <- local_release_pkg(mock_release_history())

    expect_identical(p$cran_release_count, 6L)
    expect_identical(p$cran_major_version_bump_count, 2L)
    expect_identical(
      p$cran_latest_release_date,
      format(Sys.Date() - 30L)
    )
  })

  it("count recent releases within the release_window option", {
    p <- local_release_pkg(mock_release_history())
    expect_identical(p$cran_release_count_recent, 2L)

    withr::local_options(val.meter.release_window = 1000L)
    p <- local_release_pkg(mock_release_history())
    expect_identical(p$cran_release_count_recent, 4L)
  })

  it("warn when the package is also on Bioconductor", {
    p <- local_release_pkg(mock_release_history(), on_bioc = TRUE)
    expect_warning(p$cran_releases, "also published on Bioconductor")
  })

  it("do not warn for a Bioconductor-only package with no CRAN history", {
    p <- local_release_pkg(cran_releases_frame(), on_bioc = TRUE)
    expect_no_warning(p$cran_releases)
  })

  it("handle a package that was never on CRAN", {
    p <- local_release_pkg(cran_releases_frame())

    expect_identical(p$cran_release_count, 0L)
    expect_identical(p$cran_release_count_recent, 0L)
    expect_identical(p$cran_major_version_bump_count, 0L)
    expect_identical(p$cran_latest_release_date, NA_character_)
  })

  it("are derived for an installed package, not only a CRAN listing", {
    local_mocked_bindings(
      fetch_cran_releases = function(name) mock_release_history(),
      is_on_bioconductor = function(name) FALSE,
      .package = "val.meter"
    )
    path <- withr::local_tempdir()
    writeLines(
      c("Package: relpkg", "Version: 2.0.1"),
      file.path(path, "DESCRIPTION")
    )
    p <- pkg(
      install_resource(package = "relpkg", version = "2.0.1", path = path),
      permissions = permissions("network")
    )
    expect_identical(p$cran_release_count, 6L)
  })

  it("generate plausible mock data for a mock resource (offline)", {
    p <- pkg(
      mock_resource(package = "fakepkg", version = "1.2.3"),
      permissions("network")
    )
    expect_type(p$cran_release_count, "integer")
    expect_gte(p$cran_release_count, 1L)
    expect_type(p$cran_latest_release_date, "character")
  })

  it("are registered as metrics", {
    expect_true(all(c(
      "cran_release_count", "cran_release_count_recent",
      "cran_latest_release_date", "cran_major_version_bump_count"
    ) %in% names(metrics())))
    expect_false("cran_releases" %in% names(metrics()))
  })
})

describe("caching of package listings", {
  it("caches a CRAN failure instead of retrying it", {
    calls <- 0L
    withr::local_envvar(R_CRAN_SRC = "https://cran.invalid/test-cache")
    local_mocked_bindings(
      CRAN_current_db = function(...) {
        calls <<- calls + 1L
        stop("unreachable")
      },
      .package = "tools"
    )
    on.exit(rm(
      list = "https://cran.invalid/test-cache",
      envir = cran_release_db_cache
    ), add = TRUE)
    expect_error(cran_release_dbs(), "could not be read")
    expect_error(cran_release_dbs(), "could not be read")
    expect_identical(calls, 1L)
  })

  it("warns once and continues when Bioconductor cannot be reached", {
    withr::local_options(val.meter.bioc_repos = "https://bioc.invalid/test")
    local_mocked_bindings(
      viable_revdep_packages = function(repos) stop("unreachable"),
      .package = "val.meter"
    )
    on.exit(rm(
      list = "https://bioc.invalid/test",
      envir = bioc_package_cache
    ), add = TRUE)
    expect_warning(
      expect_false(is_on_bioconductor("relpkg")),
      "could not be read"
    )
    expect_no_warning(expect_false(is_on_bioconductor("relpkg")))
  })
})
