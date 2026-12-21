# A release history in the shape returned by fetch_cran_releases()
mock_release_history <- function() {
  data.frame(
    version = c("0.9.0", "1.0.0", "1.1.0", "1.2.0", "2.0.0", "2.0.1"),
    date = Sys.Date() - c(2000L, 1500L, 900L, 400L, 200L, 30L)
  )
}

local_release_pkg <- function(history, env = parent.frame()) {
  testthat::local_mocked_bindings(
    fetch_cran_releases = function(name) history,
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
