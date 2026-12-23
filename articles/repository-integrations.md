# Repository Integrations

``` css
[data-bs-theme="dark"] main img {
  filter: invert(1);
}
```

`val.meter` is intended to support a variety of use cases, from
individuals who are trying to appraise packages, to organizations trying
to consistently impose a package policy, to serving repositories of
package metadata.

In these examples, we’ll simulate a cohort of packages to support the
testing and deployment of cohort-wide package policies - providing a
representation of an end product without all the work to get there. Here
we’ll build a cohort of generated packages and provide some heuristics
across all of them.

## Generating random packages

`val.meter` provides a few tools for simulation,
[`random_pkg()`](https://pharmar.github.io/val.meter/reference/random_pkg.md)
and
[`random_pkgs()`](https://pharmar.github.io/val.meter/reference/random_pkg.md),
differing only in whether you want to simulate a single or collection of
packages.

``` r

p <- random_pkg(permissions = TRUE)
metrics(p)
#> $lint_count
#> [1] 9
#> 
#> $has_current_news
#> [1] TRUE
#> 
#> $lint_free_fraction
#> [1] 0.7190984
#> 
#> $vignette_count
#> [1] 3
#> 
#> $r_cmd_check_error_count
#> [1] 1
#> 
#> $test_line_coverage_fraction
#> [1] 0.9370817
#> 
#> $test_expression_coverage_fraction
#> [1] 0.3868454
#> 
#> $exports_help_coverage
#> [1] 0.9961079
#> 
#> $downloads_total
#> [1] 4980
#> 
#> $cran_reverse_dependencies_count
#> [1] 3
#> 
#> $help_pages_with_examples_count
#> [1] 38
#> 
#> $has_recognized_source
#> [1] TRUE
#> 
#> $help_examples_coverage
#> [1] 0.8532169
#> 
#> $dependency_count
#> [1] 0
#> 
#> $has_website
#> [1] FALSE
#> 
#> $bioc_reverse_dependencies_count
#> [1] 5
```

``` r

sapply(
  random_pkgs(n = 3, permissions = TRUE),
  function(pkg) pkg$name
)
#> [1] "daRing"         "stRong"         "gg.fulfillment"
```

## Generating a repostiroy

`pkg` objects provide an implementation of `to_dcf`, allowing them to be
encoded as a `PACKAGES` file - the same format used by repositories like
CRAN to distribute a listing of packages and package data.

``` r

# igraph is required if we want to simulate sensible package dependencies
requireNamespace("igraph")

# generate some random packages
ps <- random_pkgs(n = 3, permissions = TRUE)

# output DCF files
dcf_str <- to_dcf(ps)
cat(dcf_str, "\n")
#> Package: uplyr
#> Version: 3.5.1
#> Depends: R
#> Imports: pRotection
#> Suggests: rsuperiorAmaze
#> License: Phony License
#> MD5sum: 47df0742fca9d8b70dfbc514a200415e
#> Metric/lint_count@R: 8
#> Metric/has_current_news@R: TRUE
#> Metric/lint_free_fraction@R: 0.709627812658437
#> Metric/vignette_count@R: 1
#> Metric/r_cmd_check_error_count@R: 1
#> Metric/test_line_coverage_fraction@R: 0.979834194655802
#> Metric/test_expression_coverage_fraction@R: 0.915712008308542
#> Metric/exports_help_coverage@R: 0.848985597491264
#> Metric/downloads_total@R: 285617
#> Metric/cran_reverse_dependencies_count@R: 1
#> Metric/help_pages_with_examples_count@R: 29
#> Metric/has_recognized_source@R: TRUE
#> Metric/help_examples_coverage@R: 0.88140973483678
#> Metric/dependency_count@R: 2
#> Metric/has_website@R: FALSE
#> Metric/bioc_reverse_dependencies_count@R: 2
#> 
#> Package: rsuperiorAmaze
#> Version: 0.5.1
#> Depends: R
#> LinkingTo: pRotection
#> License: Phony License
#> MD5sum: 5c6557f2e87b2f2f4dff62a875f544e8
#> Metric/lint_count@R: 11
#> Metric/has_current_news@R: TRUE
#> Metric/lint_free_fraction@R: 0.798795149102807
#> Metric/vignette_count@R: 6
#> Metric/r_cmd_check_error_count@R: 0
#> Metric/test_line_coverage_fraction@R: 0
#> Metric/test_expression_coverage_fraction@R: 0.977402395122923
#> Metric/exports_help_coverage@R: 0.877912807604298
#> Metric/downloads_total@R: 815
#> Metric/cran_reverse_dependencies_count@R: 4
#> Metric/help_pages_with_examples_count@R: 7
#> Metric/has_recognized_source@R: TRUE
#> Metric/help_examples_coverage@R: 0.832576230634004
#> Metric/dependency_count@R: 2
#> Metric/has_website@R: FALSE
#> Metric/bioc_reverse_dependencies_count@R: 3
#> 
#> Package: pRotection
#> Version: 0.5
#> Depends: R
#> License: Phony License
#> MD5sum: 7797202ffc06d2dac4f94dde5cbc133c
#> Metric/lint_count@R: 9
#> Metric/has_current_news@R: FALSE
#> Metric/lint_free_fraction@R: 0.818922986532561
#> Metric/vignette_count@R: 6
#> Metric/r_cmd_check_error_count@R: 0
#> Metric/test_line_coverage_fraction@R: 0.942731773242664
#> Metric/test_expression_coverage_fraction@R: 0.977703069240528
#> Metric/exports_help_coverage@R: 0.987630537385121
#> Metric/downloads_total@R: 5297
#> Metric/cran_reverse_dependencies_count@R: 2
#> Metric/help_pages_with_examples_count@R: 29
#> Metric/has_recognized_source@R: TRUE
#> Metric/help_examples_coverage@R: 0.907298101810738
#> Metric/dependency_count@R: 1
#> Metric/has_website@R: FALSE
#> Metric/bioc_reverse_dependencies_count@R: 0
```

## Pulling package metadata from a package repository

What’s more, we can also reconstruct our package objects from this
`PACKAGES` file format.

``` r

ps <- pkgs_from_dcf(dcf_str)
```

This exposes the package metadata through a convenient and familiar
interface, allowing full access to metric metadata.

However, these new package objects differ from their original objects in
a few important ways. First, their source isn’t reconstructed. However
you produced the text output, we no longer have an explicit record of
that process. All we know by the time we re-build our package objects is
the hash of the built file from some unknown origin. Second,
intermediate data is not reconstructed. This includes any logs or
computational intermediate data such as full `R CMD check` results. All
we have are the derived metrics. Finally, any errors raised by
`val.meter` are preserved, but their call stacks are lost in this
process. If you do want to preserve rich metadata, it is recommended to
save full data objects for posterity.

## Analysing our repository

Let’s imagine that we want to use this repository metadata to make an
informed decision about packages.

We’ll start by re-simulating a larger cohort of packages so that our
anlaysis produces something more interesting.

``` r

n100pkgs <- random_pkgs(n = 100, permissions = TRUE)
```

And just to show that we can derive this data from a representative
`PACKAGES` file, we’ll write out and read back in our data from text
format.

``` r

dcf <- to_dcf(n100pkgs)
n100pkgs <- pkgs_from_dcf(dcf)
```

Finally, we can take a look at how our packages fair.

``` r

# read in packages as a data.frame
df <- as.data.frame(n100pkgs)

# small helper for calculating percentiles
percentile <- function(x, ...) ecdf(x, ...)(x)

# calculate and filter on package dependency count percentiles
df$dependency_percentile <- percentile(df$dependency_count)

# find our packages with the most dependencies
df$package[df$dependency_percentile > 0.95]
#>  [1] "dexteRous"                 "diff.Affluence"           
#>  [3] "ggchemistry"               "ShinyPeach"               
#>  [5] "ivplyr"                    "excitedrobustfaithfulness"
#>  [7] "bayessupremacy"            "stratimmensetensor"       
#>  [9] "spaceProsperityR"          "affoRdable"               
#> [11] "testGaiety"                "smart.distribution"       
#> [13] "alluRing"
```

``` r

options(scipen = 10)
plot(
  xlab = "Percently",
  x = df$dependency_percentile,
  ylab = "Dependency Count",
  y = df$dependency_count
)
```

![An example of dependency counts distributed over their percentiles,
showcasing a mostly linear character. The plot is randomly generated, so
exact characteristics may
vary.](repository-integrations_files/figure-html/analysis-2-1.svg)
