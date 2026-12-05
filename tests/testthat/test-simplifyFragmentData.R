context("Simplification of fragment data (from NASIS)")

## related issues
# https://github.com/ncss-tech/soilDB/issues/57

## some complex data from NASIS phfrags table
d.single.hz <- structure(
  list(
    phiid = c(1202607L, 1202607L, 1202607L, 1202607L, 1202607L),
    fragvol = c(5, 30, 10, 30, 5),
    fragsize_l = c(2L, 76L, 76L, 2L, 251L),
    fragsize_r = c(
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_
    ),
    fragsize_h = c(75L, 250L, 250L, 75L, 600L),
    fragshp = structure(
      c(
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_
      ),
      levels = c("flat", "nonflat"),
      class = "factor"
    ),
    fraghard = structure(
      c(10L, 2L, 10L, 2L, 2L),
      levels = c(
        "noncemented",
        "indurated",
        "moderately cemented",
        "strongly cemented",
        "weakly cemented",
        "extremely weakly",
        "very weakly",
        "very strongly",
        "weakly",
        "moderately",
        "strongly",
        "extremely strong",
        "H",
        "S"
      ),
      class = "factor"
    )
  ),
  names = c(
    "phiid",
    "fragvol",
    "fragsize_l",
    "fragsize_r",
    "fragsize_h",
    "fragshp",
    "fraghard"
  ),
  row.names = 306:310,
  class = "data.frame"
)


## data from NASIS phfrags with NA fragvol
d.missing.fragvol <- structure(
  list(
    phiid = c(1386592L, 1386592L, 1386592L, 1386592L, 1386592L, 1386592L),
    fragvol = c(10, 10, 20, 20, 10, NA),
    fragsize_l = c(2L, 2L, 75L, 75L, 380L, NA),
    fragsize_r = c(
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_
    ),
    fragsize_h = c(75L, 75L, 380L, 380L, 600L, NA),
    fragshp = structure(
      c(1L, 1L, 1L, 1L, 1L, NA),
      levels = c("flat", "nonflat"),
      class = "factor"
    ),
    fraghard = structure(
      c(11L, 9L, 11L, 9L, 11L, NA),
      levels = c(
        "noncemented",
        "indurated",
        "moderately cemented",
        "strongly cemented",
        "weakly cemented",
        "extremely weakly",
        "very weakly",
        "very strongly",
        "weakly",
        "moderately",
        "strongly",
        "extremely strong",
        "H",
        "S"
      ),
      class = "factor"
    )
  ),
  names = c(
    "phiid",
    "fragvol",
    "fragsize_l",
    "fragsize_r",
    "fragsize_h",
    "fragshp",
    "fraghard"
  ),
  row.names = 1044:1049,
  class = "data.frame"
)

# all records are missing data
d.all.NA.fragvol <- d.missing.fragvol[6, ]


# no fragment size data, some records are NULL
d.missing.size <-
  structure(
    list(
      phiid = c(
        541527L,
        541528L,
        541529L,
        541530L,
        541543L,
        541544L,
        541545L,
        541546L,
        541547L,
        541548L,
        541549L,
        541550L
      ),
      fragvol = c(20, 30, 20, 8, 2, 2, 3, 5, 4, 4, NA, NA),
      fragsize_l = c(
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_
      ),
      fragsize_r = c(
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_
      ),
      fragsize_h = c(
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_,
        NA_integer_
      ),
      fragshp = structure(
        c(
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_
        ),
        levels = c("flat", "nonflat"),
        class = "factor"
      ),
      fraghard = structure(
        c(
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_,
          NA_integer_
        ),
        levels = c(
          "noncemented",
          "indurated",
          "moderately cemented",
          "strongly cemented",
          "weakly cemented",
          "extremely weakly",
          "very weakly",
          "very strongly",
          "weakly",
          "moderately",
          "strongly",
          "extremely strong",
          "H",
          "S"
        ),
        class = "factor"
      )
    ),
    names = c(
      "phiid",
      "fragvol",
      "fragsize_l",
      "fragsize_r",
      "fragsize_h",
      "fragshp",
      "fraghard"
    ),
    row.names = c(NA, 12L),
    class = "data.frame"
  )


test_that(".seive correctly skips / pads NA", {
  expect_equivalent(.sieve(diameter = c(NA, 55)), c(NA, 'gravel'))
})


test_that(".seive returns correct size class, nonflat, fragments", {
  
  expect_equivalent(.sieve(diameter = 4, flat = FALSE, para = FALSE), 'fine_gravel')
  expect_equivalent(.sieve(diameter = 6, flat = FALSE, para = FALSE), 'gravel')
  expect_equivalent(.sieve(diameter = 65, flat = FALSE, para = FALSE), 'gravel')
  expect_equivalent(.sieve(diameter = 74, flat = FALSE, para = FALSE), 'gravel')
  expect_equivalent(.sieve(diameter = 77, flat = FALSE, para = FALSE), 'cobbles')
  expect_equivalent(.sieve(diameter = 200, flat = FALSE, para = FALSE), 'cobbles')
  expect_equivalent(.sieve(diameter = 250, flat = FALSE, para = FALSE), 'stones')
  expect_equivalent(.sieve(diameter = 251, flat = FALSE, para = FALSE), 'stones')
  expect_equivalent(.sieve(diameter = 600, flat = FALSE, para = FALSE), 'boulders')
  expect_equivalent(.sieve(diameter = 601, flat = FALSE, para = FALSE), 'boulders')
  expect_equivalent(.sieve(diameter = 900, flat = FALSE, para = FALSE), 'boulders')
  expect_equivalent(.sieve(diameter = 1000, flat = FALSE, para = FALSE), 'boulders')
})


test_that("seive returns correct size class, flat, fragments", {
  
  expect_equivalent(.sieve(diameter = 4, flat = TRUE, para = FALSE), 'channers')
  expect_equivalent(.sieve(diameter = 149, flat = TRUE, para = FALSE), 'channers')
  expect_equivalent(.sieve(diameter = 151, flat = TRUE, para = FALSE), 'flagstones')
  expect_equivalent(.sieve(diameter = 300, flat = TRUE, para = FALSE), 'flagstones')
  expect_equivalent(.sieve(diameter = 379, flat = TRUE, para = FALSE), 'flagstones')
  expect_equivalent(.sieve(diameter = 381, flat = TRUE, para = FALSE), 'stones')
  expect_equivalent(.sieve(diameter = 599, flat = TRUE, para = FALSE), 'stones')
  expect_equivalent(.sieve(diameter = 601, flat = TRUE, para = FALSE), 'boulders')
  expect_equivalent(.sieve(diameter = 601, flat = TRUE, para = FALSE), 'boulders')
  expect_equivalent(.sieve(diameter = 900, flat = TRUE, para = FALSE), 'boulders')
  
})


test_that("seive returns correct size class, nonflat, parafragments", {
  
  expect_equivalent(.sieve(diameter = 4, flat = FALSE, para = TRUE), 'parafine_gravel')
  expect_equivalent(.sieve(diameter = 6, flat = FALSE, para = TRUE), 'paragravel')
  expect_equivalent(.sieve(diameter = 65, flat = FALSE, para = TRUE), 'paragravel')
  expect_equivalent(.sieve(diameter = 77, flat = FALSE, para = TRUE), 'paracobbles')
  expect_equivalent(.sieve(diameter = 200, flat = FALSE, para = TRUE), 'paracobbles')
  expect_equivalent(.sieve(diameter = 249, flat = FALSE, para = TRUE), 'paracobbles')
  expect_equivalent(.sieve(diameter = 251, flat = FALSE, para = TRUE), 'parastones')
  expect_equivalent(.sieve(diameter = 599, flat = FALSE, para = TRUE), 'parastones')
  expect_equivalent(.sieve(diameter = 601, flat = FALSE, para = TRUE), 'paraboulders')
  expect_equivalent(.sieve(diameter = 900, flat = FALSE, para = TRUE), 'paraboulders')
  expect_equivalent(.sieve(diameter = 1000, flat = FALSE, para = TRUE), 'paraboulders')
  
})


test_that("seive returns correct size class, flat, parafragments", {
  
  expect_equivalent(.sieve(diameter = 4, flat = TRUE, para = TRUE), 'parachanners')
  expect_equivalent(.sieve(diameter = 149, flat = TRUE, para = TRUE), 'parachanners')
  expect_equivalent(.sieve(diameter = 151, flat = TRUE, para = TRUE), 'paraflagstones')
  expect_equivalent(.sieve(diameter = 300, flat = TRUE, para = TRUE), 'paraflagstones')
  expect_equivalent(.sieve(diameter = 379, flat = TRUE, para = TRUE), 'paraflagstones')
  expect_equivalent(.sieve(diameter = 381, flat = TRUE, para = TRUE), 'parastones')
  expect_equivalent(.sieve(diameter = 599, flat = TRUE, para = TRUE), 'parastones')
  expect_equivalent(.sieve(diameter = 601, flat = TRUE, para = TRUE), 'paraboulders')
  expect_equivalent(.sieve(diameter = 601, flat = TRUE, para = TRUE), 'paraboulders')
  expect_equivalent(.sieve(diameter = 900, flat = TRUE, para = TRUE), 'paraboulders')
  
})


## new tests for rockFragmentSieve: missing frag sizes / unspecified class
test_that("rockFragmentSieve puts fragments without fragsize into 'unspecified' class", {
  
  d <- data.frame(fragvol=25, fragsize_l=NA, fragsize_r=NA, fragsize_h=NA, fragshp=NA, fraghard=NA)
  res <- .rockFragmentSieve(d)
  
  expect_equivalent(res$class, 'unspecified')
  
})


test_that("rockFragmentSieve assumptions are applied, results correct", {
  
  d <- data.frame(fragvol=NA, fragsize_l=NA, fragsize_r=50, fragsize_h=NA, fragshp=NA, fraghard=NA)
  res <- .rockFragmentSieve(d)
  
  # assumptions in the absence of fragment shape / hardness
  expect_equivalent(res$fragshp, 'nonflat')
  expect_equivalent(res$fraghard, 'strongly cemented')
  
  # correct class in the absence of fragment shape / hardness
  expect_equivalent(res$class, 'gravel')
  
  # one more try
  d <- data.frame(fragvol=NA, fragsize_l=NA, fragsize_r=200, fragsize_h=NA, fragshp=NA, fraghard=NA)
  res <- .rockFragmentSieve(d)
  
  # assumptions in the absence of fragment shape / hardness
  expect_equivalent(res$fragshp, 'nonflat')
  expect_equivalent(res$fraghard, 'strongly cemented')
  
  # correct class in the absence of fragment shape / hardness
  expect_equivalent(res$class, 'cobbles')
  
})


test_that("rockFragmentSieve assumptions are applied when all NA", {
  
  d <- data.frame(fragvol=NA, fragsize_l=NA, fragsize_r=NA, fragsize_h=NA, fragshp=NA, fraghard=NA)
  res <- .rockFragmentSieve(d)
  
  # assumptions in the absence of fragment shape / hardness
  expect_equivalent(res$fragshp, 'nonflat')
  expect_equivalent(res$fraghard, 'strongly cemented')
  
  # class should be NA
  expect_true(is.na(res$class))
  
})


test_that("rockFragmentSieve always uses the RV, computed when missing", {
  
  # full specification
  d <- data.frame(fragvol=10, fragsize_l=15, fragsize_r=50, fragsize_h=75, fragshp='nonflat', fraghard='strongly cemented')
  res <- .rockFragmentSieve(d)
  
  # assumptions in the absence of fragment shape / hardness
  expect_equivalent(res$fragshp, 'nonflat')
  expect_equivalent(res$fraghard, 'strongly cemented')
  
  # correct class in the absence of fragment shape / hardness
  expect_equivalent(res$class, 'gravel')
  
  # only RV available
  d <- data.frame(fragvol=10, fragsize_l=NA, fragsize_r=50, fragsize_h=NA, fragshp='nonflat', fraghard='strongly cemented')
  res <- .rockFragmentSieve(d)
  
  # assumptions in the absence of fragment shape / hardness
  expect_equivalent(res$fragshp, 'nonflat')
  expect_equivalent(res$fraghard, 'strongly cemented')
  
  # correct class in the absence of fragment shape / hardness
  expect_equivalent(res$class, 'gravel')
  
  # L/H available
  d <- data.frame(fragvol=10, fragsize_l=5, fragsize_r=NA, fragsize_h=74, fragshp='nonflat', fraghard='strongly cemented')
  res <- .rockFragmentSieve(d)
  
  # assumptions in the absence of fragment shape / hardness
  expect_equivalent(res$fragshp, 'nonflat')
  expect_equivalent(res$fraghard, 'strongly cemented')
  
  # correct class in the absence of fragment shape / hardness
  expect_equivalent(res$class, 'gravel')
  
})


test_that("rockFragmentSieve complex sample data from NASIS, single horizon", {
  
  # pretty common, many fragments specified for a single horizon
  res <- .rockFragmentSieve(d.single.hz)
  
  # correct classes
  expect_equivalent(res$class, c('cobbles', 'gravel', 'stones', 'paragravel', 'paracobbles'))
  
})


test_that("simplifyFragmentData complex sample data from NASIS, single horizon", {
  
  # pretty common, many fragments specified for a single horizon
  res <- soilDB::simplifyFragmentData(d.single.hz, id.var = 'phiid', nullFragsAreZero = TRUE)
  
  # correct class totals
  expect_equivalent(res$fine_gravel, 0)
  expect_equivalent(res$gravel, 30)
  expect_equivalent(res$cobbles, 30)
  expect_equivalent(res$stones, 5)
  expect_equivalent(res$paragravel, 5)
  expect_equivalent(res$paracobbles, 10)
  
  # correct total without parafrags
  expect_equivalent(res$total_frags_pct_nopf, 65)
  # correct total with parafrags
  expect_equivalent(res$total_frags_pct, 80)
  
})


test_that("simplifyFragmentData when missing fragment sizes, low/rv/high", {
  
  # all fragments are collated into the unspecified column
  # totals should be correct
  # some horizons have no fragment records
  expect_silent( { res <- simplifyFragmentData(d.missing.size, id.var = 'phiid', nullFragsAreZero = TRUE) } )
  
  # rows missing fragvol should be removed from the simplified result
  expect_true(nrow(d.missing.size) == 12)
  expect_true(nrow(res) == 10)
  
  # unspecified total should match RF sums
  expect_equivalent(res$unspecified, res$total_frags_pct_nopf)
  expect_equivalent(res$unspecified, res$total_frags_pct)
})


test_that("simplifyFragmentData warning generated when NA in fragvol", {
  
  expect_silent(simplifyFragmentData(d.missing.fragvol, id.var = 'phiid', nullFragsAreZero = TRUE))
  
})


test_that("simplifyFragmentData warning generated when all fragvol are NA", {
  
  expect_message(simplifyFragmentData(d.all.NA.fragvol, id.var = 'phiid', nullFragsAreZero = TRUE), 
                 regexp = 'all records are missing rock fragment volume')
  
})


test_that("simplifyFragmentData nullFragsAreZero works as expected", {
  expect_silent( { a <- simplifyFragmentData(d.missing.fragvol, id.var = 'phiid', nullFragsAreZero = FALSE) } )
  expect_silent( { b <- simplifyFragmentData(d.missing.fragvol, id.var = 'phiid', nullFragsAreZero = TRUE) } )
  expect_equivalent(as.logical(is.na(a)), c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, 
                           FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_false(anyNA(b))
})

test_that("surface fragment summaries are not duplicated for pedons sharing a site observation", {
  # Three dummy pedons are linked to one site observation, with two surface-fragment records.
  pedons <- data.frame(
    siteiid = rep(101L, 3),
    siteobsiid = rep(201L, 3),
    peiid = c(301L, 302L, 303L)
  )
  surface.fragments <- data.frame(
    siteobsiid = c(201L, 201L),
    sfragcov = c(4, 6),
    sfragsize_l = c(2L, 2L),
    sfragsize_r = c(10L, 10L),
    sfragsize_h = c(75L, 75L),
    sfragshp = c("nonflat", "nonflat"),
    sfraghard = c("strongly cemented", "strongly cemented")
  )

  result <- .joinSurfaceFragmentData(pedons, surface.fragments)

  expect_equal(nrow(result), 3L)
  expect_equal(result$peiid, pedons$peiid)
  expect_equal(result$surface_total_frags_pct, rep(10, 3))
  expect_equal(result$surface_gravel, rep(10, 3))
})

