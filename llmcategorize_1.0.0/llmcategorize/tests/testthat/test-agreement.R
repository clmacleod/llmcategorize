test_that("Krippendorff's alpha matches the published example", {
  # Krippendorff (2011) reliability data: 4 coders x 12 units
  d <- rbind(c(1, 2, 3, 3, 2, 1, 4, 1, 2, NA, NA, NA),
             c(1, 2, 3, 3, 2, 2, 4, 1, 2, 5, NA, 3),
             c(NA, 3, 3, 3, 2, 3, 4, 2, 2, 5, 1, NA),
             c(1, 2, 3, 3, 2, 4, 4, 1, 2, 5, 1, NA))
  M <- t(d)
  expect_equal(round(kripp_alpha(M, "nominal"), 3), 0.743)
  expect_equal(round(kripp_alpha(M, "interval"), 3), 0.849)
  expect_equal(round(kripp_alpha(M, "ordinal"), 3), 0.815)
  expect_equal(round(kripp_alpha(M, "ratio"), 3), 0.797)
})
test_that("Fleiss' kappa matches the textbook example", {
  counts <- rbind(c(0,0,0,0,14), c(0,2,6,4,2), c(0,0,3,5,6), c(0,3,9,2,0), c(2,2,8,1,1),
                  c(7,7,0,0,0), c(3,2,6,3,0), c(2,5,3,2,2), c(6,5,2,1,0), c(0,2,2,3,7))
  expect_equal(round(fleiss_kappa(counts), 3), 0.210)
})
test_that("Cohen's kappa behaves", {
  expect_equal(cohen_kappa(c("a","b","a","b"), c("a","b","a","b")), 1)
  expect_lt(cohen_kappa(c("a","a","b","b"), c("a","b","a","b")), 0.01)
  expect_equal(cohen_kappa(1:5, 1:5, "quadratic", levels = 1:5), 1)
})
