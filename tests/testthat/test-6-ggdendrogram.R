test_that("ggdendrogram plots and accepts ... parameters", {
  require(ggplot2)
  hc <- hclust(dist(USArrests), "ave")
  p1 <- ggdendrogram(hc)
  expect_s3_class(p1, "ggplot")
  p2 <- ggdendrogram(hc, size = 2)
  expect_s3_class(p2, "ggplot")
})

test_that("ggdendrogram does not open a graphics device", {
  skip_if(interactive())
  hc <- hclust(dist(USArrests), "ave")
  p1 <- ggdendrogram(hc)
  expect_s3_class(p1, "ggplot")
  expect_null(dev.list())

  dhc <- as.dendrogram(hc)
  attr(dhc[[1]], "nodePar") <- list(pch = 19)
  attr(dhc[[1]], "edgePar") <- list(col = "red")
  p2 <- ggdendrogram(dhc)
  expect_s3_class(p2, "ggplot")
  expect_null(dev.list())
})
