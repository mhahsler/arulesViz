test_that("matrix plot exports vector tiles rather than a raster image in PDF", {
  data("Groceries", package = "arules")
  rules <- arules::apriori(
    Groceries,
    parameter = list(support = 0.001, confidence = 0.8),
    control = list(verbose = FALSE)
  )
  subrules <- arules::subset(rules, lift > 5)

  capture.output(p <- plot(subrules, method = "matrix"))
  expect_s3_class(p, "ggplot")

  tf <- tempfile(fileext = ".pdf")
  on.exit(unlink(tf), add = TRUE)

  grDevices::pdf(tf, compress = FALSE)
  on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)
  print(p)
  grDevices::dev.off()

  raw_bytes <- readBin(tf, "raw", file.info(tf)$size)
  pdf_text <- rawToChar(raw_bytes[raw_bytes != as.raw(0)])
  Encoding(pdf_text) <- "bytes"

  image_objs <- regmatches(
    pdf_text,
    gregexpr("<<[^>]*?/Subtype\\s*/Image(?![A-Za-z])[^>]*?>>", pdf_text, useBytes = TRUE, perl = TRUE)
  )[[1]]
  matrix_rasters <- vapply(
    image_objs,
    function(obj) {
      w <- sub("(?s).*?/Width\\s+(\\d+).*", "\\1", obj, perl = TRUE, useBytes = TRUE)
      h <- sub("(?s).*?/Height\\s+(\\d+).*", "\\1", obj, perl = TRUE, useBytes = TRUE)
      suppressWarnings(as.integer(w) > 1L && as.integer(h) > 1L)
    },
    logical(1)
  )

  expect_false(any(matrix_rasters))

  pdf_lines <- readLines(tf, warn = FALSE)
  Encoding(pdf_lines) <- "bytes"
  rect_count <- sum(grepl(" re$", pdf_lines, useBytes = TRUE))
  expect_gte(rect_count, 32L * 5L)
})
