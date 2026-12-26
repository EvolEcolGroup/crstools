test_that("plot_gcp creates a correct plot with gcp points", {
  img_path <- system.file("extdata/europe_map.jpeg", package = "crstools")
  # load some previously captured GCPs
  gcp_europe <- readRDS(system.file(
    "extdata/europe_gcp_georef.RDS",
    package = "crstools"
  ))
  # plot
  expect_no_error(plot_gcp(img_path, gcp = gcp_europe))
  # now give it an incorrect gcp dataframe
  gcp_wrong <- data.frame(
    id = 1:5,
    x = c(100, 200, 300, 400, 500),
    latitude = c(100, 200, 300, 400, 500),
    longitude = c(10, 20, 30, 40, 50)
  )
  expect_error(
    plot_gcp(img_path, gcp = gcp_wrong),
    "gcp dataframe must contain columns: id, x, y"
  )
  # test for incorrect image size attribute
  attr(gcp_europe, "image_dims") <- c(100, 100, 3)
  expect_error(
    plot_gcp(img_path, gcp = gcp_europe),
    "Image dimensions do not match the dimensions stored in gcp."
  )
  # invalid path
  expect_error(
    plot_gcp("non_existent_file.jpeg", gcp = gcp_europe),
    "File does not exist: non_existent_file.jpeg"
  )
  # invalid array for image file (e.g. a 2D array instead of a 3D RGB array)
  invalid_img_array <- array(1:100, dim = c(10, 10))
  expect_error(
    plot_gcp(invalid_img_array, gcp = gcp_europe),
    "Image must be a colour image with three channels"
  )
})

test_that("fucntion stops if no GCPs provided", {
  img_path <- system.file("extdata/europe_map.jpeg", package = "crstools")
  expect_error(
    plot_gcp(img_path),
    "No GCPs provided."
  )
})

test_that("plot_gcp uses columns as x and rows as y for non-square images", {
  # image 20 pixels high (rows) and 40 pixels wide (columns)
  img <- array(0.5, dim = c(20, 40, 3))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  plot_gcp(img, gcp = data.frame(id = 1, x = 35, y = 5))
  usr <- graphics::par("usr")
  # default axes extend the range by 4% on each side
  expect_equal(usr[1:2], c(0, 40) + c(-1, 1) * 0.04 * 40)
  expect_equal(usr[3:4], c(0, 20) + c(-1, 1) * 0.04 * 20)
})

test_that("choose_gcp uses columns as x and rows as y for non-square images", {
  img <- array(0.5, dim = c(20, 40, 3))
  # mock the interactive device and the clicks on the image
  local_mocked_bindings(
    x11 = function(...) grDevices::pdf(NULL),
    .package = "grDevices"
  )
  local_mocked_bindings(
    locator = function(...) list(x = c(35, 5), y = c(5, 15)),
    .package = "graphics"
  )
  gcp <- choose_gcp(img)
  usr <- graphics::par("usr")
  grDevices::dev.off()
  expect_equal(usr[1:2], c(0, 40) + c(-1, 1) * 0.04 * 40)
  expect_equal(usr[3:4], c(0, 20) + c(-1, 1) * 0.04 * 20)
  expect_equal(gcp$x, c(35, 5))
  expect_equal(gcp$y, c(5, 15))
  expect_equal(attr(gcp, "image_dims"), c(20, 40, 3))
})

test_that("choose_gcp works if no point is clicked", {
  img <- array(0.5, dim = c(20, 40, 3))
  local_mocked_bindings(
    x11 = function(...) grDevices::pdf(NULL),
    .package = "grDevices"
  )
  local_mocked_bindings(locator = function(...) NULL, .package = "graphics")
  gcp <- choose_gcp(img)
  grDevices::dev.off()
  expect_equal(nrow(gcp), 0)
  expect_equal(attr(gcp, "image_dims"), c(20, 40, 3))
  # previous GCPs are returned unchanged
  old_gcp <- data.frame(id = 1, x = 2, y = 3, longitude = NA, latitude = NA)
  gcp <- choose_gcp(img, gcp = old_gcp)
  grDevices::dev.off()
  expect_equal(gcp[, names(old_gcp)], old_gcp)
})

test_that("choose_gcp works with an empty gcp data frame", {
  img <- array(0.5, dim = c(20, 40, 3))
  local_mocked_bindings(
    x11 = function(...) grDevices::pdf(NULL),
    .package = "grDevices"
  )
  local_mocked_bindings(
    locator = function(...) list(x = 1, y = 2),
    .package = "graphics"
  )
  empty_gcp <- data.frame(
    id = integer(0), x = numeric(0), y = numeric(0),
    longitude = numeric(0), latitude = numeric(0)
  )
  expect_no_warning(gcp <- choose_gcp(img, gcp = empty_gcp))
  grDevices::dev.off()
  expect_equal(gcp$id, 1)
})

test_that("plot_gcp and choose_gcp support RGB and RGBA PNG files", {
  local_mocked_bindings(
    x11 = function(...) grDevices::pdf(NULL),
    .package = "grDevices"
  )
  local_mocked_bindings(
    locator = function(...) list(x = c(35, 5), y = c(5, 15)),
    .package = "graphics"
  )

  for (channels in c(3, 4)) {
    ext <- if (channels == 3) ".png" else ".PNG"
    img_path <- tempfile(fileext = ext)
    png::writePNG(array(0.5, dim = c(20, 40, channels)), img_path)

    gcp <- choose_gcp(img_path)
    grDevices::dev.off()
    expect_equal(gcp$x, c(35, 5))
    expect_equal(gcp$y, c(5, 15))
    expect_equal(attr(gcp, "image_dims"), c(20, 40, channels))

    grDevices::pdf(NULL)
    expect_no_error(plot_gcp(img_path, gcp = gcp))
    usr <- graphics::par("usr")
    grDevices::dev.off()
    expect_equal(usr[1:2], c(0, 40) + c(-1, 1) * 0.04 * 40)
    expect_equal(usr[3:4], c(0, 20) + c(-1, 1) * 0.04 * 20)
  }

  unsupported_path <- tempfile(fileext = ".bmp")
  writeLines("not an image", unsupported_path)
  expect_error(
    plot_gcp(unsupported_path, gcp = data.frame(id = 1, x = 1, y = 1)),
    "Unsupported image format"
  )
})

test_that("plot_gcp identifies the image format from the file content", {
  gcp <- data.frame(id = 1, x = 5, y = 5)
  img_array <- array(0.5, dim = c(20, 40, 3))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # JPEG files with an unusual, missing or wrong extension
  for (ext in c(".jfif", "", ".png")) {
    jpeg_path <- tempfile(fileext = ext)
    jpeg::writeJPEG(img_array, jpeg_path)
    expect_no_error(plot_gcp(jpeg_path, gcp = gcp))
  }
  # PNG file with a JPEG extension
  png_path <- tempfile(fileext = ".jpg")
  png::writePNG(img_array, png_path)
  expect_no_error(plot_gcp(png_path, gcp = gcp))
})

test_that("plot_gcp and choose_gcp reject CMYK images", {
  # the fourth channel is black ink, not transparency
  img_array <- array(0.5, dim = c(20, 40, 4))
  attr(img_array, "color.space") <- "CMYK"
  img_path <- tempfile(fileext = ".jpg")
  jpeg::writeJPEG(img_array, img_path)
  gcp <- data.frame(id = 1, x = 5, y = 5)

  expect_error(plot_gcp(img_path, gcp = gcp), "not CMYK")
  expect_error(plot_gcp(jpeg::readJPEG(img_path), gcp = gcp), "not CMYK")
  expect_error(choose_gcp(img_path), "not CMYK")
})

test_that("GCPs can be reused if only the number of channels changes", {
  local_mocked_bindings(
    x11 = function(...) grDevices::pdf(NULL),
    .package = "grDevices"
  )
  local_mocked_bindings(
    locator = function(...) NULL,
    .package = "graphics"
  )
  gcp <- data.frame(id = 1, x = 5, y = 5, longitude = 0, latitude = 0)
  attr(gcp, "image_dims") <- c(20L, 40L, 3L)
  img_rgba <- array(0.5, dim = c(20, 40, 4))

  expect_no_error(gcp_new <- choose_gcp(img_rgba, gcp = gcp))
  expect_equal(attr(gcp_new, "image_dims"), c(20, 40, 4))
  expect_no_error(plot_gcp(img_rgba, gcp = gcp))
  grDevices::dev.off()

  # a change in height or width is still an error
  img_wide <- array(0.5, dim = c(20, 41, 4))
  expect_error(choose_gcp(img_wide, gcp = gcp), "dimensions do not match")
  expect_error(plot_gcp(img_wide, gcp = gcp), "dimensions do not match")
})
