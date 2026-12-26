#' Function to plot the Ground Control Points (GCPs) on an raw image
#'
#' GCPs are used to georeference images by providing known coordinates for
#' specific points in the image. This function plots GCPs onto the original map
#' (i.e. using the pixel coordinates of the points on the original image before
#' georeferencing).
#' This can be helpful in thinking about here additional GCPs might be needed
#' to improve the transformation.
#' @param image_obj An array representing the image (colour images are generally
#'   imported as an array of nx x ny x 3 colour channels, or 4 channels for
#'   RGBA), or a file path to the image (JPEG or PNG format). Greyscale and
#'   CMYK images are not supported.
#' @param gcp A dataframe of GCPs, containing at least columns `id`, `x`,
#'   `y`.
#' @param col The colour of the points to be plotted on the image. Default is
#' "red".
#' @return A plot with the GCPs
#' @export
#'
#' @examplesIf rlang::is_interactive()
#' # Get the path to an example image included in the package
#' img_path <- system.file("extdata/europe_map.jpeg", package = "crstools")
#' # load some previously captured GCPs
#' gcp_europe <- readRDS(system.file(
#'   "extdata/europe_gcp_georef.RDS",
#'   package = "crstools"
#' ))
#' # plot
#' plot_gcp(img_path, gcp = gcp_europe)
plot_gcp <- function(image_obj, gcp, col = "red") {
  img <- load_image(image_obj)
  # check gcp is provided
  if (missing(gcp)) {
    stop("No GCPs provided.")
  }
  # check if gcp is a dataframe
  if (!is.null(gcp) && !is.data.frame(gcp)) {
    stop("gcp must be a dataframe with columns id, x, y.")
  }

  # if gcp is not null, check if it has the required columns
  if (!is.null(gcp)) {
    required_cols <- c("id", "x", "y")
    if (!all(required_cols %in% colnames(gcp))) {
      stop(
        "gcp dataframe must contain columns: ",
        paste(required_cols, collapse = ", ")
      )
    }
    # check that, if the image dimensions are stored as an attribute, they
    # match
    if (!is.null(attr(gcp, "image_dims"))) {
      img_dims <- attr(gcp, "image_dims")
      # only height and width matter (adding transparency to an image changes
      # the number of channels, but not the coordinates)
      if (!all(img_dims[1:2] == dim(img)[1:2])) {
        stop("Image dimensions do not match the dimensions stored in gcp.")
      }
    }
  }

  # plot the image
  # the image array has dimensions rows (height) x columns (width) x channels
  plot(
    0,
    0,
    xlim = c(0, dim(img)[2]),
    ylim = c(0, dim(img)[1]),
    type = "n",
    xlab = "x_pixels",
    ylab = "y_pixels"
  )
  # add the image to the plot
  graphics::rasterImage(img, 0, 0, dim(img)[2], dim(img)[1])

  # plot and add numbers for an existing set of gcp
  if (!is.null(gcp)) {
    graphics::points(gcp$x, gcp$y, col = col, pch = 19)
    graphics::text(gcp$x, gcp$y, labels = gcp$id, col = col, pos = 2)
  }
}
