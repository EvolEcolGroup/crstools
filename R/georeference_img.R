#' Georeference an Image using Ground Control Points (GCPs)
#'
#' This function warps a given image using a set of Ground Control Points (GCPs)
#' to create a georeferenced version of the image. The function uses GDAL tools
#' to first translate the image into a georeferenced TIFF format and then
#' applies a warp operation to reproject the image into a spatial reference
#' system (EPSG:4326). The warped image is saved as a new file with the suffix
#' `_warp.tif`.
#'
#' @param image_obj A character string specifying the file path to the input
#'   image (JPEG or PNG format), or an array representing the image. The
#'   function reads this image and applies the GCPs for georeferencing.
#'
#' @param gcp A data frame containing the Ground Control Points (GCPs). This
#'   dataframe can be produced with the [choose_gcp()] and [find_gcp_coords()]
#'   functions. This data frame should have the following columns:
#'   - `id`: An identifier for each GCP (numeric).
#'   - `x`: The x-coordinate of the GCP (in pixel space).
#'   - `y`: The y-coordinate of the GCP (in pixel space).
#'   - `longitude`: The longitude of the GCP (georeferenced).
#'   - `latitude`: The latitude of the GCP (georeferenced).
#'
#' @param output_path A character string giving the path (without extension)
#'   used to name the output files: `.tif` is appended to it for the image with
#'   the GCPs, and `_warp.tif` for the warped image. If NULL (the default), the
#'   path of the input image without its extension is used if `image_obj` is a
#'   file path, and "map" (in the working directory) if it is an array.
#'
#' @param transform_method A character string specifying the transformation
#'   method to be used for warping the image. Options are "poly_1" (first order
#'   polynomial), "poly_2" (second order polynomial), "poly_3" (third order
#'   polynomial), "tps" (thin plate spline), or "auto" (the default, allowing
#'   GDAL to choose of a polynomial of the appropriate order based on the
#'   number of available GCP. Polynomials are best for standard maps directly
#'   captured from a publication (a first or second order polynomial is often
#'   sufficient), tps allows for scanning artefacts, but it is badly affected
#'   by any incorrect GCP.
#'
#' @return A character string representing the path to the newly created warped
#'   TIFF image file (`_warp.tif`). This file contains the georeferenced image.
#'
#' @export
#'
#' @examplesIf rlang::is_interactive()
#' # get the path to an example image included in the package
#' img_path <- system.file("extdata/europe_map.jpeg",
#'   package = "crstools"
#' )
#' # load a set of GCPs (or we could create them using the choose_gcp()
#' # and find_gcp_coords() functions)
#' gcp_df <- readRDS(system.file(
#'   "extdata/europe_gcp_georef.RDS",
#'   package = "crstools"
#' ))
#' # Assuming you have a set of GCPs in gcp_df and an image file "image.jpg"
#' warped_img <- georeference_img(
#'   image_obj = img_path, gcp = gcp_df,
#'   output_path = tempfile(pattern = "georef_img_")
#' )
georeference_img <- function(image_obj, gcp, output_path = NULL,
                             transform_method = c(
                               "auto", "poly_1", "poly_2",
                               "poly_3", "tps"
                             )) {
  transform_method <- match.arg(transform_method)
  # now convert transform method into the appropriate GDAL option
  gdal_transform_option <- switch(transform_method,
    "poly_1" = c("-order", "1"),
    "poly_2" = c("-order", "2"),
    "poly_3" = c("-order", "3"),
    "tps" = "-tps",
    "auto" = NULL
  )
  # check if gcp is a dataframe with the right columns
  # nolint start
  if ((!is.data.frame(gcp)) ||
    (!all(c("id", "x", "y", "longitude", "latitude")
    %in% colnames(gcp)))) {
    stop(
      "gcp must be a data frame with columns: id, x, y, longitude, latitude"
    )
  }
  # nolint end
  # reorder columns and only keep the ones that we need
  gcp <- gcp[, c("id", "x", "y", "longitude", "latitude")]

  # check that there are no NAs present
  if (any(is.na(gcp))) {
    stop(
      "gcp dataframe contains NA values. Please fill them. ",
      "Did you forget to use `find_gcp_coords()`?"
    )
  }

  # check that there are enough GCPs for the transformation (with too few
  # GCPs, GDAL silently falls back to a lower order polynomial)
  min_gcp <- switch(transform_method,
    "poly_2" = 6,
    "poly_3" = 10,
    3
  )
  if (nrow(gcp) < min_gcp) {
    stop(
      "At least ", min_gcp, " GCPs are required for transform_method = \"",
      transform_method, "\", but only ", nrow(gcp), " were provided."
    )
  }

  # additional GDAL options, only needed for some PNG files
  png_options <- NULL

  # check if image is a file path or an array
  if (is.character(image_obj)) {
    img <- load_image(image_obj, require_colour = FALSE)
    img_height <- dim(img)[1]
    # GDAL reads PNG files as they are stored: convert palettes to RGB(A), and
    # 16-bit channels to 8-bit, so that the output can be plotted as RGB
    png_info <- attr(img, "info")
    if (identical(png_info$color.type, "palette")) {
      png_options <- c("-expand", if (dim(img)[3] == 4) "rgba" else "rgb")
    } else if (identical(as.integer(png_info$bit.depth), 16L)) {
      png_options <- c("-ot", "Byte", "-scale", "0", "65535", "0", "255")
    }
    map_img <- image_obj
    # if image_obj is a file name, use it as the root of all filenames
    if (is.null(output_path)) {
      output_path <- tools::file_path_sans_ext(image_obj)
    }
  } else if (is.array(image_obj)) {
    # if image_obj is an array, use a default name for the output
    if (is.null(output_path)) {
      output_path <- "map"
    }
    img_height <- dim(image_obj)[1]
    # write an image file for gdal to use (PNG preserves RGBA alpha channels;
    # CMYK arrays, flagged by readJPEG(), also have four channels, but can only
    # be written as JPEG)
    is_rgba <- length(dim(image_obj)) == 3 && dim(image_obj)[3] == 4 &&
      is.null(attr(image_obj, "color.space"))
    if (is_rgba) {
      # use a temporary file, as `output_path`.png might be the original image
      map_img <- tempfile(fileext = ".png")
      on.exit(unlink(map_img), add = TRUE)
      png::writePNG(image_obj, map_img)
    } else {
      map_img <- paste0(output_path, ".jpg")
      jpeg::writeJPEG(image_obj, map_img)
    }
  } else {
    stop("Image must be a file path or an array.")
  }

  # Flip Y axis to match GDAL coordinate origin
  gcp$y <- img_height - gcp$y

  # Prepare output file names
  map_tif <- paste0(output_path, ".tif")
  map_warp_tif <- paste0(output_path, "_warp.tif")

  # Format the GCPs as "-gcp x y longitude latitude" options; rbind() with a
  # character uses as.character(), which keeps 15 significant digits (going
  # through a data.frame would use format(), which only keeps 7)
  gcp_options <- as.vector(
    rbind("-gcp", gcp$x, gcp$y, gcp$longitude, gcp$latitude)
  )

  # Georeference using GDAL translate with GCPs
  sf::gdal_utils(
    "translate",
    source = map_img,
    dest = map_tif,
    options = c(gcp_options, png_options, "-of", "GTiff")
  )

  warp_options <- c(
    "-s_srs",
    "EPSG:4326",
    "-t_srs",
    "EPSG:4326",
    "-overwrite"
  )

  # if we have a transform method, add it to the option
  if (!is.null(gdal_transform_option)) {
    warp_options <- c(gdal_transform_option, warp_options)
  }

  # Warp the image into a spatial reference system (EPSG:4326)
  sf::gdal_utils(
    "warp",
    source = map_tif,
    dest = map_warp_tif,
    options = warp_options
  )

  return(map_warp_tif)
}
