################################################################################
# Normalizing longitude values
normalise_lon <- function(lon, lon0) {
  while (lon < (lon0 - 180.0)) {
    lon <- lon + 360.0
  }
  while (lon > (lon0 + 180.0)) {
    lon <- lon - 360.0
  }
  return(lon)
}

################################################################################
# Function to round values for world maps
round_world_coords <- function(value, scale, round_cm) {
  val <- NULL

  if (round_cm || scale < 1.15) {
    val <- round(value)
  } else if (scale < 1.32) {
    val <- round(value * 2) / 2
  } else {
    val <- round(value * 10) / 10
  }

  return(val)
}

################################################################################
# Load and validate an image from a file path (JPEG or PNG) or an array
load_image <- function(image_obj, require_colour = TRUE) {
  if (is.character(image_obj)) {
    if (length(image_obj) != 1 || is.na(image_obj)) {
      stop("Image file path must be a single character string.")
    }
    if (!file.exists(image_obj)) {
      stop("File does not exist: ", image_obj)
    }
    # identify the format from the first bytes of the file, as extensions can be
    # missing or wrong (e.g. a PNG downloaded as .jpg)
    signature <- readBin(image_obj, what = "raw", n = 8)
    jpeg_signature <- as.raw(c(0xff, 0xd8, 0xff))
    png_signature <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
    if (identical(signature[1:3], jpeg_signature)) {
      img <- jpeg::readJPEG(image_obj)
    } else if (identical(signature, png_signature)) {
      # keep the metadata (colour type and bit depth) as the "info" attribute
      img <- png::readPNG(image_obj, info = TRUE)
    } else {
      stop(
        "Unsupported image format: ", image_obj,
        " is not a JPEG or PNG file."
      )
    }
  } else if (is.array(image_obj)) {
    img <- image_obj
  } else {
    stop("Image must be a file path or an array.")
  }

  if (require_colour) {
    # readJPEG() flags images that are not RGB (CMYK or YCCK): their fourth
    # channel is black ink, which would be plotted as transparency
    if (!is.null(attr(img, "color.space"))) {
      stop(
        "Image must be a colour image in RGB, not ",
        attr(img, "color.space"), "."
      )
    }
    if (length(dim(img)) != 3 || !(dim(img)[3] %in% c(3, 4))) {
      stop(
        "Image must be a colour image with three channels (RGB) ",
        "or four channels (RGBA)."
      )
    }
  }

  return(img)
}
