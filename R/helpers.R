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
    ext <- tolower(tools::file_ext(image_obj))
    if (ext %in% c("jpg", "jpeg")) {
      img <- jpeg::readJPEG(image_obj)
    } else if (ext == "png") {
      img <- png::readPNG(image_obj)
    } else {
      stop(
        "Unsupported image format '", ext,
        "'. Supported formats are JPEG (.jpg, .jpeg) and PNG (.png)."
      )
    }
  } else if (is.array(image_obj)) {
    img <- image_obj
  } else {
    stop("Image must be a file path or an array.")
  }

  if (require_colour) {
    if (length(dim(img)) != 3 || !(dim(img)[3] %in% c(3, 4))) {
      stop(
        "Image must be a colour image with three channels (RGB) ",
        "or four channels (RGBA)."
      )
    }
  }

  return(img)
}
