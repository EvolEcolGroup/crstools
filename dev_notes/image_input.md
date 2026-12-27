# Image input for the georeferencing functions

`choose_gcp()`, `plot_gcp()` and `georeference_img()` accept JPEG and PNG
files, or arrays. Files are read by `load_image()` in `R/helpers.R`.
Added in 1.2.0.9002 and 1.2.0.9003 (PRs #50 and #51, December 2026).

## Design decisions

All proposed in the review of #50 and #51, which Andrea approved for merging
(26 December 2026).

- **The format comes from the first bytes of the file, not the extension.**
  Extensions can be missing or wrong (`.jfif`, a PNG named `.jpg`), and JPEG
  files with any name could be read before #50.
- **CMYK is rejected by `choose_gcp()` and `plot_gcp()`.** `readJPEG()` returns
  four channels, like RGBA, but the fourth is black ink: plotted as RGBA, black
  lines vanish. `readJPEG()` marks these arrays with a `color.space` attribute.
  `georeference_img()` accepts CMYK, as GDAL converts it to RGB.
- **Palette and 16-bit PNGs are converted by `gdal_translate`** (`-expand`, or
  `-ot Byte -scale`). GDAL reads PNGs as stored, unlike `readPNG()`, and the
  output could not be plotted as RGB. The type is in the `info` attribute from
  `readPNG(info = TRUE)`.
- **Arrays are written to a temporary file for GDAL** (PNG for RGBA, JPEG for
  the rest), never to `<output_path>.jpg` or `.png`, which may be the original
  image.
- **Reused GCPs are checked against the image height and width only**, not the
  number of channels.

## Known limitations

- `choose_gcp()` and `plot_gcp()` reject greyscale images, which
  `georeference_img()` accepts (#53).
- PNGs with a tRNS colour key (one colour marked as transparent, no alpha):
  GDAL treats the key as nodata. In 16-bit files `-scale` does not rescale it,
  so the transparency is lost or the wrong pixels become NA; in 8-bit RGB files
  with a key that differs between channels, some opaque areas are lost. An
  untested option is to write the array from `readPNG()` as an 8-bit PNG.
- `tidyterra::geom_spatraster_rgb()` ignores alpha, so transparent areas are
  plotted in black. The vignette shows how to mask them.
- Paths starting with `~` fail at the GDAL warp step (also before #50).
