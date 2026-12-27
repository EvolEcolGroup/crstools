# crstools: handover

Updated 2026-12-27 (laptopX1gen14). Read this and `summary.md` first. History
is in `progress.md`; designs are in the topic documents listed in `README.md`.

## Branches

| branch | purpose | base | pushed | merged |
|---|---|---|---|---|
| `dev-notes` | sets up `dev_notes/` | `dev` | yes | see its PR |
| `polynomial_residuals` | one commit renaming a test file (October 2026) | old `projection_distortion` | yes | no (PR #41 closed) |
| `quartz_osx` | temporary fix for `x11()` on macOS (July 2025) | old | yes | no |

## Next tasks

### 1. **P3** [decide] Greyscale images in `choose_gcp()` and `plot_gcp()`

- **Read first:** `image_input.md`, `load_image()` in `R/helpers.R`.
- **Do, if yes:** in `load_image(require_colour = TRUE)`, also accept matrices
  and grey + alpha arrays (2 channels), expanded to RGB(A) for `rasterImage()`.
  Update the docs of both functions, which say greyscale is not supported.
- **Check:** `devtools::test(filter = "plot_gcp|georeference_img")`.
- **Done when:** greyscale JPEG and PNG files work in all three functions.

### 2. **P3** [decide] Close #27

- **Do:** add "Fixes #27" to the next PR from `dev` into `main`, or close it by
  hand.

### 3. **P3** [cleanup] Old branches

- **Do:** ask before deleting `polynomial_residuals` and `quartz_osx`; neither
  commit is in `dev`.

## Desktop queue

Nothing.

## Backlog

- PNGs with a tRNS colour key lose transparency or opaque areas (`image_input.md`)
- #43: the macOS binary of PROJ lacked `proj.db`; waiting for its next CRAN release

## Practical notes

- CodeRabbit skips PRs into `dev`: comment `@coderabbitai review`. Its free
  limit is about one review an hour.
- CI on PRs from forks waits for a maintainer to approve the workflow runs.
- `document()` with roxygen2 8.1.2 also changes `crstools-package.Rd`,
  `geom_tissot.Rd` and the roxygen fields of DESCRIPTION: leave these out of
  unrelated PRs.
