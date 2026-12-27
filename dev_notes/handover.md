# crstools: handover

Updated 2026-12-27 (laptopX1gen14). Read this and `summary.md` first. History
is in `progress.md`; designs are in the topic documents listed in `README.md`.

## Branches

| branch | purpose | base | pushed | merged |
|---|---|---|---|---|
| `dev-notes` | sets up `dev_notes/` | `dev` | yes | see its PR |

## Next tasks

### 1. **P2** [review] Merge #52

- Sets up `dev_notes/`; no version bump needed. Delete `dev-notes` afterwards.

### 2. **P2** [claude] Greyscale images in `choose_gcp()` and `plot_gcp()` (#53)

- **Branch:** create it from `dev`.
- **Read first:** `image_input.md`, `load_image()` in `R/helpers.R`.
- **Do:** in `load_image(require_colour = TRUE)`, also accept matrices and
  arrays with 1 or 2 channels (grey, grey + alpha), expanded to RGB(A) for
  `rasterImage()`. Update the docs of both functions, which say that greyscale
  is not supported, NEWS and the version.
- **Check:** `devtools::test(filter = "plot_gcp|georeference_img")`.
- **Done when:** greyscale JPEG and PNG files work in all three functions.

### 3. **P3** [claude] Close #27 at the next release

- **Do:** put "Fixes #27" in the PR from `dev` into `main`. A comment on the
  issue already says that it is fixed in `dev` (`24b9b2b`).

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
