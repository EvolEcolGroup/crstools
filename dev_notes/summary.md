# crstools: summary

Updated 2026-12-27 (laptopX1gen14). One section: the package's issue in
dramanica/claude_jobs, with the single list of its tasks.

## crstools: dramanica/claude_jobs#36

R package to choose map projections, show their distortion and georeference maps.

**Status.** `dev` is at 1.2.0.9003 and CI passes; CRAN has 1.2.0. PNG support
(EvolEcolGroup/crstools#50) and the fix for overwritten images
(EvolEcolGroup/crstools#51) are merged into `dev`, not yet into `main`. Details
in `dev_notes/handover.md`.

The georeferencing functions now read JPEG and PNG files, including palette and
16-bit PNGs. The remaining limitations, all in uncommon files except greyscale
images, are in `image_input.md`.

**Next steps**

- [ ] **P2** [review] Merge EvolEcolGroup/crstools#52 into `dev`: sets up `dev_notes/`, no change to the package.
- [ ] **P2** [claude] Accept greyscale images in `choose_gcp()` and `plot_gcp()` (EvolEcolGroup/crstools#53): done when greyscale JPEG and PNG files work in all three georeferencing functions.
- [ ] **P3** [claude] At the next release, close EvolEcolGroup/crstools#27 (PNG support): put "Fixes #27" in the PR from `dev` into `main`.

**Done**

- Old branches `polynomial_residuals` and `quartz_osx` deleted, 27 December 2026.
