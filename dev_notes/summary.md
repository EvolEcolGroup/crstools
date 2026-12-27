# crstools: summary

Updated 2026-12-27 (laptopX1gen14). There is no issue in claude_jobs for this
package.

## crstools

**Status.** `dev` is at 1.2.0.9003 and CI passes; CRAN has 1.2.0. PNG support
(#50) and the fix for overwritten images (#51) are merged into `dev`, not yet
into `main`. Details in `dev_notes/handover.md`.

The georeferencing functions now read JPEG and PNG files, including palette and
16-bit PNGs. The remaining limitations, all in uncommon files except greyscale
images, are in `image_input.md`.

**Next steps**

- [ ] **P3** [decide] Should `choose_gcp()` and `plot_gcp()` accept greyscale images? Options: yes, or keep the error. Recommended: yes, because scanned maps are often greyscale and `georeference_img()` already accepts them.
- [ ] **P3** [decide] Close #27 (PNG support) now, or when `dev` reaches `main`? Recommended: at the release, which closes it automatically if the PR into `main` says "Fixes #27".
- [ ] **P3** [cleanup] Delete the old branches `polynomial_residuals` (PR #41, closed) and `quartz_osx`, if Andrea Pozzi no longer needs them.
