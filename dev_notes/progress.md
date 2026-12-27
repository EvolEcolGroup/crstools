# Progress log

## 2026-12-27 (laptopX1gen14): next steps decided, old branches deleted

- **Done:** opened #53 (greyscale images) and claude_jobs#36; commented on #27
  that PNG support is in `dev` (`24b9b2b`).
- **Where:** deleted `polynomial_residuals` (`8c1f03d`) and `quartz_osx`
  (`2b1d885`) from GitHub. Each held one commit that is not in `dev`.
- **Decisions:** support greyscale images; close #27 at the release (Andrea).
- **Notes changed:** `handover.md`, `summary.md`, `image_input.md`.

## 2026-12-27 (laptopX1gen14): PNG support merged, arrays no longer overwrite files

- **Done:** reviewed #50 (PNG support, by an external contributor), retargeted
  it from `main` to `dev`, and fixed what the review and CodeRabbit found. Then
  stopped `georeference_img()` overwriting `.jpg` files, and added a vignette
  note on transparent areas (#51). Set up `dev_notes/`.
- **Where:** PRs #50 and #51, merged into `dev` (`678633e`) on 26 December.
- **Result:** version 1.2.0.9003; CI passes on `dev`.
- **Decisions:** merge both PRs, with the overwriting fix and the vignette note
  in a single PR (Andrea).
- **Notes changed:** all new; the design is in `image_input.md`.
