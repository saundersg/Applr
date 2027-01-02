---
name: readme-is-generated
description: Read BEFORE editing, writing, or fixing anything in README.md at the package root (other README.md files, e.g. tests/README.md, are fine to edit directly). The root README.md is a generated file.
---

# The root README.md is generated — never edit it by hand

`README.md` at the package root is generated from `README.Rmd` by knitr.
Any direct edit to it will be silently overwritten on the next render.

Instead:

1. Make the change in `README.Rmd`. Prose is plain markdown; code examples
   are executable knitr chunks — new example blocks get a labeled chunk
   (the label names the figure file) with options like `fig.width`,
   `fig.alt`, `eval = FALSE` (for don't-run examples), or `fig.keep` /
   `fig.show = "hold"` (for multi-plot chunks showing one image).
2. Re-render with:

   ```sh
   lib=$(mktemp -d)
   R CMD INSTALL --no-docs --no-test-load -l "$lib" .
   R_LIBS="$lib" Rscript -e "rmarkdown::render('README.Rmd', output_options = list(html_preview = FALSE), quiet = TRUE)"
   ```

   Run it in Git Bash, from the package root. It is what
   `devtools::build_readme()` does, without the check for development packages
   that stops that on the maintainer's machine.

   This regenerates `README.md` and all `man/figures/README-*.png` figures
   (takes ~1 minute; the two 3-D plotly snapshots need Chrome/Edge).
3. Commit `README.Rmd`, `README.md`, and any changed figures together. Look at
   a changed figure you didn't expect: it usually means the committed one was
   stale, so commit the new one too.

CI runs `Rscript scripts/check-readme.R`, which fails when the two files'
prose or code differ.

Prose-only changes still require the re-render — do not hand-copy the edit
into `README.md`, even if it seems faster.
