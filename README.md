# Landscape of R packages for exploring spatio-temporal networks

Slides for a JSCS talk, based on the paper's landscape review of R packages
for network data. Every figure, printout and count on the slides is made by
R code from the data in `data/`.

## Reproduce

1. Install the R packages the slides use:

   ```r
   install.packages(c(
     "sfnetworks", "tidygraph", "igraph", "dplyr", "tsibble", "ggraph",
     "graphlayouts", "sf", "DiagrammeR", "roughnet", "htmlwidgets",
     "htmltools", "pkgsearch"
   ))
   ```

2. Optional: refresh the CRAN dependency snapshot in `data/deps.rds`. This
   needs the internet, and the counts on the slides may change with CRAN:

   ```sh
   Rscript R/prepare-deps.R
   ```

3. Render the slides (no internet needed, apart from the licence badge):

   ```sh
   quarto render index.qmd
   ```

## Layout

- `index.qmd`: the slides.
- `R/helpers.R`: the April-network printouts, dependency network plots, the
  hand-drawn roadmap (roughnet) and the EDA workflow diagram.
- `R/prepare-deps.R`: builds `data/deps.rds` from the package lists and CRAN.
- `data/`: the data, and where it came from (`data/README.md`).
- `monash.scss`, `styles.css`, `pictures/border.png`: the Monash style and
  title-slide border, from the confirmation presentation; `hook.js`: the
  slide 2 circle logic.
- `_extensions/`: Quarto extensions (letterbox, roughnotation, codewindow,
  qrcode).

## Licence

[CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/), see
`LICENSE`.
