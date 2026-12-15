# Data

- `april-network.rds`: the April flights network (an sfnetwork: 8 Australian
  airports × 5 years, 2019–2023), copied unchanged from the paper repo
  `../landscape-review/data/april-network.rds`.
- `package_dependencies_data.rds`: the reviewed packages' dependency network
  with maintainer locations and release dates, copied unchanged from the
  paper repo `../landscape-review/data/package_dependencies_data.rds`.
- `ecosystem.csv`, `author.csv`, `storage.csv`, `wrangling.csv`,
  `visualisation.csv`, `model.csv`: the package selection for each EDA stage
  (ecosystem packages, author-added packages, and the reviewed pkgsearch
  results with the include/exclude decision), copied unchanged from the paper
  repo `../landscape-review/data/`.
- `deps.rds`: made by `R/prepare-deps.R` from the CSVs above and CRAN metadata
  (`pkgsearch::cran_packages()`). For each stage: the selected `packages` and
  the Depends/Imports `edges` among them. The fetch date is in
  `attr(deps, "fetched")`. Rerun the script to refresh the CRAN snapshot.
- `visualnet-layout.csv`: the paper's hand-placed node positions for the
  visualisation dependency network, copied unchanged from
  `../landscape-review/data/visualnet-layout.csv`.
