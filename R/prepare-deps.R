# Run once (needs the internet): fetch the CRAN dependencies of the reviewed
# packages and save them to data/deps.rds, so the slides render offline and
# always show the same CRAN snapshot.
#
#   Rscript R/prepare-deps.R
#
# The package selection is the paper's (ims-review.qmd, "Comparison"): for each
# stage, the ecosystem packages, the author-added packages, and the pkgsearch
# packages the author included. interplex (storage) and SSN (model) were
# archived from CRAN, so they are left out, as in the paper.

stages <- c(
  storage = "storage",
  wrangling = "wrangling",
  visualisation = "visualisation",
  model = "modelling"
)
archived <- c("interplex", "SSN")

ecosystem <- read.csv("data/ecosystem.csv")
author <- read.csv("data/author.csv")

select_packages <- function(stage) {
  process <- stages[[stage]]
  searched <- read.csv(file.path("data", paste0(stage, ".csv")))
  included <- searched$package[searched$decision == "include"]
  pkgs <- union(
    union(
      ecosystem$package[ecosystem$process == process],
      author$package[author$process == process]
    ),
    included
  )
  setdiff(pkgs, archived)
}

stage_deps <- function(stage) {
  pkgs <- select_packages(stage)
  meta <- pkgsearch::cran_packages(pkgs)
  edges <- do.call(rbind, Map(
    function(pkg, deps) {
      deps <- deps[deps$type %in% c("Depends", "Imports") &
        deps$package %in% meta$Package, ]
      data.frame(from = deps$package, to = rep(pkg, nrow(deps)), type = deps$type)
    },
    meta$Package,
    meta$dependencies
  ))
  rownames(edges) <- NULL
  list(packages = meta$Package, edges = unique(edges))
}

deps <- lapply(setNames(names(stages), names(stages)), stage_deps)
attr(deps, "fetched") <- Sys.Date()
saveRDS(deps, "data/deps.rds")

for (s in names(deps)) {
  cat(sprintf("%-14s %3d packages, %3d edges\n",
    s, length(deps[[s]]$packages), nrow(deps[[s]]$edges)))
}
