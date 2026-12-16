# Appendix: the keyword search table, following the paper's (ims-review.qmd:
# tbl-queriestable), sized for a slide.

search_tasks <- tibble::tribble(
  ~task,               ~file,           ~process,        ~keyword,
  "Storage",           "storage",       "storage",       "(network OR graph) AND (storage OR store OR object OR structure) NOT (equation OR bayesian OR causal)",
  "Wrangling",         "wrangling",     "wrangling",     "(network OR graph) AND (wrangling OR preprocess OR clean OR aggregate OR resample OR manipulation) NOT (bayesian)",
  "Visualisation",     "visualisation", "visualisation", "(network OR graph) AND (visualise OR plot) NOT (bayesian OR model)",
  "Statistical model", "model",         "modelling",     "(network OR graph) AND (statistical) AND (model OR simulate OR estimate) NOT (bayesian OR gaussian)"
)

# Packages found, kept and dropped for each task
keyword_table <- function() {
  ecosystem <- read.csv("data/ecosystem.csv")
  author <- read.csv("data/author.csv")
  counts <- Map(function(file, proc) {
    search <- read.csv(file.path("data", paste0(file, ".csv")))
    included <- search$package[search$decision == "include"]
    eco <- ecosystem$package[ecosystem$process == proc]
    auth <- author$package[author$process == proc]
    all_packages <- c(included, eco, auth)
    data.frame(
      identified = nrow(search),
      included = length(included),
      excluded = sum(search$decision == "exclude"),
      ecosystem = length(eco),
      author = length(auth),
      duplicates = sum(duplicated(all_packages)),
      final = length(unique(all_packages))
    )
  }, search_tasks$file, search_tasks$process)

  cbind(search_tasks[c("task", "keyword")], do.call(rbind, counts)) |>
    kableExtra::kbl(
      format = "html", escape = FALSE, row.names = FALSE,
      table.attr = 'class="appendix-table" data-quarto-disable-processing="true"',
      col.names = c("Task", "Keyword", "Identified", "Included", "Excluded",
                    "Ecosystem", "Author", "Duplicates", "Final"),
      align = c("l", "l", rep("c", 7))
    ) |>
    kableExtra::add_header_above(c(" " = 2, "pkgsearch" = 3, "Other sources" = 3, " " = 1))
}
