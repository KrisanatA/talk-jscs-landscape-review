# Print an object's real console output as HTML, for a codewindow, with
# roughnotation underlines on given pieces of text.
#
# `marks` is a list of list(text =, index =, line = NULL) or
# list(pattern =, index =, line = NULL). The first line that contains `text`
# (or matches the regex `pattern`), and `line` if given, gets that text wrapped
# in an underline fragment shown at fragment step `index`. If the text is not in the output,
# nothing is underlined: the printout is never edited.
print_marked <- function(x, marks = list(), width = 48, ...) {
  old <- options(width = width)
  on.exit(options(old))
  out <- htmltools::htmlEscape(capture.output(print(x, ...)))

  for (m in marks) {
    hit <- if (is.null(m$pattern)) {
      grepl(htmltools::htmlEscape(m$text), out, fixed = TRUE)
    } else {
      grepl(m$pattern, out, perl = TRUE)
    }
    if (!is.null(m$line)) hit <- hit & grepl(m$line, out, fixed = TRUE)
    i <- which(hit)[1]
    if (is.na(i)) next
    txt <- if (is.null(m$pattern)) {
      htmltools::htmlEscape(m$text)
    } else {
      regmatches(out[i], regexpr(m$pattern, out[i], perl = TRUE))
    }
    span <- sprintf(paste0(
      '<span class="rn-fragment fragment" data-rn-type="circle" ',
      'data-rn-color="red" data-rn-strokewidth="3" ',
      'data-rn-animationduration="300" data-fragment-index="%d">%s</span>'),
      m$index, txt)
    out[i] <- sub(txt, span, out[i], fixed = TRUE)
  }

  cat("```{=html}\n<pre><code>", paste(out, collapse = "\n"),
      "</code></pre>\n```\n", sep = "")
}

# ---- Dependency networks (slides 13-16) -------------------------------------

deps <- readRDS("data/deps.rds")

# A stage's dependency network as a tbl_graph, the paper's way: the
# Depends/Imports edges, plus the packages with no edge as isolated nodes.
stage_graph <- function(stage) {
  d <- deps[[stage]]
  isolated <- setdiff(d$packages, c(d$edges$from, d$edges$to))
  tidygraph::as_tbl_graph(d$edges, directed = TRUE) |>
    tidygraph::bind_nodes(data.frame(name = isolated)) |>
    dplyr::mutate(out_degree = tidygraph::centrality_degree(mode = "out"))
}

# Node positions for plot_depnet(). Connected packages get the stress layout;
# packages with no dependency edge go in a tidy grid underneath, so they don't
# pile up in one row. `coords` (name, x, y) overrides the layout, as the paper
# does for visualisation with its hand-placed positions.
layout_depnet <- function(g, coords = NULL, seed = 1) {
  set.seed(seed)
  iso <- tidygraph::with_graph(g, tidygraph::node_is_isolated())
  xy <- matrix(NA_real_, igraph::vcount(g), 2)
  sub <- igraph::induced_subgraph(g, which(!iso))
  xy[!iso, ] <- graphlayouts::layout_with_stress(sub)
  if (any(iso)) {
    rng <- range(xy[!iso, 1])
    ncol <- max(1, ceiling(sqrt(sum(iso) * 2.5)))
    k <- seq_len(sum(iso)) - 1
    step <- diff(rng) / max(ncol - 1, 1)
    xy[iso, 1] <- rng[1] + (k %% ncol) * step
    gap <- diff(range(xy[!iso, 2])) / 4
    xy[iso, 2] <- min(xy[!iso, 2]) - gap * (1 + k %/% ncol)
  }
  out <- data.frame(name = igraph::V(g)$name, x = xy[, 1], y = xy[, 2])
  if (!is.null(coords)) {
    out <- dplyr::rows_update(out, coords, by = "name", unmatched = "ignore")
  }
  out
}

# The paper's dependency plot (Depends solid / Imports dashed, Blues by
# out-degree), sized for a slide. Packages in `highlight` get a red ring.
plot_depnet <- function(g, highlight = NULL, coords = NULL, node_size = 17,
                        label_size = 3.6) {
  lay <- layout_depnet(g, coords)
  g <- dplyr::mutate(g, hl = name %in% highlight, x = lay$x, y = lay$y)
  ggraph::ggraph(g, layout = "manual", x = x, y = y) +
    ggraph::geom_edge_link(
      ggplot2::aes(linetype = type),
      colour = "grey35",
      arrow = grid::arrow(length = grid::unit(2.5, "mm")),
      start_cap = ggraph::circle(node_size / 2.2, "mm"),
      end_cap = ggraph::circle(node_size / 2.2, "mm")
    ) +
    ggraph::geom_node_point(ggplot2::aes(colour = out_degree), size = node_size) +
    ggraph::geom_node_point(
      data = \(l) l[l$hl, ],
      shape = 21, colour = "#C0392B", stroke = 2.2, size = node_size
    ) +
    ggraph::geom_node_text(ggplot2::aes(label = name), size = label_size) +
    ggplot2::scale_colour_fermenter(palette = "Blues", direction = 1,
                                    name = "depended on by") +
    ggraph::scale_edge_linetype_manual(
      values = c(Depends = "solid", Imports = "dashed"), name = NULL
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.1)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.1)) +
    ggplot2::theme_void(base_size = 13) +
    ggplot2::theme(legend.position = "bottom")
}
