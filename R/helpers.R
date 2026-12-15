# Print an object's real console output as HTML, for a codewindow, with
# roughnotation circles on given pieces of text.
#
# `marks` is a list of list(text =, index =, line = NULL) or
# list(pattern =, index =, line = NULL). The first line that contains `text`
# (or matches the regex `pattern`), and `line` if given, gets that text wrapped
# in a circle fragment shown at fragment step `index`. If the text is not in the
# output, nothing is circled: the printout is never edited.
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
layout_depnet <- function(g, coords = NULL) {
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
      shape = 21, colour = sketch_red, stroke = 2.2, size = node_size
    ) +
    ggraph::geom_node_text(ggplot2::aes(label = name), size = label_size) +
    ggplot2::scale_colour_fermenter(palette = "Blues", direction = 1,
                                    name = "depended on by",
                                    guide = ggplot2::guide_coloursteps(order = 1)) +
    ggraph::scale_edge_linetype_manual(
      values = c(Depends = "solid", Imports = "dashed"), name = NULL,
      guide = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.1)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.1)) +
    ggplot2::theme_void(base_size = 13) +
    ggplot2::theme(legend.position = "bottom")
}

# ---- Hand-drawn talk graphics with roughnet (roadmap, EDA cycle) -------------

sketch_blue <- "#006DAE"   # Monash blue
sketch_red <- "#EE0220"    # Monash red2

# Draw a small graph with roughnet. `nodes` has name, x, y (y pointing down;
# roughnet rescales both to fill the canvas), pos (label side) and red
# (TRUE/FALSE); `edges` has from, to. `arrows` adds arrowheads, which roughnet
# cannot draw.
rough_sketch <- function(nodes, edges, id, arrows = FALSE,
                         width = 1100, height = 540, size = 22) {
  g <- igraph::graph_from_data_frame(edges, vertices = nodes)
  # an edge is red when it leads into a red node
  red_edge <- nodes$red[match(edges$to, nodes$name)]
  igraph::V(g)$label <- nodes$name
  igraph::V(g)$size <- size
  igraph::V(g)$color <- ifelse(nodes$red, sketch_red, sketch_blue)
  igraph::V(g)$fill <- ifelse(nodes$red, sketch_red, "white")
  igraph::V(g)$fillstyle <- ifelse(nodes$red, "hachure", "solid")
  igraph::V(g)$stroke <- ifelse(nodes$red, 3, 2)
  igraph::E(g)$color <- ifelse(red_edge, sketch_red, sketch_blue)
  igraph::E(g)$width <- ifelse(red_edge, 3, 2)
  w <- roughnet::roughnet(g, width = width, height = height, chunk_name = id)
  w$x$sketch <- list(width = width, height = height, size = size,
                     arrows = arrows)
  htmlwidgets::onRender(w, sketch_js)
}

# Adjust the drawing, then redraw it once the slides' font has loaded (a
# canvas cannot restyle its text later).
sketch_js <- "
function(el, x) {
  var s = x.sketch;
  // write in the slides' own font
  x.font = '26px ' + getComputedStyle(el).fontFamily;
  // squeeze the drawing vertically about the middle, to leave room for the
  // labels at the top and bottom of the canvas
  var mid = s.height / 2;
  var squeeze = function(y) { return mid + (y - mid) * 0.86; };
  // push labels away from their node (roughnet puts them right on the edge)
  var gap = 10, shift = { n: [0, -gap], s: [0, gap], e: [gap, 0] };
  x.data.forEach(function(d) {
    d.y = squeeze(d.y); d.yf = squeeze(d.yf); d.yend = squeeze(d.yend);
    if (d.shape === 'text') {
      d.xf += shift[d.pos][0];
      d.yf += shift[d.pos][1];
    }
  });
  var roughnet = HTMLWidgets.widgets.find(function(w) { return w.name === 'roughnet'; });
  var draw = function() {
    // a fresh instance at the full size: the first one was sized while the
    // slide was hidden, which clips the canvas
    el.innerHTML = '';
    roughnet.renderValue(el, x, roughnet.initialize(el, s.width, s.height));
    if (!s.arrows) return;
    var rc = rough.canvas(el.querySelector('canvas'));
    x.data.filter(function(d) { return d.shape === 'edge'; }).forEach(function(d) {
      // unit vector along the edge, and the tip just outside the end node
      var dx = d.xend - d.x, dy = d.yend - d.y, len = Math.sqrt(dx * dx + dy * dy);
      var ux = dx / len, uy = dy / len, r = s.size / 2 + 6, h = 16;
      var tx = d.xend - ux * r, ty = d.yend - uy * r;
      var opt = { stroke: d.color, strokeWidth: 2.5 };
      rc.line(tx, ty, tx - h * (ux + uy * 0.6), ty - h * (uy - ux * 0.6), opt);
      rc.line(tx, ty, tx - h * (ux - uy * 0.6), ty - h * (uy + ux * 0.6), opt);
    });
  };
  document.fonts.load(x.font).then(draw, draw);
}
"

# The talk's roadmap tree, as drawn in the storyboard. `focus` names the
# nodes drawn in red.
roadmap <- function(focus = NULL, id) {
  nodes <- data.frame(
    name = c("this talk", "Data", "R packages", "comparison", "conclusion",
             "store", "wrangle", "plot", "model"),
    x = c(5.8, 1, 3.4, 6.4, 11.2, 5, 6.4, 7.8, 9.2),
    y = c(0, 2.6, 2.6, 2.6, 2.6, 4.5, 4.5, 4.5, 4.5),
    pos = c("n", "s", "s", "e", "s", "s", "s", "s", "s")
  )
  nodes$red <- nodes$name %in% focus
  edges <- data.frame(
    from = c(rep("this talk", 4), rep("comparison", 4)),
    to = c("Data", "R packages", "comparison", "conclusion",
           "store", "wrangle", "plot", "model")
  )
  rough_sketch(nodes, edges, id = id)
}

# The EDA cycle (slide 8): store -> wrangle -> plot -> model -> store.
eda_cycle <- function() {
  steps <- c("store", "wrangle", "plot", "model")
  nodes <- data.frame(
    name = steps,
    x = c(0, 1.4, 0, -1.4), y = c(-1, 0, 1, 0),
    pos = c("n", "s", "s", "s"),
    red = FALSE
  )
  edges <- data.frame(from = steps, to = c(steps[-1], steps[1]))
  rough_sketch(nodes, edges, id = "eda-cycle", arrows = TRUE,
               width = 1000, height = 440, size = 30)
}
