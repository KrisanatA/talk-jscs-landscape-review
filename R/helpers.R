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
      shape = 21, colour = sketch_red, stroke = 2.2, size = node_size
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

# ---- Hand-drawn talk graphics with roughnet (roadmap, EDA cycle) -------------

sketch_blue <- "#006DAE"   # Monash blue
sketch_red <- "#EE0220"    # Monash red2
sketch_font <- "26px"   # size only: the family is taken from the slides (sketch_js)

# Draw a small graph with roughnet at fixed pixel positions. `nodes` has name,
# x, y (pixels, y pointing down), pos (label side) and red (TRUE/FALSE);
# `edges` has from, to. `extras` are more rough.js shapes drawn on top in
# JavaScript (see sketch_js below): a red lasso, a note, arrowheads.
rough_sketch <- function(nodes, edges, extras = list(), id,
                         width = 1100, height = 540, size = 22) {
  g <- igraph::graph_from_data_frame(edges, directed = TRUE,
                                     vertices = nodes)
  # an edge is red when it leads into a red node
  red_edge <- nodes$red[match(edges$to, nodes$name)]
  igraph::V(g)$label <- nodes$name
  igraph::V(g)$pos <- nodes$pos
  igraph::V(g)$size <- size
  igraph::V(g)$color <- ifelse(nodes$red, sketch_red, sketch_blue)
  igraph::V(g)$fill <- ifelse(nodes$red, sketch_red, "white")
  igraph::V(g)$fillstyle <- ifelse(nodes$red, "hachure", "solid")
  igraph::V(g)$stroke <- ifelse(nodes$red, 3, 2)
  igraph::E(g)$color <- ifelse(red_edge, sketch_red, sketch_blue)
  igraph::E(g)$width <- ifelse(red_edge, 3, 2)
  # roughnet rescales x and y to the middle 80% of the canvas; undo that so
  # the positions given here are the pixels drawn
  igraph::V(g)$x <- nodes$x
  igraph::V(g)$y <- nodes$y
  w <- roughnet::roughnet(g, width = width, height = height,
                          font = sketch_font, chunk_name = id)
  px <- function(v, lo, hi) lo + (v - min(v)) / diff(range(v)) * (hi - lo)
  xy <- data.frame(
    name = nodes$name,
    x = px(nodes$x, width * 0.1, width * 0.9),
    y = px(nodes$y, height * 0.1, height * 0.9)
  )
  w$x$extras <- c(extras, list(xy = xy, size = size, red = sketch_red,
                               font = sketch_font, width = width,
                               height = height))
  htmlwidgets::onRender(w, sketch_js)
}

# Redraw once the handwriting font has loaded (a canvas cannot restyle its
# text later), then add the extras with rough.js.
sketch_js <- "
function(el, x) {
  var e = x.extras, xy = HTMLWidgets.dataframeToD3(e.xy);
  // write in the slides' own font
  e.font = e.font + ' ' + getComputedStyle(el).fontFamily;
  x.font = e.font;
  var def = HTMLWidgets.widgets.find(function(w) { return w.name === 'roughnet'; });
  var at = function(n) { return xy.find(function(d) { return d.name === n; }); };
  var draw = function() {
    // a fresh instance at the full size: the first one was sized while the
    // slide was hidden, which clips the canvas
    el.innerHTML = '';
    def.renderValue(el, x, def.initialize(el, e.width, e.height));
    var cv = el.querySelector('canvas'), rc = rough.canvas(cv), ctx = cv.getContext('2d');
    var red = { stroke: e.red, strokeWidth: 3, roughness: 1.6, bowing: 2 };
    if (e.lasso) {
      // a red ellipse around the focus nodes, kept inside the canvas
      var ps = e.lasso.map(at);
      var xs = ps.map(function(p) { return p.x; }), ys = ps.map(function(p) { return p.y; });
      var pad = ps.length > 1 ? 75 : 100;
      var x0 = Math.min.apply(null, xs) - pad, x1 = Math.max.apply(null, xs) + pad;
      var y0 = Math.min.apply(null, ys) - 50, y1 = Math.max.apply(null, ys) + 65;
      x0 = Math.max(x0, 6); x1 = Math.min(x1, e.width - 6);
      y0 = Math.max(y0, 6); y1 = Math.min(y1, e.height - 6);
      var cx = (x0 + x1) / 2, cy = (y0 + y1) / 2, rx = (x1 - x0) / 2, ry = (y1 - y0) / 2;
      rc.ellipse(cx, cy, 2 * rx, 2 * ry, red);
      if (e.note) {
        // the note sits up and to the left, with an arrow to the ellipse
        var tx = cx - rx * 0.71, ty = cy - ry * 0.71;
        ctx.font = e.font; ctx.fillStyle = e.red;
        ctx.textAlign = 'center'; ctx.textBaseline = 'bottom';
        var half = ctx.measureText(e.note).width / 2;
        var nx = Math.max(tx - 50, half + 6), ny = ty - 60;
        ctx.fillText(e.note, nx, ny);
        var ax = tx - nx, ay = ty - ny - 4, d = Math.sqrt(ax * ax + ay * ay);
        ax /= d; ay /= d;
        rc.line(nx, ny + 4, tx, ty, red);
        rc.line(tx, ty, tx - 16 * (ax + ay * 0.6), ty - 16 * (ay - ax * 0.6), red);
        rc.line(tx, ty, tx - 16 * (ax - ay * 0.6), ty - 16 * (ay + ax * 0.6), red);
      }
    }
    (e.arrows || []).forEach(function(a) {
      var p = at(a.from), q = at(a.to);
      var dx = q.x - p.x, dy = q.y - p.y, d = Math.sqrt(dx * dx + dy * dy);
      var ux = dx / d, uy = dy / d, r = e.size / 2 + 6;
      var tx = q.x - ux * r, ty = q.y - uy * r, h = 16;
      var opt = { stroke: a.color, strokeWidth: 2.5, roughness: 1 };
      rc.line(tx, ty, tx - h * (ux + uy * 0.6), ty - h * (uy - ux * 0.6), opt);
      rc.line(tx, ty, tx - h * (ux - uy * 0.6), ty - h * (uy + ux * 0.6), opt);
    });
  };
  if (document.fonts) {
    document.fonts.load(e.font).then(draw, draw);
  } else {
    draw();
  }
}
"

# The talk's roadmap tree, as drawn in the storyboard. `focus` names the
# nodes drawn in red and circled, `note` is the red label next to them.
roadmap <- function(focus = NULL, note = NULL, id = "roadmap") {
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
  extras <- if (length(focus)) list(lasso = I(focus), note = note) else list()
  rough_sketch(nodes, edges, extras, id = id)
}

# The EDA cycle (slide 8): store -> wrangle -> plot -> model -> store.
eda_cycle <- function(id = "eda-cycle") {
  steps <- c("store", "wrangle", "plot", "model")
  nodes <- data.frame(
    name = steps,
    x = c(0, 1.4, 0, -1.4), y = c(-1, 0, 1, 0),
    pos = c("n", "s", "s", "s"),
    red = FALSE
  )
  edges <- data.frame(from = steps, to = c(steps[-1], steps[1]))
  arrows <- lapply(seq_len(nrow(edges)), function(i) {
    list(from = edges$from[i], to = edges$to[i], color = sketch_blue)
  })
  rough_sketch(nodes, edges, list(arrows = arrows), id = id,
               width = 1000, height = 440, size = 30)
}
