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
