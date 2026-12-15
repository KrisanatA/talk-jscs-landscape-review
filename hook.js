// Slide 2: keep only the current question's underlines on screen.
// Elements with class `mark-reset` (each question)
// start a new group; an underline shows only while its group is current.
(function () {
  function sync() {
    var slide = Reveal.getCurrentSlide();
    if (!slide || !slide.classList.contains("hook")) return;
    var f = Reveal.getIndices().f;
    if (f === undefined) f = -1;
    var starts = Array.from(slide.querySelectorAll(".mark-reset"))
      .map(function (el) { return +el.dataset.fragmentIndex; })
      .sort(function (a, b) { return a - b; });
    var groupOf = function (i) {
      return starts.filter(function (s) { return s <= i; }).pop();
    };
    var current = groupOf(f);
    slide.querySelectorAll(".rn-fragment").forEach(function (el) {
      var svg = el.nextElementSibling;
      if (!svg || !svg.classList.contains("rough-annotation")) return;
      var same = groupOf(+el.dataset.fragmentIndex) === current;
      svg.style.display = same ? "" : "none";
    });
  }
  Reveal.on("fragmentshown", sync);
  Reveal.on("fragmenthidden", sync);
  Reveal.on("slidechanged", sync);
})();
