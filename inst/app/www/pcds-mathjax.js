(function () {
  "use strict";

  var timer = null;
  var busy = false;
  var pending = false;

  function ready() {
    return window.MathJax &&
      window.MathJax.startup &&
      typeof window.MathJax.typesetPromise === "function";
  }

  function typesetAll() {
    if (!ready()) {
      window.setTimeout(typesetAll, 100);
      return;
    }
    if (busy) {
      pending = true;
      return;
    }

    busy = true;
    window.MathJax.startup.promise
      .then(function () {
        // Reprocess the complete page: Shiny's dynamically rendered UI can
        // replace nested formula nodes after the original output event.
        if (window.MathJax.typesetClear) {
          window.MathJax.typesetClear([document.body]);
        }
        return window.MathJax.typesetPromise([document.body]);
      })
      .catch(function (err) {
        console.error("PCDS MathJax rendering error:", err);
      })
      .then(function () {
        busy = false;
        if (pending) {
          pending = false;
          schedule();
        }
      });
  }

  function schedule() {
    if (timer) window.clearTimeout(timer);
    // Allow Shiny to finish inserting/replacing the output DOM first.
    timer = window.setTimeout(function () {
      timer = null;
      typesetAll();
    }, 140);
  }

  document.addEventListener("DOMContentLoaded", schedule);
  window.addEventListener("load", schedule);
  document.addEventListener("shiny:connected", schedule);
  document.addEventListener("shiny:value", schedule);
  document.addEventListener("shiny:bound", schedule);
  document.addEventListener("shiny:visualchange", schedule);

  if (window.jQuery) {
    window.jQuery(document).on(
      "shiny:value.pcdsMath shiny:bound.pcdsMath",
      schedule
    );
  }
})();