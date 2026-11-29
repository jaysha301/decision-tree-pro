/* Decision Tree Pro: tooltips from the shared glossary, tree node selection,
   column-role edits and level ordering. No numbers are computed here. */
(function () {
  "use strict";
  function coarse() { return (window.matchMedia && window.matchMedia("(pointer: coarse)").matches) || window.innerWidth < 768; }
  function send(name, val) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, val, { priority: "event" }); }
  var AUTO = [[".collapse-toggle", "sidebar_toggle"], [".navbar-toggler", "menu"], [".navbar-toggle", "menu"], [".modebar", "chart_tools"], [".dataTables_paginate", "page_nav"], [".dt-paging", "page_nav"]];
  function autoKeys(root) {
    if (!window.DTP_GLOSS) return;
    AUTO.forEach(function (a) {
      Array.prototype.forEach.call((root || document).querySelectorAll(a[0]), function (el) {
        if (el.hasAttribute("data-gloss")) return;
        el.setAttribute("data-gloss", a[1]); el.setAttribute("data-bs-title", window.DTP_GLOSS[a[1]]); el.classList.add("gtip");
      });
    });
  }
  function initTips(root) {
    autoKeys(root);
    if (!window.bootstrap || !bootstrap.Tooltip) return;
    var els = (root || document).querySelectorAll(".gtip[data-bs-title]");
    Array.prototype.forEach.call(els, function (el) {
      if (el._dtpTip) return;
      var isCtl = el.matches("button, .btn, .form-group, .shiny-input-container, select, a");
      var trig = coarse() ? (isCtl ? "manual" : "click") : "hover focus";
      try { el._dtpTip = new bootstrap.Tooltip(el, { trigger: trig, container: "body", placement: "auto", html: false }); } catch (e) {}
      if (coarse() && isCtl) {
        var t;
        el.addEventListener("touchstart", function () { t = setTimeout(function () { el._dtpTip.show(); setTimeout(function () { el._dtpTip.hide(); }, 2500); }, 450); }, { passive: true });
        el.addEventListener("touchend", function () { clearTimeout(t); }, { passive: true });
      }
    });
  }
  document.addEventListener("click", function (e) {
    var n = e.target.closest && e.target.closest(".nbox[data-node]");
    if (n) send("sel_node", n.getAttribute("data-node"));
    var m = e.target.closest && e.target.closest(".lvl-move");
    if (m) send("lvl_move", { col: m.getAttribute("data-col"), idx: m.getAttribute("data-idx"), dir: m.getAttribute("data-dir"), nonce: Math.random() });
    if (coarse() && !(e.target.closest && e.target.closest(".gtip"))) {
      Array.prototype.forEach.call(document.querySelectorAll(".gtip"), function (el) { if (el._dtpTip) el._dtpTip.hide(); });
    }
  });
  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" && e.key !== " ") return;
    var n = e.target.closest && e.target.closest(".nbox[data-node]");
    if (n) { e.preventDefault(); send("sel_node", n.getAttribute("data-node")); }
  });
  document.addEventListener("change", function (e) {
    var s = e.target;
    if (s.classList && s.classList.contains("spec-sel")) send("spec_edit", { col: s.getAttribute("data-col"), field: s.getAttribute("data-field"), value: s.value, nonce: Math.random() });
  });
  var pending = false;
  var mo = new MutationObserver(function () { if (pending) return; pending = true; setTimeout(function () { pending = false; initTips(document); }, 150); });
  document.addEventListener("DOMContentLoaded", function () { initTips(document); mo.observe(document.body, { childList: true, subtree: true }); });
})();
